#!/usr/bin/env bash
# bench.sh — Reproducible static, runtime, and Stage 5 music-theory benchmarks for CANTO
set -euo pipefail

CANTO_DIR="$(cd "$(dirname "${BASH_SOURCE[0]}")" && pwd)"

echo "=== Environment ==="
uname -srm
lscpu | grep -E "Model name|CPU\(s\):" || true
gcc --version | head -n 1
sbcl --version | head -n 1
echo ""

python3 - "$CANTO_DIR" << 'PYEOF'
import os, re, statistics, subprocess, sys, tempfile

CANTO_DIR = sys.argv[1]

def run(cmd, env=None):
    return subprocess.run(cmd, check=True, text=True, capture_output=True, env=env)

def text_size_bytes(obj_path):
    return int(run(["size", "-B", obj_path]).stdout.splitlines()[1].split()[0])

def analyze_obj_and_asm(obj_path, asm_path):
    dis = run(["objdump", "-d", obj_path]).stdout
    insns = r11d_pads = setcc = gpr_refs = 0
    for line in dis.splitlines():
        if re.match(r"^\s+[0-9a-f]+:\s+([0-9a-f]{2}\s+)+", line):
            parts = line.split("\t")
            if len(parts) >= 3:
                mn = parts[2].strip()
                if mn.startswith("nop") or mn.startswith("cs nop") or mn.startswith("data16"):
                    continue
                insns += 1
                if "%r11d" in mn:
                    r11d_pads += 1
                if re.match(r"^set[a-z]+\b", mn):
                    setcc += 1
                if re.search(r"%(?:rbx|ebx|r12d?|r13d?|r14d?|r15d?)\b", mn):
                    gpr_refs += 1
    asm = open(asm_path).read().splitlines()
    fused_cmp_jcc = 0
    for i in range(len(asm) - 1):
        a, b = asm[i].strip(), asm[i + 1].strip()
        if (a.startswith("cmpl ") or a.startswith("cmpq ")) and re.match(r"^j[a-z]+\s+\.L_", b):
            fused_cmp_jcc += 1
    return {
        "text_bytes": text_size_bytes(obj_path),
        "insns": insns,
        "r11d_pads": r11d_pads,
        "fused_cmp_jcc": fused_cmp_jcc,
        "setcc": setcc,
        "gpr_refs": gpr_refs,
    }

with tempfile.TemporaryDirectory(prefix="canto_bench_") as tmp:
    print("=== [1/3] C89 Torture Suite Static Metrics ===")
    pir_strict = os.path.join(tmp, "torture_strict.pir")
    for mode in ("strict", "soft"):
        s_path = os.path.join(tmp, f"torture_{mode}.s")
        o_path = os.path.join(tmp, f"torture_{mode}.o")
        cmd = ["sbcl", "--script", os.path.join(CANTO_DIR, "canto-c-frontend.lisp"),
               f"--meter={mode}", "--emit-torture", s_path]
        if mode == "strict":
            cmd += ["--pir", pir_strict]
        res = run(cmd)
        run(["as", s_path, "-o", o_path])
        st = analyze_obj_and_asm(o_path, s_path)
        pct = 100.0 * st["r11d_pads"] / st["insns"] if st["insns"] else 0.0
        print(f"  --meter={mode:6s} | .text={st['text_bytes']:5d} B | insns={st['insns']:4d} | "
              f"%r11d={st['r11d_pads']:3d} ({pct:4.1f}%) | fused={st['fused_cmp_jcc']:2d} | "
              f"setcc={st['setcc']:2d} | callee_gpr_insns={st['gpr_refs']}")

    print("\n=== [2/3] Runtime Microbenchmarks (50M branch_sum + 20M Inline ChaCha20 QR, best / median of 5) ===")
    kernels_c = os.path.join(tmp, "kernels.c")
    driver_c  = os.path.join(tmp, "driver.c")
    with open(kernels_c, "w") as f:
        f.write(r"""
#include <stdint.h>

uint32_t branch_sum(int32_t n, uint32_t seed) {
    uint32_t acc = seed;
    int32_t i = 0;
    while (i < n) {
        if ((acc & 1u) != 0u) {
            acc = (acc >> 1) ^ 0xEDB88320u;
        } else {
            acc = (acc >> 1) + (uint32_t)i;
        }
        if ((i & 3) == 0) {
            acc ^= 0x9E3779B9u;
        }
        i = i + 1;
    }
    return acc;
}

uint32_t chacha20_qr_bench(int32_t n, uint32_t a, uint32_t b, uint32_t c, uint32_t d) {
    int32_t i = 0;
    while (i < n) {
        a = a + b; d = d ^ a; d = (d << 16) | (d >> 16);
        c = c + d; b = b ^ c; b = (b << 12) | (b >> 20);
        a = a + b; d = d ^ a; d = (d << 8)  | (d >> 24);
        c = c + d; b = b ^ c; b = (b << 7)  | (b >> 25);
        i = i + 1;
    }
    return a ^ b ^ c ^ d;
}
""")
    with open(driver_c, "w") as f:
        f.write(r"""
#include <stdint.h>
#include <stdio.h>
#include <time.h>

extern uint32_t branch_sum(int32_t n, uint32_t seed);
extern uint32_t chacha20_qr_bench(int32_t n, uint32_t a, uint32_t b, uint32_t c, uint32_t d);

static double now_s(void) {
    struct timespec ts;
    clock_gettime(CLOCK_MONOTONIC, &ts);
    return (double)ts.tv_sec + (double)ts.tv_nsec * 1e-9;
}

int main(void) {
    double t0 = now_s();
    uint32_t r1 = branch_sum(50000000, 0x12345678u);
    double t1 = now_s();
    uint32_t r2 = chacha20_qr_bench(20000000, 0x11111111u, 0x01020304u, 0x9b8d6f43u, 0x01234567u);
    double t2 = now_s();
    printf("%.4f %.4f 0x%08x 0x%08x\n", t1 - t0, t2 - t1, r1, r2);
    return 0;
}
""")

    configs = [
        ("CANTO --meter=strict", "canto_strict"),
        ("CANTO --meter=soft",   "canto_soft"),
        ("gcc -O0",              "gcc_o0"),
        ("gcc -O2",              "gcc_o2"),
    ]
    ref_ck = None
    for label, key in configs:
        obj = os.path.join(tmp, f"k_{key}.o")
        exe = os.path.join(tmp, f"b_{key}")
        if key == "canto_strict":
            run(["bash", os.path.join(CANTO_DIR, "canto-cc-native.sh"), "--meter=strict", "-c", kernels_c, "-o", obj])
        elif key == "canto_soft":
            run(["bash", os.path.join(CANTO_DIR, "canto-cc-native.sh"), "--meter=soft", "-c", kernels_c, "-o", obj])
        elif key == "gcc_o0":
            run(["gcc", "-O0", "-c", kernels_c, "-o", obj])
        elif key == "gcc_o2":
            run(["gcc", "-O2", "-c", kernels_c, "-o", obj])
        run(["gcc", "-O2", driver_c, obj, "-o", exe])
        tsz = text_size_bytes(obj)
        run([exe])  # warmup
        b_times, c_times = [], []
        for _ in range(5):
            parts = run([exe]).stdout.strip().split()
            b_times.append(float(parts[0]))
            c_times.append(float(parts[1]))
            ck = (parts[2], parts[3])
            if ref_ck is None:
                ref_ck = ck
            else:
                assert ck == ref_ck, f"Checksum mismatch for {label}: {ck} != {ref_ck}"
        print(f"  {label:22s} | branch_sum: {min(b_times):.4f}s / {statistics.median(b_times):.4f}s | "
              f"chacha20: {min(c_times):.4f}s / {statistics.median(c_times):.4f}s | .text={tsz:4d} B")
    print(f"  Checksums verified identical across all builds: branch_sum={ref_ck[0]}, chacha20={ref_ck[1]}")

    print("\n=== [3/3] Stage 5 v4 Music-Theory Attestation (C89 Torture) ===")
    s5 = run(["sbcl", "--script", os.path.join(CANTO_DIR, "canto-stage5.lisp"),
              "--pir", pir_strict, "-o", os.path.join(tmp, "stage5.mid")]).stdout
    for line in s5.splitlines():
        if line.strip().startswith(("Overall Gradus", "Meter Profile", "Status")):
            print(" ", line.strip())
PYEOF
