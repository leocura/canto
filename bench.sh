#!/usr/bin/env bash
# bench.sh — Reproducible static, multi-workload runtime, and Stage 5 music-theory benchmarks for CANTO
set -euo pipefail

CANTO_DIR="$(cd "$(dirname "${BASH_SOURCE[0]}")" && pwd)"

echo "=== Environment ==="
uname -srm
lscpu | grep -E "Model name|CPU\(s\):" || true
gcc --version | head -n 1
sbcl --version | head -n 1
echo ""

python3 - "$CANTO_DIR" << 'PYEOF'
import math, os, re, statistics, subprocess, sys, tempfile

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

def analyze_hot_cold_r11d(asm_path, pir_path):
    """Map .L_* assembly labels to CFG loop depth via P-IR @meta and split %r11d pads into hot (depth>=1) vs cold (depth=0)."""
    label_depth = {}
    cur_stanza = None
    for line in open(pir_path):
        m_stz = re.match(r"^\s*;\s*Stanza\s+([^:]+):", line)
        if m_stz:
            cur_stanza = m_stz.group(1).strip()
            continue
        m_meta = re.match(r"^\s*;\s*@meta\s+(.*)$", line)
        if m_meta and cur_stanza:
            kv = dict(tok.split("=", 1) for tok in m_meta.group(1).split() if "=" in tok)
            depth = int(kv.get("depth", "0"))
            fn = kv.get("fn", "")
            label_depth[f".L_{cur_stanza}"] = depth
            if fn and cur_stanza.startswith(fn + "_"):
                tail = cur_stanza[len(fn) + 1:]
                if "__" in tail:
                    b1, b2 = tail.split("__", 1)
                    label_depth[f".L_{fn}_{b1}"] = depth
                    label_depth[f".L_{fn}_{b2}"] = depth
    hot = cold = 0
    cur_depth = 0
    for line in open(asm_path):
        s = line.strip()
        if s.endswith(":") and s[:-1] in label_depth:
            cur_depth = label_depth[s[:-1]]
        elif "%r11d" in s and not s.startswith("#") and not s.startswith(";"):
            if cur_depth > 0:
                hot += 1
            else:
                cold += 1
    return hot, cold

KERNELS_C = r"""
#include <stdint.h>
#include <stdlib.h>
#include <string.h>

/* 1. Pure 32-bit Integer ALU / Crypto (RFC 8439 ChaCha20 quarter-round) */
uint32_t bench_chacha20(int32_t n, uint32_t a, uint32_t b, uint32_t c, uint32_t d) {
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

/* 2. Branch-heavy LFSR/CRC mix (data-dependent branches + cmp+jcc fusion) */
uint32_t bench_branch_sum(int32_t n, uint32_t seed) {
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

/* 3. Sieve of Eratosthenes (memory/byte-array indexing & nested loops) */
uint32_t bench_sieve(int32_t limit, int32_t reps) {
    uint8_t *flags = (uint8_t *)malloc((size_t)(limit + 1));
    uint32_t total = 0;
    int32_t r = 0;
    while (r < reps) {
        memset(flags, 1, (size_t)(limit + 1));
        flags[0] = 0;
        flags[1] = 0;
        int32_t p = 2;
        while (p * p <= limit) {
            if (flags[p]) {
                int32_t m = p * p;
                while (m <= limit) {
                    flags[m] = 0;
                    m = m + p;
                }
            }
            p = p + 1;
        }
        uint32_t count = 0;
        int32_t i = 2;
        while (i <= limit) {
            if (flags[i]) count = count + 1u;
            i = i + 1;
        }
        total = total + count;
        r = r + 1;
    }
    free(flags);
    return total;
}

/* 4. IEEE-754 SSE2 Double-Precision Matrix Multiply (128x128 DGEMM) */
uint32_t bench_dgemm(int32_t n) {
    size_t nn = (size_t)n * (size_t)n;
    double *A = (double *)malloc(nn * sizeof(double));
    double *B = (double *)malloc(nn * sizeof(double));
    double *C = (double *)malloc(nn * sizeof(double));
    int32_t i = 0;
    while (i < n) {
        int32_t j = 0;
        while (j < n) {
            A[i * n + j] = (double)((i * 3 + j) & 15) * 0.25;
            B[i * n + j] = (double)((i + j * 5) & 15) * 0.125;
            C[i * n + j] = 0.0;
            j = j + 1;
        }
        i = i + 1;
    }
    i = 0;
    while (i < n) {
        int32_t k = 0;
        while (k < n) {
            double aik = A[i * n + k];
            int32_t j = 0;
            while (j < n) {
                C[i * n + j] = C[i * n + j] + aik * B[k * n + j];
                j = j + 1;
            }
            k = k + 1;
        }
        i = i + 1;
    }
    double sum = 0.0;
    size_t idx = 0;
    while (idx < nn) {
        sum = sum + C[idx];
        idx = idx + 1;
    }
    free(A);
    free(B);
    free(C);
    return (uint32_t)(uint64_t)(sum * 16.0);
}

/* 5. Recursive Quicksort (SysV call-frame ABI, partitioning, swaps, recursion) */
static void qsort_rec(int32_t *a, int32_t lo, int32_t hi) {
    if (lo >= hi) return;
    int32_t pivot = a[lo + ((hi - lo) >> 1)];
    int32_t i = lo;
    int32_t j = hi;
    while (i <= j) {
        while (a[i] < pivot) i = i + 1;
        while (a[j] > pivot) j = j - 1;
        if (i <= j) {
            int32_t tmp = a[i];
            a[i] = a[j];
            a[j] = tmp;
            i = i + 1;
            j = j - 1;
        }
    }
    if (lo < j) qsort_rec(a, lo, j);
    if (i < hi) qsort_rec(a, i, hi);
}

uint32_t bench_quicksort(int32_t n) {
    int32_t *arr = (int32_t *)malloc((size_t)n * sizeof(int32_t));
    uint32_t st = 0x12345678u;
    int32_t i = 0;
    while (i < n) {
        st = st * 1664525u + 1013904223u;
        arr[i] = (int32_t)(st >> 1);
        i = i + 1;
    }
    qsort_rec(arr, 0, n - 1);
    uint32_t h = 2166136261u;
    i = 0;
    while (i < n) {
        if (i > 0 && arr[i - 1] > arr[i]) {
            free(arr);
            return 0xDEADBEEFu;
        }
        h = (h ^ (uint32_t)arr[i]) * 16777619u;
        i = i + 1;
    }
    free(arr);
    return h;
}
"""

DRIVER_C = r"""
#include <stdint.h>
#include <stdio.h>
#include <time.h>

extern uint32_t bench_chacha20(int32_t n, uint32_t a, uint32_t b, uint32_t c, uint32_t d);
extern uint32_t bench_branch_sum(int32_t n, uint32_t seed);
extern uint32_t bench_sieve(int32_t limit, int32_t reps);
extern uint32_t bench_dgemm(int32_t n);
extern uint32_t bench_quicksort(int32_t n);

static double now_s(void) {
    struct timespec ts;
    clock_gettime(CLOCK_MONOTONIC, &ts);
    return (double)ts.tv_sec + (double)ts.tv_nsec * 1e-9;
}

int main(void) {
    double t0 = now_s();
    uint32_t r1 = bench_chacha20(20000000, 0x11111111u, 0x01020304u, 0x9b8d6f43u, 0x01234567u);
    double t1 = now_s();
    uint32_t r2 = bench_branch_sum(50000000, 0x12345678u);
    double t2 = now_s();
    uint32_t r3 = bench_sieve(1000000, 15);
    double t3 = now_s();
    uint32_t r4 = bench_dgemm(192);
    double t4 = now_s();
    uint32_t r5 = bench_quicksort(200000);
    double t5 = now_s();
    printf("%.4f %.4f %.4f %.4f %.4f 0x%08x 0x%08x 0x%08x 0x%08x 0x%08x\n",
           t1 - t0, t2 - t1, t3 - t2, t4 - t3, t5 - t4, r1, r2, r3, r4, r5);
    return 0;
}
"""

BENCH_NAMES = [
    ("ChaCha20 QR (20M)",     0),
    ("Branch Sum (50M)",      1),
    ("Sieve 1M x15 (Mem)",    2),
    ("DGEMM 192x192 (SSE2)",  3),
    ("Quicksort 200K (Rec)",  4),
]

with tempfile.TemporaryDirectory(prefix="canto_bench_") as tmp:
    print("=== [1/4] C89 Torture Suite Static Metrics ===")
    pir_strict = os.path.join(tmp, "torture_strict.pir")
    def count_pir_ops(pir_path):
        total = non_pad = 0
        for line in open(pir_path):
            s = line.split(";", 1)[0].strip()
            if not s or s.endswith(":"):
                continue
            for part in s.split("|"):
                p = part.strip()
                if not p:
                    continue
                total += 1
                if "%pad" not in p:
                    non_pad += 1
        return total, non_pad
    pir_total = pir_real = 0
    for mode in ("strict", "soft"):
        s_path = os.path.join(tmp, f"torture_{mode}.s")
        o_path = os.path.join(tmp, f"torture_{mode}.o")
        cmd = ["sbcl", "--script", os.path.join(CANTO_DIR, "canto-c-frontend.lisp"),
               f"--meter={mode}", "--emit-torture", s_path]
        if mode == "strict":
            cmd += ["--pir", pir_strict]
        run(cmd)
        if mode == "strict":
            pir_total, pir_real = count_pir_ops(pir_strict)
        run(["as", s_path, "-o", o_path])
        st = analyze_obj_and_asm(o_path, s_path)
        pct = 100.0 * st["r11d_pads"] / st["insns"] if st["insns"] else 0.0
        denom = pir_total if mode == "strict" else pir_real
        fidelity = st["insns"] / denom if denom else 0.0
        hc_str = ""
        if mode == "strict":
            hot_p, cold_p = analyze_hot_cold_r11d(s_path, pir_strict)
            hc_str = f" [hot={hot_p}, cold={cold_p}]"
        print(f"  --meter={mode:6s} | .text={st['text_bytes']:5d} B | insns={st['insns']:4d} | "
              f"fidelity={fidelity:.2f}x ({st['insns']}/{denom}) | "
              f"%r11d={st['r11d_pads']:3d} ({pct:4.1f}%){hc_str} | fused={st['fused_cmp_jcc']:2d} | "
              f"setcc={st['setcc']:2d} | callee_gpr_insns={st['gpr_refs']}")

    print("\n=== [2/4] Multi-Workload Runtime Benchmarks (best / median of 5 runs) ===")
    kernels_c = os.path.join(tmp, "kernels.c")
    driver_c  = os.path.join(tmp, "driver.c")
    with open(kernels_c, "w") as f: f.write(KERNELS_C)
    with open(driver_c,  "w") as f: f.write(DRIVER_C)

    configs = [
        ("CANTO --meter=strict", "canto_strict"),
        ("CANTO --meter=soft",   "canto_soft"),
        ("gcc -O0",              "gcc_o0"),
        ("gcc -O2",              "gcc_o2"),
    ]
    ref_ck = None
    best_by_cfg = {}
    med_by_cfg = {}
    text_by_cfg = {}
    bench_pir = os.path.join(tmp, "k_canto_strict.o.pir")
    for label, key in configs:
        obj = os.path.join(tmp, f"k_{key}.o")
        exe = os.path.join(tmp, f"b_{key}")
        if key == "canto_strict":
            env = dict(os.environ, CANTO_KEEP_TEMPS="1")
            run(["bash", os.path.join(CANTO_DIR, "canto-cc-native.sh"), "--meter=strict", "-c", kernels_c, "-o", obj], env=env)
        elif key == "canto_soft":
            run(["bash", os.path.join(CANTO_DIR, "canto-cc-native.sh"), "--meter=soft", "-c", kernels_c, "-o", obj])
        elif key == "gcc_o0":
            run(["gcc", "-O0", "-c", kernels_c, "-o", obj])
        elif key == "gcc_o2":
            run(["gcc", "-O2", "-c", kernels_c, "-o", obj])
        run(["gcc", "-O2", driver_c, obj, "-o", exe])
        text_by_cfg[key] = text_size_bytes(obj)
        run([exe])  # warmup
        runs = [[] for _ in range(len(BENCH_NAMES))]
        for _ in range(5):
            parts = run([exe]).stdout.strip().split()
            for idx in range(len(BENCH_NAMES)):
                runs[idx].append(float(parts[idx]))
            ck = tuple(parts[len(BENCH_NAMES):])
            if ref_ck is None:
                ref_ck = ck
            else:
                assert ck == ref_ck, f"Checksum mismatch for {label}: {ck} != {ref_ck}"
        best_by_cfg[key] = [min(r) for r in runs]
        med_by_cfg[key]  = [statistics.median(r) for r in runs]

    header = (
        f"  {'Workload':21s} | {'CANTO strict (ms)':>17s} | {'CANTO soft (ms)':>15s} | "
        f"{'gcc -O0 (ms)':>15s} | {'gcc -O2 (ms)':>15s} | {'soft vs -O0':>12s} | {'soft vs -O2':>28s}"
    )
    print(header)
    print("  " + "-" * (len(header) - 2))
    ratios_soft_o0 = []
    ratios_strict_o0 = []
    rel_strict_o2 = []
    rel_soft_o2 = []
    for name, idx in BENCH_NAMES:
        bs, ms = best_by_cfg["canto_strict"][idx], med_by_cfg["canto_strict"][idx]
        bf, mf = best_by_cfg["canto_soft"][idx],   med_by_cfg["canto_soft"][idx]
        b0, m0 = best_by_cfg["gcc_o0"][idx],       med_by_cfg["gcc_o0"][idx]
        b2, m2 = best_by_cfg["gcc_o2"][idx],       med_by_cfg["gcc_o2"][idx]
        r_f0 = b0 / bf
        r_s0 = b0 / bs
        rs_s2 = b2 / bs
        rs_f2 = b2 / bf
        rel_f2_pct = rs_f2 * 100.0
        delta_f2_pct = ((bf - b2) / b2) * 100.0
        ratios_soft_o0.append(r_f0)
        ratios_strict_o0.append(r_s0)
        rel_strict_o2.append(rs_s2)
        rel_soft_o2.append(rs_f2)
        s_str = f"{bs * 1000.0:.1f} / {ms * 1000.0:.1f}"
        f_str = f"{bf * 1000.0:.1f} / {mf * 1000.0:.1f}"
        o0_str = f"{b0 * 1000.0:.1f} / {m0 * 1000.0:.1f}"
        o2_str = f"{b2 * 1000.0:.1f} / {m2 * 1000.0:.1f}"
        vs_o0 = f"{r_f0:.2f}x faster"
        vs_o2 = f"{rel_f2_pct:.1f}% of -O2 ({delta_f2_pct:+.1f}% time)"
        print(f"  {name:21s} | {s_str:>17s} | {f_str:>15s} | {o0_str:>15s} | {o2_str:>15s} | {vs_o0:>12s} | {vs_o2:>28s}")
    gm_f0 = math.exp(sum(math.log(x) for x in ratios_soft_o0) / len(ratios_soft_o0))
    gm_s0 = math.exp(sum(math.log(x) for x in ratios_strict_o0) / len(ratios_strict_o0))
    gm_s2_rel = math.exp(sum(math.log(x) for x in rel_strict_o2) / len(rel_strict_o2))
    gm_f2_rel = math.exp(sum(math.log(x) for x in rel_soft_o2) / len(rel_soft_o2))
    s2_pct = gm_s2_rel * 100.0
    s2_delta = ((1.0 / gm_s2_rel) - 1.0) * 100.0
    f2_pct = gm_f2_rel * 100.0
    f2_delta = ((1.0 / gm_f2_rel) - 1.0) * 100.0
    print(f"\n  Geomean vs gcc -O0 : CANTO strict = {gm_s0:.2f}x faster | CANTO soft = {gm_f0:.2f}x faster")
    print(f"  Geomean vs gcc -O2 : CANTO strict = {s2_pct:.1f}% of -O2 speed ({s2_delta:+.1f}% time) | "
          f"CANTO soft = {f2_pct:.1f}% of -O2 speed ({f2_delta:+.1f}% time)")
    print(f"  .text (all 5 kernels): strict={text_by_cfg['canto_strict']} B | soft={text_by_cfg['canto_soft']} B | "
          f"gcc -O0={text_by_cfg['gcc_o0']} B | gcc -O2={text_by_cfg['gcc_o2']} B")
    bench_s = os.path.join(tmp, "k_canto_strict.s")
    if os.path.exists(bench_s) and os.path.exists(bench_pir):
        k_hot, k_cold = analyze_hot_cold_r11d(bench_s, bench_pir)
        print(f"  Strict %r11d pads (all 5 kernels): total={k_hot + k_cold} [hot={k_hot}, cold={k_cold}]")
    print(f"  Checksums verified identical across all 4 builds: {' '.join(ref_ck)}")

    print("\n=== [3/4] Stage 5 v4 Acoustic Attestation (5-Benchmark Suite) ===")
    s5b = run(["sbcl", "--script", os.path.join(CANTO_DIR, "canto-stage5.lisp"),
               "--meter=strict", "--pir", bench_pir, "-o", os.path.join(tmp, "bench_suite.strict.mid")]).stdout
    for line in s5b.splitlines():
        if line.strip().startswith(("Overall Gradus", "CFG Form", "Meter Mode", "Meter Profile", "Status")):
            print(" ", line.strip())
    s5b_soft = run(["sbcl", "--script", os.path.join(CANTO_DIR, "canto-stage5.lisp"),
                    "--meter=soft", "--pir", bench_pir, "-o", os.path.join(tmp, "bench_suite.honest.mid")]).stdout
    for line in s5b_soft.splitlines():
        if line.strip().startswith(("Meter Mode", "Spliced Bars", "Status")):
            print(" ", line.strip())

    print("\n=== [4/4] Stage 5 v4 Acoustic Attestation (C89 Torture Suite) ===")
    s5 = run(["sbcl", "--script", os.path.join(CANTO_DIR, "canto-stage5.lisp"),
              "--meter=strict", "--pir", pir_strict, "-o", os.path.join(tmp, "stage5.strict.mid")]).stdout
    for line in s5.splitlines():
        if line.strip().startswith(("Overall Gradus", "CFG Form", "Meter Mode", "Meter Profile", "Status")):
            print(" ", line.strip())
    s5_soft = run(["sbcl", "--script", os.path.join(CANTO_DIR, "canto-stage5.lisp"),
                   "--meter=soft", "--pir", pir_strict, "-o", os.path.join(tmp, "stage5.honest.mid")]).stdout
    for line in s5_soft.splitlines():
        if line.strip().startswith(("Meter Mode", "Spliced Bars", "Status")):
            print(" ", line.strip())
PYEOF
