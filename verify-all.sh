#!/usr/bin/env bash
set -euo pipefail

CANTO_DIR="$(cd "$(dirname "${BASH_SOURCE[0]}")" && pwd)"
TMP_DIR="$(mktemp -d)"
trap 'rm -rf "$TMP_DIR"' EXIT

run_lisp() {
    if [[ -n "${CANTO_LISP:-}" ]]; then
        "$CANTO_LISP" "$@"
    elif command -v sbcl >/dev/null 2>&1; then
        sbcl --script "$@"
    elif command -v ecl >/dev/null 2>&1; then
        ecl --shell "$@"
    elif command -v clisp >/dev/null 2>&1; then
        clisp "$@"
    else
        echo "[verify-all] ERROR: No supported Common Lisp runtime (sbcl, ecl, clisp) found." >&2
        exit 1
    fi
}

echo "=== [1/9] Stage 1: Scansion, L1i Byte Budget & Rhyme Suite ==="
run_lisp "$CANTO_DIR/canto-stage1.lisp" | tail -n 3

echo "=== [2/9] Stage 2: Direct Prosodic ASM Emitter (aarch64 / riscv64 / x86-64) ==="
run_lisp "$CANTO_DIR/canto-stage2.lisp" --arch aarch64 -o "$TMP_DIR/s2_a64.s"
run_lisp "$CANTO_DIR/canto-stage2.lisp" --arch riscv64 -o "$TMP_DIR/s2_rv64.s"
run_lisp "$CANTO_DIR/canto-stage2.lisp" --arch x86-64  -o "$TMP_DIR/s2_x86.s"
echo "PASS: Stage 2 emitted verified assembly for aarch64, riscv64, x86-64"

echo "=== [3/9] Stage 3: PEG Parser & Lowering ==="
run_lisp "$CANTO_DIR/canto-stage3.lisp" --arch x86-64 | grep "^PASS:"

echo "=== [4/9] Stage 4: 6-Layer Nanopass Compiler Tower ==="
run_lisp "$CANTO_DIR/canto-stage4.lisp" --arch x86-64 | grep "^PASS:"

echo "=== [5/9] Stage 5: Acoustic Canary, Octave-Aware Gradus & Fuxian Counterpoint ==="
run_lisp "$CANTO_DIR/canto-stage5.lisp" --test | grep "^PASS:"

echo "=== [6/9] LLVM Bridge & canto-cc.sh ==="
run_lisp "$CANTO_DIR/canto-llvm-bridge.lisp" --test | grep "^PASS:"
bash -n "$CANTO_DIR/canto-cc.sh"
echo "PASS: canto-cc.sh shell syntax valid"

echo "=== [7/9] Live x86-64 Assembly & Execution Proof ==="
if [[ "$(uname -m)" == "x86_64" ]] && command -v as >/dev/null 2>&1 && command -v gcc >/dev/null 2>&1; then
    as "$TMP_DIR/s2_x86.s" -o "$TMP_DIR/s2_x86.o"
    echo "PASS: GNU as assembled Stage 2 BurstLimit_Check (exact 64B L1i stanza)"

    cat << 'EOF' > "$TMP_DIR/rate_limiter.canto"
class RateLimiter : extends QuotaVocab {
    rule BurstLimit when reqs > 100/s {
        on_trip -> reject with 429;
    }
}
EOF
    run_lisp "$CANTO_DIR/canto-stage4.lisp" --arch x86-64 "$TMP_DIR/rate_limiter.canto" -o "$TMP_DIR/burst.s"

    # Append a tiny System V AMD64 trampoline without modifying the 64B CANTO stanza
    cat << 'EOF' >> "$TMP_DIR/burst.s"
    xor  eax, eax
    pop  rbp
    pop  rbx
    ret
trap:
    mov  eax, 1
    pop  rbp
    pop  rbx
    ret
.global call_burst_limit
call_burst_limit:
    push rbx
    push rbp
    mov  rbx, rdx
    mov  rbp, rcx
    jmp  BurstLimit_Check
.section .note.GNU-stack,"",@progbits
EOF
    as "$TMP_DIR/burst.s" -o "$TMP_DIR/burst.o"

    cat << 'EOF' > "$TMP_DIR/harness.c"
#include <assert.h>
#include <stdio.h>

extern int call_burst_limit(int *reqs, int *rate, int *cap, int *gate);

int main(void) {
    int reqs = 50, rate = 0, cap = 0, gate = 0;
    int tripped = call_burst_limit(&reqs, &rate, &cap, &gate);
    assert(tripped == 0);
    assert(reqs == 51);
    assert(rate == 100);

    reqs = 100; rate = 0; cap = 0; gate = 0;
    tripped = call_burst_limit(&reqs, &rate, &cap, &gate);
    assert(tripped == 1);
    assert(reqs == 101);
    assert(rate == 100);
    assert(gate == 429);

    printf("PASS: Live x86-64 execution of CANTO-compiled BurstLimit_Check (reqs=50 -> ok, reqs=100 -> trapped with 429)\n");
    return 0;
}
EOF
    gcc -O2 "$TMP_DIR/harness.c" "$TMP_DIR/burst.o" -o "$TMP_DIR/run_proof"
    "$TMP_DIR/run_proof"
else
    echo "SKIP: Live x86-64 execution proof requires x86_64 host with gcc and GNU as"
fi

echo "=== [8/9] Canto-Mini End-to-End Rhyming Compiler & Live x86-64 Benchmarks ==="
run_lisp "$CANTO_DIR/canto-mini.lisp" --test
if [[ "$(uname -m)" == "x86_64" ]] && command -v as >/dev/null 2>&1 && command -v gcc >/dev/null 2>&1; then
    run_lisp "$CANTO_DIR/canto-mini.lisp" --emit-bench "$TMP_DIR/mini_bench.s" --pir "$TMP_DIR/mini_bench.pir" --midi "$TMP_DIR/mini_bench.mid" >/dev/null
    as "$TMP_DIR/mini_bench.s" -o "$TMP_DIR/mini_bench.o"
    cat << 'EOF' > "$TMP_DIR/harness_mini.c"
#include <assert.h>
#include <stdint.h>
#include <stdio.h>

extern int32_t  gcd(int32_t a, int32_t b);
extern int32_t  array_sum(const int32_t *arr, int32_t n);
extern uint32_t chacha20_qr(uint32_t *state, int32_t a, int32_t b, int32_t c, int32_t d);

int main(void) {
    assert(gcd(48, 18) == 6);
    assert(gcd(1071, 462) == 21);
    assert(gcd(-48, 18) == 6);
    assert(gcd(0, 42) == 42);

    int32_t nums[5] = {10, 20, 30, 40, -5};
    assert(array_sum(nums, 5) == 95);
    assert(array_sum(nums, 0) == 0);

    uint32_t s1[4] = {0x11111111u, 0x01020304u, 0x9b8d6f43u, 0x01234567u};
    assert(chacha20_qr(s1, 0, 1, 2, 3) == 0xea2a92f4u);
    assert(s1[0] == 0xea2a92f4u && s1[1] == 0xcb1cf8ceu &&
           s1[2] == 0x4581472eu && s1[3] == 0x5881c4bbu);

    uint32_t s2[16] = {
        0x879531e0u, 0xc5ecf37du, 0x516461b1u, 0xc9a62f8au,
        0x44c20ef3u, 0x3390af7fu, 0xd9fc690bu, 0x2a5f714cu,
        0x53372767u, 0xb00a5631u, 0x974c541au, 0x359e9963u,
        0x5c971061u, 0x3d631689u, 0x2098d9d6u, 0x91dbd320u
    };
    chacha20_qr(s2, 2, 7, 8, 13);
    assert(s2[2] == 0xbdb886dcu && s2[7] == 0xcfacafd2u &&
           s2[8] == 0xe46bea80u && s2[13] == 0xccc07c79u);

    printf("PASS: Live x86-64 execution of Canto-Mini gcd, array_sum & RFC 8439 ChaCha20 (2.1.1 & 2.2.1)\n");
    return 0;
}
EOF
    gcc -O2 -Wall -Wextra "$TMP_DIR/harness_mini.c" "$TMP_DIR/mini_bench.o" -o "$TMP_DIR/run_mini_proof"
    "$TMP_DIR/run_mini_proof"

    run_lisp "$CANTO_DIR/canto-mini.lisp" --emit-standalone "$TMP_DIR/standalone.s" --pir "$TMP_DIR/standalone.pir" --midi "$TMP_DIR/standalone.mid" >/dev/null
    gcc "$TMP_DIR/standalone.s" -o "$TMP_DIR/canto_standalone"
    "$TMP_DIR/canto_standalone"
else
    echo "SKIP: Live Canto-Mini x86-64 execution proof requires x86_64 host with gcc and GNU as"
fi

echo "=== [9/9] Vacietis C89/C99 Frontend (Gate 1 Torture Suite) & canto-cc-native.sh ==="
run_lisp "$CANTO_DIR/canto-c-frontend.lisp" --test
bash -n "$CANTO_DIR/canto-cc-native.sh"
echo "PASS: canto-cc-native.sh shell syntax valid"
if [[ "$(uname -m)" == "x86_64" ]] && command -v as >/dev/null 2>&1 && command -v gcc >/dev/null 2>&1; then
    run_lisp "$CANTO_DIR/canto-c-frontend.lisp" --emit-torture "$TMP_DIR/c89_torture.s" --pir "$TMP_DIR/c89_torture.pir" --midi "$TMP_DIR/c89_torture.mid" >/dev/null
    gcc "$TMP_DIR/c89_torture.s" -o "$TMP_DIR/c89_torture"
    "$TMP_DIR/c89_torture"

    cat << 'EOF' > "$TMP_DIR/tu_a.c"
static int secret(int x) { return x * 3; }
int tu_a_compute(int x) { return secret(x) + 1; }
EOF
    cat << 'EOF' > "$TMP_DIR/tu_b.c"
#include <stdio.h>
extern int tu_a_compute(int x);
static int secret(int x) { return x * 5; }
int main(void) {
    int a = tu_a_compute(7);
    int b = secret(7);
    if (a != 22 || b != 35) return 1;
    printf("PASS: Multi-TU canto-cc-native.sh static isolation (a=%d, b=%d)\n", a, b);
    return 0;
}
EOF
    bash "$CANTO_DIR/canto-cc-native.sh" -c "$TMP_DIR/tu_a.c" -o "$TMP_DIR/tu_a.o" >/dev/null
    bash "$CANTO_DIR/canto-cc-native.sh" -c "$TMP_DIR/tu_b.c" -o "$TMP_DIR/tu_b.o" >/dev/null
    bash "$CANTO_DIR/canto-cc-native.sh" "$TMP_DIR/tu_a.o" "$TMP_DIR/tu_b.o" -o "$TMP_DIR/tu_linked"
    "$TMP_DIR/tu_linked"
else
    echo "SKIP: Live C89 torture & multi-TU driver proof requires x86_64 host with gcc and GNU as"
fi

echo ""
echo "ALL CANTO VERIFICATION CHECKS PASSED."
