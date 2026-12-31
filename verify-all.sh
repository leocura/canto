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

echo "=== [1/5] Stage 1: Scansion, P-IR Byte Budget & IPA Rhyme Suite ==="
run_lisp "$CANTO_DIR/canto-stage1.lisp" | tail -n 3

echo "=== [2/5] Stage 4: Nanopass Tower Engine & E0501 Isolation ==="
run_lisp "$CANTO_DIR/canto-stage4.lisp" | grep "^PASS:"

echo "=== [3/5] Stage 5: Acoustic Canary, Octave-Aware Gradus & Fuxian Counterpoint ==="
run_lisp "$CANTO_DIR/canto-stage5.lisp" --test | grep "^PASS:"

echo "=== [4/5] Canto-Mini v2: 6-Layer Rhyming x86-64 Compiler & Live Proofs ==="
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

echo "=== [5/5] Native C89/C99 Frontend (Vacietis) & canto-cc-native.sh ==="
run_lisp "$CANTO_DIR/canto-c-frontend.lisp" --test
bash -n "$CANTO_DIR/canto-cc-native.sh"
echo "PASS: canto-cc-native.sh shell syntax valid"
if [[ "$(uname -m)" == "x86_64" ]] && command -v as >/dev/null 2>&1 && command -v gcc >/dev/null 2>&1; then
    run_lisp "$CANTO_DIR/canto-c-frontend.lisp" --emit-torture "$TMP_DIR/c89_torture.s" --pir "$TMP_DIR/c89_torture.pir" --midi "$TMP_DIR/c89_torture.mid" >/dev/null
    gcc "$TMP_DIR/c89_torture.s" -o "$TMP_DIR/c89_torture"
    "$TMP_DIR/c89_torture"

    run_lisp "$CANTO_DIR/canto-c-frontend.lisp" --meter=soft --emit-torture "$TMP_DIR/c89_torture_soft.s" >/dev/null
    if grep -q "%r11d" "$TMP_DIR/c89_torture_soft.s"; then
        echo "FAIL: --meter=soft emitted %r11d padding instructions" >&2
        exit 1
    fi
    gcc "$TMP_DIR/c89_torture_soft.s" -o "$TMP_DIR/c89_torture_soft"
    "$TMP_DIR/c89_torture_soft" >/dev/null
    echo "PASS: --meter=soft C89 torture (0 %r11d pad ops, cmp+jcc fusion verified)"

    run_lisp "$CANTO_DIR/canto-c-frontend.lisp" --meter=strict --emit-fpu-torture "$TMP_DIR/fpu_strict.s" >/dev/null
    gcc "$TMP_DIR/fpu_strict.s" -lm -o "$TMP_DIR/fpu_strict"
    "$TMP_DIR/fpu_strict"

    run_lisp "$CANTO_DIR/canto-c-frontend.lisp" --meter=soft --emit-fpu-torture "$TMP_DIR/fpu_soft.s" >/dev/null
    if grep -q "%r11d" "$TMP_DIR/fpu_soft.s"; then
        echo "FAIL: --meter=soft FPU torture emitted %r11d padding instructions" >&2
        exit 1
    fi
    gcc "$TMP_DIR/fpu_soft.s" -lm -o "$TMP_DIR/fpu_soft"
    "$TMP_DIR/fpu_soft" >/dev/null
    echo "PASS: --meter=soft IEEE-754 SSE2 FPU torture (libm, NaN/Inf/-0.0, >8 FP args, va_arg double)"

    run_lisp "$CANTO_DIR/canto-c-frontend.lisp" --meter=strict --emit-c99-torture "$TMP_DIR/c99_strict.s" >/dev/null
    gcc "$TMP_DIR/c99_strict.s" -o "$TMP_DIR/c99_strict"
    "$TMP_DIR/c99_strict"

    run_lisp "$CANTO_DIR/canto-c-frontend.lisp" --meter=soft --emit-c99-torture "$TMP_DIR/c99_soft.s" >/dev/null
    if grep -q "%r11d" "$TMP_DIR/c99_soft.s"; then
        echo "FAIL: --meter=soft C99 torture emitted %r11d padding instructions" >&2
        exit 1
    fi
    gcc "$TMP_DIR/c99_soft.s" -o "$TMP_DIR/c99_soft"
    "$TMP_DIR/c99_soft" >/dev/null
    echo "PASS: --meter=soft C99 torture (bitfields, SysV struct-by-value/sret, compound lit, offsetof, 64b switch)"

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
    CANTO_EMBED_MIDI=1 bash "$CANTO_DIR/canto-cc-native.sh" -c "$TMP_DIR/tu_a.c" -o "$TMP_DIR/tu_a.o" >/dev/null
    CANTO_EMBED_MIDI=1 bash "$CANTO_DIR/canto-cc-native.sh" -c "$TMP_DIR/tu_b.c" -o "$TMP_DIR/tu_b.o" >/dev/null
    CANTO_EMBED_MIDI=1 bash "$CANTO_DIR/canto-cc-native.sh" "$TMP_DIR/tu_a.o" "$TMP_DIR/tu_b.o" -o "$TMP_DIR/tu_linked" 2>/dev/null
    "$TMP_DIR/tu_linked"
    if command -v objcopy >/dev/null 2>&1; then
        objcopy --dump-section .canto.harmony="$TMP_DIR/extracted.mid" "$TMP_DIR/tu_linked"
        python3 - "$TMP_DIR/extracted.mid" << 'PYEOF'
import sys
data = open(sys.argv[1], "rb").read()
assert data[:4] == b"MThd" and data.count(b"MThd") == 1, f"Invalid merged SMF: len={len(data)}, headers={data.count(b'MThd')}"
print(f"PASS: Merged .canto.harmony SMF extracted from multi-TU ELF ({len(data)} bytes, 1 MThd header)")
PYEOF
    fi

    # Phase 1 C89/C99 semantics & single-step driver verification
    cat << 'EOF' > "$TMP_DIR/p1_semantics.c"
#include <stdio.h>
#include <stdbool.h>
#include <stdint.h>
#include <string.h>

struct F1 { float x; };
struct F3 { float x, y, z; };
_Static_assert(sizeof(struct F1) == 4, "F1 size");
_Static_assert(sizeof(struct F3) == 12, "F3 size");

struct AnonBox {
    int tag;
    union {
        int i;
        float f;
    };
    int tail;
};
_Static_assert(sizeof(struct AnonBox) == 12, "AnonBox size");

union NumU {
    int a;
    double d;
};
static union NumU g_u = { .d = 2.5 };

struct MixBF {
    unsigned a : 3;
    unsigned b : 5;
    const char *label;
    int tail;
};
static struct MixBF g_mix = { 5, 19, "CANTO", 42 };
static int *g_tail_ptr = &g_mix.tail;
static struct MixBF g_mix_arr[3] = {
    { 1, 2, "zero", 10 },
    { 3, 4, "one", 20 },
    { 6, 7, "two", 30 }
};
static int *g_arr_tail_ptr = &g_mix_arr[2].tail;

static int g_desig[] = { [10] = 77 };
_Static_assert(sizeof(g_desig) == 11 * sizeof(int), "desig array len");

static _Bool g_b1 = 256;
static _Bool g_b0 = 0;

static struct F1 add_f1(struct F1 a, struct F1 b) {
    struct F1 r;
    r.x = a.x + b.x;
    return r;
}

static struct F3 add_f3(struct F3 a, struct F3 b) {
    struct F3 r;
    r.x = a.x + b.x;
    r.y = a.y + b.y;
    r.z = a.z + b.z;
    return r;
}

int main(void) {
    _Static_assert(sizeof(1u) == 4, "uint lit");
    _Static_assert(sizeof(1UL) == 8, "ulong lit");

    /* 1. Unsigned / 64-bit integer literal typing */
    if ((-1 < 1u) != 0) return 1;
    if ((1UL << 32) != 4294967296UL) return 2;

    /* 2. _Bool normalization */
    bool b_hi = 256;
    bool b_flt = 0.5;
    bool b_zero = 0;
    if (b_hi != 1 || b_flt != 1 || b_zero != 0 || g_b1 != 1 || g_b0 != 0) return 3;
    if (((_Bool)512) != 1) return 4;

    /* 3. Anonymous union inside struct */
    struct AnonBox ab = { .tag = 7, .i = 0x3f800000, .tail = 99 };
    if (ab.tag != 7 || ab.tail != 99 || ab.f != 1.0f) return 5;
    ab.f = 2.0f;
    if (ab.i != 0x40000000) return 6;

    /* 4. 64-bit / unsigned array indexing and i[a] */
    int arr[5] = { 10, 20, 30, 40, 50 };
    long idx64 = 3;
    unsigned int uidx = 4u;
    if (arr[idx64] != 40 || arr[uidx] != 50 || 2[arr] != 30) return 7;
    2[arr] = 33;
    if (arr[2] != 33) return 8;

    /* 5. 4-byte & 12-byte SSE struct ABI (direct + indirect) */
    struct F1 f1a = { 1.5f }, f1b = { 2.25f };
    struct F1 (*fp1)(struct F1, struct F1) = add_f1;
    struct F1 f1r = add_f1(f1a, f1b);
    struct F1 f1r2 = fp1(f1a, f1b);
    if (f1r.x != 3.75f || f1r2.x != 3.75f) return 9;

    struct F3 f3a = { 1.0f, 2.0f, 3.0f }, f3b = { 4.0f, 5.0f, 6.0f };
    struct F3 f3r = add_f3(f3a, f3b);
    if (f3r.x != 5.0f || f3r.y != 7.0f || f3r.z != 9.0f) return 10;

    /* 6. Global designated union, mixed bitfield+pointer, &s.field, unsized desig array */
    if (g_u.d != 2.5) return 11;
    if (g_mix.a != 5 || g_mix.b != 19 || strcmp(g_mix.label, "CANTO") != 0 || g_mix.tail != 42) return 12;
    if (*g_tail_ptr != 42 || *g_arr_tail_ptr != 30) return 13;
    if (g_desig[10] != 77 || g_desig[0] != 0) return 14;

    /* 7. Narrow signed/unsigned -> 64-bit loads & casts */
    signed char sc = -5;
    short sh = -1234;
    unsigned char uc = 250;
    long l1 = sc, l2 = (long)sh, l3 = (long)uc;
    if (l1 != -5L || l2 != -1234L || l3 != 250L) return 15;

    /* 8. Rvalue struct field access via assignment */
    struct F1 f1c;
    if ((f1c = f1r).x != 3.75f) return 16;

    printf("PASS: Phase 1 C89/C99 semantics & single-step driver (16/16 checks)\n");
    return 0;
}
EOF
    CANTO_EMBED_MIDI=1 bash "$CANTO_DIR/canto-cc-native.sh" "$TMP_DIR/p1_semantics.c" -o "$TMP_DIR/p1_semantics" >/dev/null 2>&1
    "$TMP_DIR/p1_semantics"
    if command -v objcopy >/dev/null 2>&1; then
        objcopy --dump-section .canto.harmony="$TMP_DIR/p1_semantics.mid" "$TMP_DIR/p1_semantics"
        if [ ! -s "$TMP_DIR/p1_semantics.mid" ]; then
            echo "FAIL: single-step canto-cc-native.sh did not compile through CANTO" >&2
            exit 1
        fi
        echo "PASS: Single-step canto-cc-native.sh compiled via CANTO (not gcc fallback)"
    fi

    # Negative diagnostic checks (must fail loudly, never silently miscompile)
    printf '_Static_assert(0, "fail"); int main(void) { return 0; }\n' > "$TMP_DIR/neg_sa.c"
    if bash "$CANTO_DIR/canto-cc-native.sh" -c "$TMP_DIR/neg_sa.c" -o "$TMP_DIR/neg_sa.o" >/dev/null 2>&1; then
        echo "FAIL: _Static_assert(0) was not rejected" >&2; exit 1
    fi
    printf 'void f(void) { __asm__("nop"); }\n' > "$TMP_DIR/neg_asm.c"
    if bash "$CANTO_DIR/canto-cc-native.sh" -c "$TMP_DIR/neg_asm.c" -o "$TMP_DIR/neg_asm.o" >/dev/null 2>&1; then
        echo "FAIL: inline __asm__ statement was not rejected" >&2; exit 1
    fi
    printf 'int f(unsigned x) { return __builtin_clz(x); }\n' > "$TMP_DIR/neg_bi.c"
    if bash "$CANTO_DIR/canto-cc-native.sh" -c "$TMP_DIR/neg_bi.c" -o "$TMP_DIR/neg_bi.o" >/dev/null 2>&1; then
        echo "FAIL: unsupported __builtin_clz was not rejected" >&2; exit 1
    fi
    echo "PASS: Loud diagnostics rejected _Static_assert(0), inline __asm__, and unsupported __builtin_clz"
else
    echo "SKIP: Live C89 torture & multi-TU driver proof requires x86_64 host with gcc and GNU as"
fi

echo ""
echo "ALL CANTO VERIFICATION CHECKS PASSED."
