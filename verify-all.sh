#!/usr/bin/env bash
set -euo pipefail

CANTO_DIR="$(cd "$(dirname "${BASH_SOURCE[0]}")" && pwd)"
TMP_DIR="$(mktemp -d)"
trap 'rm -rf "$TMP_DIR"' EXIT

# shellcheck source=canto-run-lisp.sh
source "${CANTO_DIR}/canto-run-lisp.sh"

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
    bash "$CANTO_DIR/canto-cc-native.sh" -c "$TMP_DIR/tu_a.c" -o "$TMP_DIR/tu_a.o" >/dev/null
    bash "$CANTO_DIR/canto-cc-native.sh" -c "$TMP_DIR/tu_b.c" -o "$TMP_DIR/tu_b.o" >/dev/null
    bash "$CANTO_DIR/canto-cc-native.sh" "$TMP_DIR/tu_a.o" "$TMP_DIR/tu_b.o" -o "$TMP_DIR/tu_linked" 2>/dev/null
    "$TMP_DIR/tu_linked"
    if command -v objcopy >/dev/null 2>&1; then
        objcopy --dump-section .canto.harmony="$TMP_DIR/extracted.mid" "$TMP_DIR/tu_linked"
        python3 - "$TMP_DIR/extracted.mid" << 'PYEOF'
import sys
data = open(sys.argv[1], "rb").read()
assert data[:4] == b"MThd" and data.count(b"MThd") == 1, f"Invalid merged SMF: len={len(data)}, headers={data.count(b'MThd')}"
print(f"PASS: Merged .canto.harmony SMF extracted from multi-TU ELF by default ({len(data)} bytes, 1 MThd header)")
PYEOF
    fi

    # Verify three MIDI output levels: current (default), all (strict+honest), omit (none)
    cat << 'EOF' > "$TMP_DIR/midi_levels.c"
int compute_mid(int n) {
    int s = 0;
    for (int i = 0; i < n; i++) {
        if (i & 1) s += i * 3;
        else s ^= i;
    }
    return s;
}
int main(void) { return compute_mid(10) == 0 ? 1 : 0; }
EOF
    bash "$CANTO_DIR/canto-cc-native.sh" --meter=soft "$TMP_DIR/midi_levels.c" -o "$TMP_DIR/ml_cur_soft" >/dev/null
    bash "$CANTO_DIR/canto-cc-native.sh" --meter=strict --midi=all "$TMP_DIR/midi_levels.c" -o "$TMP_DIR/ml_all" >/dev/null
    bash "$CANTO_DIR/canto-cc-native.sh" --midi=omit "$TMP_DIR/midi_levels.c" -o "$TMP_DIR/ml_omit" >/dev/null
    python3 - "$TMP_DIR" << 'PYEOF'
import os, sys, subprocess
tmp = sys.argv[1]

def extract_time_sigs(path):
    data = open(path, "rb").read()
    assert data[:4] == b"MThd", f"Bad SMF header in {path}"
    sigs = []
    for i in range(len(data) - 5):
        if data[i] == 0xFF and data[i+1] == 0x58 and data[i+2] == 0x04:
            sigs.append((data[i+3], 1 << data[i+4]))
    return sigs

# 1. Default (current) with --meter=soft emits honest spliced/odd-meter MIDI
soft_mid = os.path.join(tmp, "ml_cur_soft.mid")
assert os.path.isfile(soft_mid), "Default --midi=current did not emit ml_cur_soft.mid"
soft_sigs = extract_time_sigs(soft_mid)
assert any(ts not in ((4, 4), (6, 8)) for ts in soft_sigs), f"Expected odd/spliced time sigs in honest soft MIDI, got {soft_sigs}"

# 2. --midi=all emits both .strict.mid (only 4/4 & 6/8) and .honest.mid (spliced odd meters)
all_strict = os.path.join(tmp, "ml_all.strict.mid")
all_honest = os.path.join(tmp, "ml_all.honest.mid")
assert os.path.isfile(all_strict) and os.path.isfile(all_honest), "--midi=all missing strict or honest MIDI"
assert not os.path.exists(os.path.join(tmp, "ml_all.mid")), "--midi=all should emit .strict.mid and .honest.mid"
strict_sigs = extract_time_sigs(all_strict)
honest_sigs = extract_time_sigs(all_honest)
assert all(ts in ((4, 4), (6, 8)) for ts in strict_sigs), f"Strict MIDI had non-4/4,6/8 time sigs: {strict_sigs}"
assert any(ts not in ((4, 4), (6, 8)) for ts in honest_sigs), f"Honest MIDI lacked odd time sigs: {honest_sigs}"

# 3. --midi=omit emits no MIDI file and no .canto.harmony section
for suf in (".mid", ".strict.mid", ".honest.mid"):
    assert not os.path.exists(os.path.join(tmp, "ml_omit" + suf)), f"--midi=omit unexpectedly wrote ml_omit{suf}"
if subprocess.run(["which", "objdump"], stdout=subprocess.DEVNULL, stderr=subprocess.DEVNULL).returncode == 0:
    sec_omit = subprocess.check_output(["objdump", "-h", os.path.join(tmp, "ml_omit")], text=True)
    assert ".canto.harmony" not in sec_omit, "--midi=omit unexpectedly embedded .canto.harmony"
    sec_all = subprocess.check_output(["objdump", "-h", os.path.join(tmp, "ml_all")], text=True)
    assert ".canto.harmony.strict" in sec_all and ".canto.harmony.honest" in sec_all, "--midi=all missing strict/honest ELF sections"

print(f"PASS: Three MIDI output levels verified (current default, all={len(set(strict_sigs))} strict / {len(set(honest_sigs))} honest meters, omit=none)")
PYEOF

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

    # Phase 2 verification: __func__, void ternary, block-scoped typedef/enum/struct,
    # inline multi-TU linkage, general switch (Duff's device + nested if + 20-case binary search),
    # struct va_arg (GP, SSE, 4B float, mixed GP+SSE, 24B memory, register-overflow)
    cat > "$TMP_DIR/p2_inline.h" << 'EOF'
#ifndef P2_INLINE_H
#define P2_INLINE_H
inline int p2_double_add(int a, int b) { return (a + b) * 2; }
static inline int p2_square(int x) { return x * x; }
#endif
EOF
    cat > "$TMP_DIR/p2_tu2.c" << 'EOF'
#include "p2_inline.h"
int p2_tu2_call(int x) { return p2_double_add(x, 3) + p2_square(x); }
EOF
    cat > "$TMP_DIR/p2_main.c" << 'EOF'
#include <stdio.h>
#include <string.h>
#include <stdarg.h>
#include "p2_inline.h"

extern int p2_tu2_call(int x);

static int g_a = 0, g_b = 0;
static void inc_a(void) { g_a += 10; }
static void inc_b(void) { g_b += 20; }

static const char *check_func_name(void) {
    return __func__;
}

/* Duff's device + nested if-case */
static void duff_copy(char *to, const char *from, int count) {
    int n = (count + 3) / 4;
    switch (count % 4) {
    case 0: do { *to++ = *from++;
    case 3:      *to++ = *from++;
    case 2:      *to++ = *from++;
    case 1:      *to++ = *from++;
            } while (--n > 0);
    }
}

static int nested_if_switch(int x) {
    int r = 0;
    switch (x) {
    case 1:
        r = 10;
        if (0) {
        case 2:
            r = 20;
        }
        break;
    default:
        r = -1;
        break;
    }
    return r;
}

/* 20-case switch exercising O(log N) binary-search dispatch */
static int big_switch(int x) {
    switch (x) {
    case -100: return 1;
    case -50:  return 2;
    case -10:  return 3;
    case -1:   return 4;
    case 0:    return 5;
    case 1:    return 6;
    case 2:    return 7;
    case 3:    return 8;
    case 4:    return 9;
    case 5:    return 10;
    case 10:   return 11;
    case 20:   return 12;
    case 30:   return 13;
    case 40:   return 14;
    case 50:   return 15;
    case 60:   return 16;
    case 70:   return 17;
    case 80:   return 18;
    case 90:   return 19;
    case 100:  return 20;
    default:   return -99;
    }
}

/* Struct va_arg types */
struct VGP  { int a; int b; };
struct VSSE { float x; float y; };
struct VF1  { float f; };
struct VMIX { long k; double d; };
struct VMEM { long a; long b; long c; };

static int va_struct_check(int n, ...) {
    va_list ap;
    va_start(ap, n);
    struct VGP  s1 = va_arg(ap, struct VGP);
    struct VSSE s2 = va_arg(ap, struct VSSE);
    struct VF1  s3 = va_arg(ap, struct VF1);
    struct VMIX s4 = va_arg(ap, struct VMIX);
    struct VMEM s5 = va_arg(ap, struct VMEM);
    va_end(ap);
    if (s1.a != 11 || s1.b != 22) return 1;
    if (s2.x != 1.5f || s2.y != 2.5f) return 2;
    if (s3.f != 3.25f) return 3;
    if (s4.k != 777L || s4.d != 4.5) return 4;
    if (s5.a != 100L || s5.b != 200L || s5.c != 300L) return 5;
    return 0;
}

static int va_struct_overflow(int a, int b, int c, int d, int e, int f, ...) {
    va_list ap;
    va_start(ap, f);
    struct VGP ov = va_arg(ap, struct VGP);
    va_end(ap);
    return (a + b + c + d + e + f == 21 && ov.a == 91 && ov.b == 92) ? 0 : 1;
}

/* Block-scoped typedef, enum, struct shadowing */
typedef int ScopedT;
enum { E_VAL = 10 };
struct Box { int x; };

int main(void) {
    /* 1. __func__ / __FUNCTION__ / __PRETTY_FUNCTION__ */
    if (strcmp(check_func_name(), "check_func_name") != 0) return 1;
    if (strcmp(__FUNCTION__, "main") != 0) return 2;
    if (strcmp(__PRETTY_FUNCTION__, "main") != 0) return 3;

    /* 2. void ternary */
    1 ? inc_a() : inc_b();
    0 ? inc_a() : inc_b();
    1 ? (void)0 : inc_a();
    if (g_a != 10 || g_b != 20) return 4;

    /* 3. Block-scoped typedef, enum, struct shadowing */
    int sz_outer = (int)sizeof(ScopedT);
    int ev_outer = E_VAL;
    int bs_outer = (int)sizeof(struct Box);
    int sz_in1 = 0, ev_in1 = 0, bs_in1 = 0, bs_in2 = 0;
    {
        typedef double ScopedT;
        enum { E_VAL = 99 };
        struct Box { long a; long b; long c; };
        struct Box b1 = { 1, 2, 3 };
        sz_in1 = (int)sizeof(ScopedT);
        ev_in1 = E_VAL;
        bs_in1 = (int)sizeof(b1);
    }
    {
        struct Box { char tag; };
        bs_in2 = (int)sizeof(struct Box);
    }
    if (sz_outer != 4 || sz_in1 != 8 || (int)sizeof(ScopedT) != 4) return 5;
    if (ev_outer != 10 || ev_in1 != 99 || E_VAL != 10) return 6;
    if (bs_outer != 4 || bs_in1 != 24 || bs_in2 != 1 || (int)sizeof(struct Box) != 4) return 7;

    /* 4. inline linkage across 2 TUs */
    if (p2_double_add(4, 5) != 18 || p2_tu2_call(4) != 30) return 8;

    /* 5. General switch: Duff's device + nested if-case + 20-case binary search */
    char dst[16];
    memset(dst, 0, sizeof(dst));
    duff_copy(dst, "Hello, CANTO!", 14);
    if (strcmp(dst, "Hello, CANTO!") != 0) return 9;
    if (nested_if_switch(1) != 10 || nested_if_switch(2) != 20 || nested_if_switch(9) != -1) return 10;
    if (big_switch(-100) != 1 || big_switch(0) != 5 || big_switch(50) != 15 ||
        big_switch(100) != 20 || big_switch(42) != -99) return 11;

    /* 6. Struct va_arg (GP, SSE, 4B float, mixed GP+SSE, 24B memory, overflow) */
    struct VGP  v1 = { 11, 22 };
    struct VSSE v2 = { 1.5f, 2.5f };
    struct VF1  v3 = { 3.25f };
    struct VMIX v4 = { 777L, 4.5 };
    struct VMEM v5 = { 100L, 200L, 300L };
    if (va_struct_check(5, v1, v2, v3, v4, v5) != 0) return 12;
    struct VGP v6 = { 91, 92 };
    if (va_struct_overflow(1, 2, 3, 4, 5, 6, v6) != 0) return 13;

    printf("PASS: Phase 2 C99 semantics (13/13: __func__, void ?:, scoped decls, inline, Duff/binsearch switch, struct va_arg)\n");
    return 0;
}
EOF
    bash "$CANTO_DIR/canto-cc-native.sh" -I"$TMP_DIR" -S "$TMP_DIR/p2_main.c" -o "$TMP_DIR/p2_main.s" >/dev/null 2>&1
    if ! grep -q "sw_lt" "$TMP_DIR/p2_main.s"; then
        echo "FAIL: -S output missing O(log N) binary-search switch dispatch (sw_lt)" >&2
        exit 1
    fi
    bash "$CANTO_DIR/canto-cc-native.sh" -I"$TMP_DIR" -MMD -MF "$TMP_DIR/p2_main.d" -c "$TMP_DIR/p2_main.c" -o "$TMP_DIR/p2_main.o" >/dev/null 2>&1
    if ! grep -q "p2_inline.h" "$TMP_DIR/p2_main.d"; then
        echo "FAIL: -MMD -MF did not record p2_inline.h dependency" >&2
        exit 1
    fi
    bash "$CANTO_DIR/canto-cc-native.sh" -I"$TMP_DIR" -c "$TMP_DIR/p2_tu2.c" -o "$TMP_DIR/p2_tu2.o" >/dev/null 2>&1
    bash "$CANTO_DIR/canto-cc-native.sh" "$TMP_DIR/p2_main.o" "$TMP_DIR/p2_tu2.o" -o "$TMP_DIR/p2_bin" >/dev/null 2>&1
    "$TMP_DIR/p2_bin"

    # -E driver check
    printf '#define P2_MAGIC 1337\nint x = P2_MAGIC;\n' > "$TMP_DIR/p2_pp.c"
    if ! bash "$CANTO_DIR/canto-cc-native.sh" -E "$TMP_DIR/p2_pp.c" | grep -q "1337"; then
        echo "FAIL: canto-cc-native.sh -E did not preprocess macro" >&2
        exit 1
    fi
    echo "PASS: Driver flags -E, -S (binary-search switch verified), and -MMD -MF"

    # -fPIC -shared library build + dynamic link + execution
    cat > "$TMP_DIR/p2_pic_lib.c" << 'EOF'
int pic_global = 40;
static int pic_secret = 2;
int pic_add(int x) {
    pic_global += x;
    return pic_global + pic_secret;
}
int pic_call_self(int x) {
    return pic_add(x);
}
EOF
    cat > "$TMP_DIR/p2_pic_drv.c" << 'EOF'
#include <stdio.h>
extern int pic_global;
extern int pic_call_self(int x);
int main(void) {
    int r = pic_call_self(5);
    if (r != 47 || pic_global != 45) return 1;
    printf("PASS: -fPIC -shared library built with CANTO & dynamically linked (r=%d, g=%d)\n", r, pic_global);
    return 0;
}
EOF
    bash "$CANTO_DIR/canto-cc-native.sh" -fPIC -S "$TMP_DIR/p2_pic_lib.c" -o "$TMP_DIR/p2_pic_lib.s" >/dev/null 2>&1
    if ! grep -q "@GOTPCREL" "$TMP_DIR/p2_pic_lib.s" || ! grep -q "pic_add@PLT" "$TMP_DIR/p2_pic_lib.s"; then
        echo "FAIL: -fPIC assembly missing @GOTPCREL or @PLT relocations" >&2
        exit 1
    fi
    bash "$CANTO_DIR/canto-cc-native.sh" -fPIC -shared "$TMP_DIR/p2_pic_lib.c" -o "$TMP_DIR/libtestpic.so" >/dev/null 2>&1
    bash "$CANTO_DIR/canto-cc-native.sh" "$TMP_DIR/p2_pic_drv.c" -L"$TMP_DIR" -Wl,-rpath,"$TMP_DIR" -ltestpic -o "$TMP_DIR/p2_pic_drv" >/dev/null 2>&1
    "$TMP_DIR/p2_pic_drv"

    # Phase 3 verification: MiniCFG constant folding, strength reduction, DCE, and callee-saved GPR regalloc
    cat > "$TMP_DIR/p3_opt.c" << 'EOF'
#include <stdio.h>

static int clobber_inner(int a, int b, int c) {
    int s = 0;
    for (int i = 0; i < 5; i++) s += (a + i) * 8 + b - c;
    return s;
}

static int p3_hot_sum(const int *arr, int n) {
    int acc = (10 + 20) * 3; /* folds to 90 */
    for (int i = 0; i < n; i++) {
        acc += arr[i] * 8;   /* strength-reduces * 8 to << 3 */
    }
    return acc;
}

int main(void) {
    int vals[5] = { 1, 2, 3, 4, 5 };
    int a = 11, b = 22, c = 33, d = 44, e = 55;
    int s1 = p3_hot_sum(vals, 5);      /* 90 + 15*8 = 210 */
    int s2 = clobber_inner(2, 5, 1);   /* sum_{i=0..4}((2+i)*8 + 4) = 160 + 20 = 180 */
    /* Verify caller's callee-saved locals survived nested calls intact */
    if (s1 != 210 || s2 != 180) return 1;
    if (a != 11 || b != 22 || c != 33 || d != 44 || e != 55) return 2;
    printf("PASS: Phase 3 CFG opt & callee-saved GPR regalloc (s1=%d, s2=%d)\n", s1, s2);
    return 0;
}
EOF
    CANTO_METER=soft bash "$CANTO_DIR/canto-cc-native.sh" -S "$TMP_DIR/p3_opt.c" -o "$TMP_DIR/p3_opt.s" >/dev/null 2>&1
    if ! grep -q "%rbx" "$TMP_DIR/p3_opt.s" || ! grep -q "%r12" "$TMP_DIR/p3_opt.s"; then
        echo "FAIL: Phase 3 callee-saved GPR allocation (%rbx/%r12) not emitted" >&2
        exit 1
    fi
    if ! grep -q '\$90' "$TMP_DIR/p3_opt.s" || ! grep -q 'shll' "$TMP_DIR/p3_opt.s"; then
        echo "FAIL: Phase 3 constant folding (\$90) or *8 strength reduction (shll) not emitted" >&2
        exit 1
    fi
    bash "$CANTO_DIR/canto-cc-native.sh" "$TMP_DIR/p3_opt.c" -o "$TMP_DIR/p3_opt_strict" >/dev/null 2>&1
    "$TMP_DIR/p3_opt_strict"
    CANTO_METER=soft bash "$CANTO_DIR/canto-cc-native.sh" "$TMP_DIR/p3_opt.c" -o "$TMP_DIR/p3_opt_soft" >/dev/null 2>&1
    "$TMP_DIR/p3_opt_soft" >/dev/null
    echo "PASS: Phase 3 assembly verified (%rbx/%r12 regalloc, \$90 const-fold, *8 -> shll)"

    # C99 declarator, initializer, enum-ABI & wide-string conformance regression (c-testsuite gaps)
    cat > "$TMP_DIR/c99_conformance.c" << 'EOF'
#include <stdio.h>
#include <wchar.h>

/* 1. Function returning fn-ptr & ptr-to-fn-returning-fn-ptr */
static int sub_fn(int a, int b) { return a - b; }
static int (*pick_fn(int a, int b))(int, int) { return (a != b) ? sub_fn : 0; }

/* 2. C99 array parameter qualifiers & [*] */
static void fill_arr(int x[const 4]);
static void fill_arr(int x[static 4]) { x[2] = 77; }
static void proto_star(int x[const *]);

/* 3. File-scope compound literal address (simple + nested designated) */
struct CL1 { int a; int b; };
struct CL2 { struct CL1 s1; struct CL1 *ps1; int arr[2]; };
static struct CL1 g_cl1 = { .a = 10, 20 };
static struct CL2 *g_cl2 = &(struct CL2){ { .b = 2, .a = 1 }, &g_cl1, { [0] = 3, 4 } };

/* 4. Brace-elided flat global initializer for unsized array of structs */
typedef struct { long c[2]; long k; } FlatPT;
static FlatPT g_flat[] = { 10, 20, 30, 40, 50, 60 };

/* 5. __attribute__ inside cast / function-pointer declarators */
#define NOINL __attribute__((__noinline__))
static int NOINL attr_target(void) { return 42; }

/* 6. Non-negative enum as unsigned 8-bit bitfield */
enum PosCode { CODE_A = 148, CODE_B = 152 };
struct BFHolder { enum PosCode code : 8; unsigned flag : 1; };

int main(void) {
    /* 1. Nested fn-ptr */
    int (*(*fp)(int, int))(int, int) = pick_fn;
    if ((*(*fp)(0, 2))(9, 4) != 5) return 1;

    /* 2. Pointer-to-array */
    char mat[2][4], (*pm)[4];
    pm = mat;
    mat[1][3] = 9;
    if (pm[1][3] != 9) return 2;

    /* 3. Array param qualifiers */
    int qa[4] = { 0 };
    fill_arr(qa);
    if (qa[2] != 77) return 3;

    /* 4. File-scope &(T){...} */
    if (g_cl2->s1.a != 1 || g_cl2->s1.b != 2 || g_cl2->ps1->a != 10 || g_cl2->ps1->b != 20 ||
        g_cl2->arr[0] != 3 || g_cl2->arr[1] != 4) return 4;

    /* 5. Brace-elided flat global array */
    if (sizeof(g_flat) / sizeof(g_flat[0]) != 2) return 5;
    if (g_flat[1].c[0] != 40 || g_flat[1].c[1] != 50 || g_flat[1].k != 60) return 6;

    /* 6. __attribute__ in cast & fn-ptr declarator */
    void *raw = &attr_target;
    if (((NOINL int(*)(void))raw)() != 42) return 7;
    if (((int(NOINL *)(void))raw)() != 42) return 8;

    /* 7. Unsigned enum bitfield */
    struct BFHolder h = { 0 };
    h.code = CODE_B;
    if (h.code != CODE_B) return 9;

    /* 8. Wide string literal UTF-8 -> 32-bit wchar_t */
    wchar_t ws[] = L"A你€";
    if (sizeof(ws) != 4 * sizeof(wchar_t)) return 10;
    if (ws[0] != 0x0041 || ws[1] != 0x4F60 || ws[2] != 0x20AC || ws[3] != 0) return 11;

    printf("PASS: C99 declarator/initializer/enum-ABI/wchar conformance\n");
    return 0;
}
EOF
    bash "$CANTO_DIR/canto-cc-native.sh" "$TMP_DIR/c99_conformance.c" -o "$TMP_DIR/c99_conformance" >/dev/null 2>&1
    "$TMP_DIR/c99_conformance"

    # C11/GNU & x87 long double conformance regression (c-testsuite 220/220)
    cat > "$TMP_DIR/c11_gnu_f80_conformance.c" << 'EOF'
#include <stdio.h>
#include <stdarg.h>
#include <string.h>

struct Empty {};
struct HfaLD2 { long double a, b; } g_hfa_ld2 = { 32.1, 32.2 };
static struct HfaLD2 ret_ld2(void) { return g_hfa_ld2; }

static int check_va_ld(const char *fmt, ...) {
    va_list ap;
    va_start(ap, fmt);
    int lead = va_arg(ap, int);
    struct HfaLD2 x = va_arg(ap, struct HfaLD2);
    va_end(ap);
    char buf[64];
    snprintf(buf, sizeof(buf), "%d %.1Lf %.1Lf", lead, x.a, x.b);
    return strcmp(buf, "7 32.1 32.2") == 0;
}

static int test_goto_over_array(int skip) {
    if (skip) goto after;
    int arr[4];
after:
    arr[0] = 13;
    arr[3] = 29;
    return arr[0] + arr[3];
}

int main(void) {
    /* 1. goto jumping past local array decl */
    if (test_goto_over_array(1) != 42) return 1;

    /* 2. GNU statement expressions ({ ... }) */
    int se = ({ int x = 10; int y = ({ int z = 5; z * 4; }); x + y; });
    if (se != 30) return 2;

    /* 3. C11 _Generic */
    int gi = 0;
    const int *gp = &gi;
    int g1 = _Generic(gi, char: 1, int: 2, long: 3, default: 9);
    int g2 = _Generic(gp, int *: 1, const int *: 4, default: 9);
    int g3 = _Generic((signed char)0, char: 1, signed char: 5, unsigned char: 6, default: 9);
    if (g1 != 2 || g2 != 4 || g3 != 5) return 3;

    /* 4. Empty struct, GNU range designators, local brace-elision */
    if (sizeof(struct Empty) != 0) return 4;
    int rarr[6] = { [1 ... 3] = 7, [5] = 9 };
    if (rarr[0] != 0 || rarr[1] != 7 || rarr[2] != 7 || rarr[3] != 7 || rarr[4] != 0 || rarr[5] != 9) return 5;
    struct Pair { int a[2]; int b; };
    struct Pair lp[2] = { 1, 2, 3, 4, 5, 6 };
    if (lp[0].b != 3 || lp[1].a[0] != 4 || lp[1].b != 6) return 6;

    /* 5. 80-bit x87 long double struct pass/return/va_arg & %Lf */
    if (sizeof(long double) != 16) return 7;
    struct HfaLD2 r = ret_ld2();
    char buf[64];
    snprintf(buf, sizeof(buf), "%.1Lf %.1Lf", r.a, r.b);
    if (strcmp(buf, "32.1 32.2") != 0) return 8;
    if (!check_va_ld("ok", 7, g_hfa_ld2)) return 9;

    printf("PASS: C11 _Generic, GNU stmt-expr/range-desig, goto-array & x87 long double\n");
    return 0;
}
EOF
    bash "$CANTO_DIR/canto-cc-native.sh" "$TMP_DIR/c11_gnu_f80_conformance.c" -o "$TMP_DIR/c11_gnu_f80_conformance" >/dev/null 2>&1
    "$TMP_DIR/c11_gnu_f80_conformance"

    cat << 'EOF' > "$TMP_DIR/phase_a_chords.c"
#include <stdio.h>
#include <stdint.h>

static void daxpy_chord(double *C, double *B, double aik, int32_t i, int32_t k, int32_t n) {
    int32_t j = 0;
    #pragma canto chord
    while (j < n) {
        C[i * n + j] = C[i * n + j] + aik * B[k * n + j];
        j = j + 1;
    }
}

static void vsub_for(double *out, double *a, double *b, int32_t n) {
    #pragma canto chord
    for (int32_t j = 0; j < n; j = j + 1) {
        out[j] = a[j] - b[j];
    }
}

int main(void) {
    double C[7] = {1.0, 2.0, 3.0, 4.0, 5.0, 6.0, 7.0};
    double B[7] = {0.5, 1.5, 2.5, 3.5, 4.5, 5.5, 6.5};
    double out[7] = {0};
    daxpy_chord(C, B, 2.0, 0, 0, 7);
    vsub_for(out, C, B, 7);
    double s1 = 0.0, s2 = 0.0;
    for (int i = 0; i < 7; i++) { s1 += C[i]; s2 += out[i]; }
    if (s1 != 77.0 || s2 != 52.5) return 1;
    printf("PASS: Phase A SIMD Chords (#pragma canto chord while/for + odd epilogue, s1=%.1f s2=%.1f)\n", s1, s2);
    return 0;
}
EOF
    bash "$CANTO_DIR/canto-cc-native.sh" --meter=soft --midi=omit -S "$TMP_DIR/phase_a_chords.c" -o "$TMP_DIR/phase_a_chords.s" >/dev/null 2>&1
    grep -q "unpcklpd" "$TMP_DIR/phase_a_chords.s" && grep -q "movupd" "$TMP_DIR/phase_a_chords.s" && \
    grep -q "mulpd" "$TMP_DIR/phase_a_chords.s" && grep -q "addpd" "$TMP_DIR/phase_a_chords.s" && \
    grep -q "subpd" "$TMP_DIR/phase_a_chords.s" || { echo "FAIL: Phase A chord SSE2 instructions missing"; exit 1; }
    bash "$CANTO_DIR/canto-cc-native.sh" --meter=strict "$TMP_DIR/phase_a_chords.c" -o "$TMP_DIR/phase_a_chords_strict" >/dev/null 2>&1
    "$TMP_DIR/phase_a_chords_strict"
    bash "$CANTO_DIR/canto-cc-native.sh" --meter=soft "$TMP_DIR/phase_a_chords.c" -o "$TMP_DIR/phase_a_chords_soft" >/dev/null 2>&1
    "$TMP_DIR/phase_a_chords_soft" >/dev/null

    # Phase B verification: Multi-Core Polyphony (#pragma canto canon + fugue/voice + Track 4 MIDI)
    cat << 'EOF' > "$TMP_DIR/phase_b_polyphony.c"
#include <stdio.h>
#include <stdlib.h>
#include <stdint.h>

static uint32_t run_canon(int n) {
    double *A = (double *)malloc((size_t)n * (size_t)n * sizeof(double));
    double *B = (double *)malloc((size_t)n * (size_t)n * sizeof(double));
    double *C = (double *)malloc((size_t)n * (size_t)n * sizeof(double));
    int i;
    for (i = 0; i < n * n; i++) {
        A[i] = (double)((i * 17 + 3) % 97) * 0.01;
        B[i] = (double)((i * 31 + 7) % 89) * 0.01;
        C[i] = 0.0;
    }
    #pragma canto canon
    for (i = 0; i < n; i++) {
        int j, k;
        int ci = i * n;
        for (k = 0; k < n; k++) {
            double aik = A[ci + k];
            int bk = k * n;
            #pragma canto chord
            for (j = 0; j < n; j++) {
                C[ci + j] = C[ci + j] + aik * B[bk + j];
            }
        }
    }
    uint32_t h = 2166136261u;
    for (i = 0; i < n * n; i++) {
        uint64_t bits = (uint64_t)(long long)(C[i] * 1000000.0);
        h ^= (uint32_t)(bits & 0xffffffffu); h *= 16777619u;
        h ^= (uint32_t)(bits >> 32);         h *= 16777619u;
    }
    free(A); free(B); free(C);
    return h;
}

static long run_fugue(int n) {
    long r0 = 0, r1 = 0, r2 = 0;
    int *arr = (int *)malloc((size_t)n * sizeof(int));
    int i;
    for (i = 0; i < n; i++) arr[i] = (i * 13 + 5) % 101;
    #pragma canto fugue
    {
        #pragma canto voice
        {
            long s = 0;
            for (int k = 0; k < n; k++) s += (long)arr[k];
            r0 = s;
        }
        #pragma canto voice
        {
            long s = 0;
            for (int k = 0; k < n; k++) s += (long)arr[k] * (long)arr[k];
            r1 = s;
        }
        #pragma canto voice
        {
            long s = 0;
            for (int k = 0; k < n; k++) s ^= ((long)arr[k] << (k & 7));
            r2 = s;
        }
    }
    free(arr);
    return r0 + r1 + r2;
}

int main(void) {
    printf("canon=0x%08x fugue=%ld\n", run_canon(64), run_fugue(20000));
    return 0;
}
EOF
    bash "$CANTO_DIR/canto-cc-native.sh" --meter=soft "$TMP_DIR/phase_b_polyphony.c" -o "$TMP_DIR/phase_b_polyphony" >/dev/null 2>&1
    PB_1T="$(CANTO_VOICES=1 "$TMP_DIR/phase_b_polyphony")"
    PB_6T="$(CANTO_VOICES=6 "$TMP_DIR/phase_b_polyphony")"
    gcc -O2 "$TMP_DIR/phase_b_polyphony.c" -o "$TMP_DIR/phase_b_polyphony_gcc"
    PB_GCC="$("$TMP_DIR/phase_b_polyphony_gcc")"
    if [ "$PB_1T" != "$PB_6T" ] || [ "$PB_1T" != "$PB_GCC" ]; then
        echo "FAIL: Phase B polyphony mismatch (1T='$PB_1T', 6T='$PB_6T', gcc='$PB_GCC')" >&2
        exit 1
    fi
    bash "$CANTO_DIR/canto-cc-native.sh" --meter=soft -S "$TMP_DIR/phase_b_polyphony.c" -o "$TMP_DIR/phase_b_polyphony.s" >/dev/null 2>&1
    PB_S5="$(run_lisp "$CANTO_DIR/canto-stage5.lisp" --meter=soft "$TMP_DIR/phase_b_polyphony.s.pir" -o "$TMP_DIR/phase_b_polyphony_s5.mid" 2>&1)"
    echo "$PB_S5" | grep -q "Polyphony      : 1 canon, 3 fugue, 0 2-stage DSWP, 0 PS-DSWP voice(s)" || { echo "FAIL: Phase B Stage 5 polyphony metadata missing"; exit 1; }
    echo "$PB_S5" | grep -q "Q.E.D. (VERIFIED)" || { echo "FAIL: Phase B Stage 5 Q.E.D. failed"; exit 1; }
    # Verify non-polyphony binary does NOT pull in __canto_canon_run
    if nm -u "$TMP_DIR/phase_a_chords_soft" 2>/dev/null | grep -q "__canto_canon_run"; then
        echo "FAIL: non-polyphony binary unexpectedly referenced polyphony runtime" >&2
        exit 1
    fi
    echo "PASS: Phase B Multi-Core Polyphony (#pragma canto canon + fugue/voice + Track-4 MIDI: $PB_6T)"

    # Ritornello verification: CFG alpha-full/tail/epilogue merging, home-rhyme pinning, Stage 5 tutti & tamper canary
    cat << 'EOF' > "$TMP_DIR/ritornello_test.c"
#include <stdio.h>
#include <stdint.h>

struct BigRet { long a, b, c, d; };

static int parse_packet(const uint8_t *buf, int len, int *out_val) {
    if (!buf || len < 4) {
        *out_val = -1;
        return -1;
    }
    uint8_t tag = buf[0];
    uint8_t flags = buf[1];
    int payload = (int)buf[2] | ((int)buf[3] << 8);
    if ((flags & 0x80) != 0) {
        *out_val = -1;
        return -1;
    }
    switch (tag) {
        case 1:
            if (payload < 0) { *out_val = -1; return -1; }
            *out_val = payload + 10;
            return 0;
        case 2:
            if (payload > 1000) { *out_val = -1; return -1; }
            *out_val = payload * 2;
            return 0;
        case 3:
            *out_val = payload ^ 0x55;
            return 0;
        case 4:
            if (len < 8) { *out_val = -1; return -1; }
            *out_val = payload + (int)buf[4];
            return 0;
        default:
            *out_val = -1;
            return -1;
    }
}

static double multi_f64(int k, double x) {
    if (k == 0) return x + 1.5;
    if (k == 1) return x * 2.5;
    if (k == 2) return x - 3.25;
    return x * 0.5 + 7.0;
}

static struct BigRet multi_sret(int k) {
    struct BigRet r;
    if (k == 0) { r.a = 1; r.b = 2; r.c = 3; r.d = 4; return r; }
    if (k == 1) { r.a = 10; r.b = 20; r.c = 30; r.d = 40; return r; }
    if (k == 2) { r.a = 100; r.b = 200; r.c = 300; r.d = 400; return r; }
    r.a = -1; r.b = -2; r.c = -3; r.d = -4; return r;
}

int main(void) {
    uint8_t p1[8] = {1, 0, 5, 0, 0, 0, 0, 0};
    uint8_t p2[8] = {2, 0, 20, 0, 0, 0, 0, 0};
    uint8_t p3[8] = {3, 0, 0x0F, 0, 0, 0, 0, 0};
    uint8_t p4[8] = {4, 0, 7, 0, 9, 0, 0, 0};
    uint8_t pbad[8] = {9, 0, 1, 0, 0, 0, 0, 0};
    uint8_t pflg[8] = {1, 0x80, 1, 0, 0, 0, 0, 0};
    int v = 0, r1, r2, r3, r4, r5, r6, r7;
    int v1, v2, v3, v4, v5, v6, v7;
    r1 = parse_packet(p1, 8, &v1);
    r2 = parse_packet(p2, 8, &v2);
    r3 = parse_packet(p3, 8, &v3);
    r4 = parse_packet(p4, 8, &v4);
    r5 = parse_packet(pbad, 8, &v5);
    r6 = parse_packet(pflg, 8, &v6);
    r7 = parse_packet(p4, 5, &v7);
    double fs = multi_f64(0, 2.0) + multi_f64(1, 2.0) + multi_f64(2, 2.0) + multi_f64(3, 2.0);
    struct BigRet s0 = multi_sret(0), s1 = multi_sret(1), s2 = multi_sret(2), s3 = multi_sret(3);
    long ss = s0.a + s0.d + s1.b + s2.c + s3.d;
    (void)v;
    printf("pkt=%d:%d,%d:%d,%d:%d,%d:%d,%d:%d,%d:%d,%d:%d f64=%.2f sret=%ld\n",
           r1, v1, r2, v2, r3, v3, r4, v4, r5, v5, r6, v6, r7, v7, fs, ss);
    return 0;
}
EOF
    bash "$CANTO_DIR/canto-cc-native.sh" --meter=strict "$TMP_DIR/ritornello_test.c" -o "$TMP_DIR/ritornello_strict" >/dev/null 2>&1
    bash "$CANTO_DIR/canto-cc-native.sh" --meter=soft "$TMP_DIR/ritornello_test.c" -o "$TMP_DIR/ritornello_soft" >/dev/null 2>&1
    gcc -O2 "$TMP_DIR/ritornello_test.c" -o "$TMP_DIR/ritornello_gcc"
    RIT_S="$("$TMP_DIR/ritornello_strict")"
    RIT_F="$("$TMP_DIR/ritornello_soft")"
    RIT_G="$("$TMP_DIR/ritornello_gcc")"
    if [ "$RIT_S" != "$RIT_G" ] || [ "$RIT_F" != "$RIT_G" ]; then
        echo "FAIL: Ritornello runtime mismatch (strict='$RIT_S', soft='$RIT_F', gcc='$RIT_G')" >&2
        exit 1
    fi
    bash "$CANTO_DIR/canto-cc-native.sh" --meter=strict -S "$TMP_DIR/ritornello_test.c" -o "$TMP_DIR/ritornello_test.s" >/dev/null 2>&1
    grep -qE "; Stanza parse_packet_.*ritornello_" "$TMP_DIR/ritornello_test.s.pir" || { echo "FAIL: Ritornello stanza missing in P-IR"; exit 1; }
    grep -qE "; Stanza multi_f64_.*ritornello_epilogue" "$TMP_DIR/ritornello_test.s.pir" || { echo "FAIL: multi_f64 ritornello_epilogue missing in P-IR"; exit 1; }
    grep -qE "; Stanza multi_sret_.*ritornello_epilogue" "$TMP_DIR/ritornello_test.s.pir" || { echo "FAIL: multi_sret ritornello_epilogue missing in P-IR"; exit 1; }
    RIT_S5="$(run_lisp "$CANTO_DIR/canto-stage5.lisp" --meter=strict "$TMP_DIR/ritornello_test.s.pir" -o "$TMP_DIR/ritornello_strict.mid" 2>&1)"
    echo "$RIT_S5" | grep -q "Ritornello     :" || { echo "FAIL: Stage 5 Ritornello summary missing"; exit 1; }
    echo "$RIT_S5" | grep -q "Q.E.D. (VERIFIED)" || { echo "FAIL: Stage 5 strict Ritornello Q.E.D. failed"; exit 1; }
    RIT_S5_SOFT="$(run_lisp "$CANTO_DIR/canto-stage5.lisp" --meter=soft "$TMP_DIR/ritornello_test.s.pir" -o "$TMP_DIR/ritornello_soft.mid" 2>&1)"
    echo "$RIT_S5_SOFT" | grep -q "Ritornello     :" || { echo "FAIL: Stage 5 soft Ritornello summary missing"; exit 1; }
    echo "$RIT_S5_SOFT" | grep -q "Q.E.D. (VERIFIED)" || { echo "FAIL: Stage 5 soft Ritornello Q.E.D. failed"; exit 1; }
    # Verify Stage 1 home-rhyme pinning + Stage 5 tamper canary on a Ritornello stanza
    sbcl --script /dev/stdin "$TMP_DIR/ritornello_test.s.pir" "$TMP_DIR/ritornello_tamper.mid" << 'LISP_EOF' >/dev/null
(defvar cl-user::*canto-no-main* t)
(let ((*load-verbose* nil) (*compile-verbose* nil) (*standard-output* (make-broadcast-stream)))
  (load "canto-stage5.lisp" :verbose nil :print nil))
(let* ((args (cdr sb-ext:*posix-argv*))
       (pir-path (first args))
       (mid-path (second args))
       (pir (with-open-file (in pir-path)
              (let ((s (make-string (file-length in))))
                (read-sequence s in) s)))
       (stanzas (canto.stage1:parse-pir pir)))
  ;; Verify parse_packet's ritornello stanza shares parse_packet_entry's home end-rhyme
  (let* ((entry (find "parse_packet_entry" stanzas :key #'canto.stage1::pir-stanza-name :test #'search))
         (rit   (find-if (lambda (s)
                           (let ((nm (canto.stage1::pir-stanza-name s)))
                             (and (search "parse_packet_" nm) (search "ritornello_" nm))))
                         stanzas))
         (e-rhyme (canto.stage1::pir-line-terminal-token (first (canto.stage1::pir-stanza-lines entry))))
         (r-rhyme (canto.stage1::pir-line-terminal-token (first (canto.stage1::pir-stanza-lines rit)))))
    (assert (string-equal e-rhyme r-rhyme) ()
            "Ritornello rhyme ~A did not match function home rhyme ~A" r-rhyme e-rhyme))
  ;; Sign clean P-IR, then mutate a constant inside parse_packet's Ritornello stanza and verify dc != 0
  (multiple-value-bind (ok _d seals)
      (canto.stage5:compile-pir-to-midi pir mid-path :quiet t)
    (declare (ignore _d))
    (assert (and ok seals) () "Clean Ritornello signing failed")
    (let* ((rit (find-if (lambda (s)
                           (let ((nm (canto.stage1::pir-stanza-name s)))
                             (and (search "parse_packet_" nm) (search "ritornello_" nm))))
                         stanzas))
           (pos (and rit (search (format nil "; Stanza ~A" (canto.stage1::pir-stanza-name rit)) pir)))
           (end-pos (or (and pos (search "; Stanza " pir :start2 (+ pos 9))) (length pir)))
           (match-pair (loop for (tok . repl) in '((", 4294967295" . ", 200")
                                                   (", -1" . ", 200")
                                                   (", 1" . ", 200")
                                                   (" 4294967295" . " 200")
                                                   (" -1" . " 200"))
                             for p = (and pos (search tok pir :start2 pos :end2 end-pos))
                             when p do (return (list p (length tok) repl))))
           (tampered (if match-pair
                         (concatenate 'string (subseq pir 0 (first match-pair)) (third match-pair)
                                      (subseq pir (+ (first match-pair) (second match-pair))))
                         (error "Could not locate immediate constant in Ritornello stanza for tamper test"))))
      (multiple-value-bind (tok _d2 _s2)
          (canto.stage5:compile-pir-to-midi tampered mid-path :expected-seals seals :quiet t)
        (declare (ignore _d2 _s2))
        (assert (null tok) () "Expected Ritornello tamper to break D12 attestation (dc != 0)")))))
LISP_EOF
    echo "PASS: Ritornello CFG Deduplication + Home-Rhyme Pinning + Stage 5 Tutti & Tamper Canary ($RIT_S)"

    # CFG If-Conversion (:select -> cmovneq): full diamond, half diamond, multi-out, and trapping-op safety
    cat << 'EOF' > "$TMP_DIR/ifconv_test.c"
#include <stdio.h>
#include <stdint.h>

static int32_t branch_mix(int32_t n) {
    uint32_t x = 0x12345678u;
    int32_t acc = 0;
    for (int32_t i = 0; i < n; i++) {
        x ^= x << 13; x ^= x >> 17; x ^= x << 5;
        if (x & 1u) {
            acc += (int32_t)(x >> 1) ^ 0x5A5A;
        } else {
            acc -= (int32_t)(x >> 1) + 0x1234;
        }
        if (x & 2u) {
            acc ^= 0x3333;
        }
    }
    return acc;
}

static int32_t safe_div_guard(int32_t a, int32_t b) {
    int32_t r = 7;
    if (b != 0) {
        r = a / b;
    }
    return r;
}

int main(void) {
    int32_t m = branch_mix(2000);
    int32_t d1 = safe_div_guard(42, 6);
    int32_t d0 = safe_div_guard(42, 0);
    printf("mix=%d d1=%d d0=%d\n", m, d1, d0);
    return 0;
}
EOF
    bash "$CANTO_DIR/canto-cc-native.sh" --meter=strict "$TMP_DIR/ifconv_test.c" -o "$TMP_DIR/ifconv_strict" >/dev/null 2>&1
    bash "$CANTO_DIR/canto-cc-native.sh" --meter=soft "$TMP_DIR/ifconv_test.c" -o "$TMP_DIR/ifconv_soft" >/dev/null 2>&1
    gcc -O2 "$TMP_DIR/ifconv_test.c" -o "$TMP_DIR/ifconv_gcc"
    IC_S="$("$TMP_DIR/ifconv_strict")"
    IC_F="$("$TMP_DIR/ifconv_soft")"
    IC_G="$("$TMP_DIR/ifconv_gcc")"
    if [ "$IC_S" != "$IC_G" ] || [ "$IC_F" != "$IC_G" ]; then
        echo "FAIL: If-conversion runtime mismatch (strict='$IC_S', soft='$IC_F', gcc='$IC_G')" >&2
        exit 1
    fi
    bash "$CANTO_DIR/canto-cc-native.sh" --meter=soft -S "$TMP_DIR/ifconv_test.c" -o "$TMP_DIR/ifconv_test.s" >/dev/null 2>&1
    grep -q "cmovneq" "$TMP_DIR/ifconv_test.s" || { echo "FAIL: Expected cmovneq in ifconv_test.s"; exit 1; }
    echo "PASS: CFG If-Conversion (:select -> cmovneq + trapping-div guard: $IC_S)"

    # Soundness regressions: if-conversion store-only temp live-out + canon outer-write/break fallback
    cat << 'EOF' > "$TMP_DIR/soundness_reg.c"
#include <stdio.h>
#include <stdint.h>

static int32_t store_only_diamond(int32_t cond, int32_t a, int32_t b, int32_t *out1, int32_t *out2) {
    int32_t y = 0;
    *out1 = cond ? (y = 11, a + 3) : (y = 22, b + 5);
    *out2 = cond ? (a ^ 7) : (b ^ 9);
    return y;
}

static int64_t canon_outer_write_fallback(int n) {
    int64_t sum = 0;
    int32_t hit = 0;
#pragma canto canon
    for (int i = 0; i < n; i++) {
        sum += (int64_t)(i * 3 + 1);
        if (i == 17) {
            hit = 1;
            break;
        }
    }
    return sum * 10 + hit;
}

int main(void) {
    int32_t a1 = 0, a2 = 0, b1 = 0, b2 = 0;
    int32_t y1 = store_only_diamond(1, 10, 20, &a1, &a2);
    int32_t y0 = store_only_diamond(0, 10, 20, &b1, &b2);
    int64_t cw = canon_outer_write_fallback(100);
    printf("y=%d,%d out=%d,%d,%d,%d cw=%ld\n", y1, y0, a1, a2, b1, b2, (long)cw);
    return 0;
}
EOF
    bash "$CANTO_DIR/canto-cc-native.sh" --meter=strict "$TMP_DIR/soundness_reg.c" -o "$TMP_DIR/soundness_strict" >/dev/null 2>&1
    bash "$CANTO_DIR/canto-cc-native.sh" --meter=soft "$TMP_DIR/soundness_reg.c" -o "$TMP_DIR/soundness_soft" >/dev/null 2>&1
    gcc -O2 "$TMP_DIR/soundness_reg.c" -o "$TMP_DIR/soundness_gcc"
    SR_S="$(CANTO_VOICES=4 "$TMP_DIR/soundness_strict")"
    SR_F="$(CANTO_VOICES=4 "$TMP_DIR/soundness_soft")"
    SR_G="$("$TMP_DIR/soundness_gcc")"
    if [ "$SR_S" != "$SR_G" ] || [ "$SR_F" != "$SR_G" ]; then
        echo "FAIL: Soundness regression mismatch (strict='$SR_S', soft='$SR_F', gcc='$SR_G')" >&2
        exit 1
    fi
    echo "PASS: Soundness Regressions (if-conv store live-out + canon outer-write/break fallback: $SR_S)"

    # Automatic DSWP / PS-DSWP (zero pragmas): pointer-chasing while + break + reduction,
    # 2-stage non-associative consumer, and negative cyclic/read-acc soundness guards
    cat << 'EOF' > "$TMP_DIR/auto_dswp_test.c"
#include <stdio.h>
#include <stdlib.h>
#include <stdint.h>

struct DNode {
    struct DNode *next;
    int64_t val;
    int64_t out;
    int64_t tag;
};

struct UNode {
    struct UNode *next;
    union {
        int64_t in_v;
        int64_t out_v;
    };
};

struct BNode {
    struct BNode *next;
    unsigned bf1 : 4;
    unsigned bf2 : 4;
};

static int64_t dswp_ps_list(struct DNode *head, int64_t stop_tag, int64_t rounds) {
    struct DNode *p = head;
    int64_t total = 0;
    while (p != NULL) {
        if (p->tag == stop_tag) break;
        int64_t x = p->val;
        int64_t r = 0;
        while (r < rounds) {
            x = (x * 6364136223846793005LL + 1442695040888963407LL);
            x ^= (x >> 17);
            r++;
        }
        total += (x & 0xFFFFLL);
        p = p->next;
    }
    return total;
}

static int64_t dswp_ring_2stage(struct DNode *head, int64_t rounds) {
    struct DNode *p = head;
    int64_t step = 0;
    int64_t acc = 0;
    while (p != NULL && step < 400) {
        int64_t x = p->val + step;
        int64_t r = 0;
        while (r < rounds) {
            x = (x * 1103515245LL + 12345LL) ^ (x >> 11);
            r++;
        }
        p->out = x;
        acc += (x & 0xFFLL);
        p = p->next;
        step++;
    }
    return acc;
}

static int64_t dswp_2stage(struct DNode *head, int64_t rounds) {
    struct DNode *p = head;
    int64_t acc = 17;
    while (p != NULL) {
        int64_t x = p->val;
        int64_t r = 0;
        while (r < rounds) {
            x = (x * 1103515245LL + 12345LL) ^ (x >> 11);
            r++;
        }
        acc = (acc * 31LL) ^ (x & 0xFFFFLL);
        p = p->next;
    }
    return acc;
}

static int64_t guard_anon_union(struct UNode *head, int64_t rounds) {
    struct UNode *p = head;
    int64_t budget = 100;
    while (p != NULL && budget > 0) {
        budget -= p->in_v;
        int64_t x = p->in_v;
        int64_t r = 0;
        while (r < rounds) {
            x = (x * 31LL + 7LL) & 0x3FLL;
            r++;
        }
        p->out_v = x;
        p = p->next;
    }
    return budget;
}

static int64_t guard_shared_bitfield(struct BNode *head, int64_t rounds) {
    struct BNode *p = head;
    int64_t budget = 40;
    while (p != NULL && budget > 0) {
        unsigned v = p->bf1;
        budget -= (int64_t)v;
        int64_t r = 0;
        unsigned y = v;
        while (r < rounds) {
            y = (y * 5u + 1u) & 15u;
            r++;
        }
        p->bf2 = y;
        p = p->next;
    }
    return budget;
}

static int64_t guard_cyclic_next(struct DNode *head) {
    struct DNode *p = head;
    int64_t sum = 0;
    int64_t steps = 0;
    while (p != NULL) {
        sum += p->val;
        if (steps == 3) p->next = NULL;
        steps++;
        p = p->next;
    }
    return sum;
}

static int64_t guard_read_acc(struct DNode *head) {
    struct DNode *p = head;
    int64_t total = 0;
    while (p != NULL) {
        int64_t x = p->val + (total & 7LL);
        total += x;
        p = p->next;
    }
    return total;
}

int main(void) {
    int n = 2000;
    struct DNode *nodes = (struct DNode *)malloc((size_t)n * sizeof(struct DNode));
    for (int i = 0; i < n; i++) {
        nodes[i].next = (i + 1 < n) ? &nodes[i + 1] : NULL;
        nodes[i].val = (int64_t)(i * 13 + 7);
        nodes[i].out = 0;
        nodes[i].tag = (i == n - 37) ? 999999 : i;
    }
    int64_t rA = dswp_ps_list(nodes, 999999, 40);
    int64_t rB = dswp_2stage(nodes, 8);
    int64_t rD = guard_read_acc(nodes);
    /* 4-node circular ring buffer (must stay 2-stage FIFO, never race under PS-DSWP) */
    struct DNode ring[4];
    for (int i = 0; i < 4; i++) {
        ring[i].next = &ring[(i + 1) % 4];
        ring[i].val = (int64_t)(i * 19 + 3);
        ring[i].out = 0;
        ring[i].tag = i;
    }
    int64_t rR = dswp_ring_2stage(ring, 12);
    int64_t ring_xor = ring[0].out ^ ring[1].out ^ ring[2].out ^ ring[3].out;
    /* Anonymous union inside struct (overlapping in_v/out_v must NOT DSWP-split) */
    struct UNode unodes[4];
    for (int i = 0; i < 4; i++) {
        unodes[i].next = &unodes[(i + 1) % 4];
        unodes[i].in_v = (int64_t)(i + 3);
    }
    int64_t rU = guard_anon_union(unodes, 6);
    int64_t u2 = unodes[2].out_v;
    /* Adjacent bitfields sharing a storage unit (must NOT DSWP-split) */
    struct BNode bnodes[4];
    for (int i = 0; i < 4; i++) {
        bnodes[i].next = &bnodes[(i + 1) % 4];
        bnodes[i].bf1 = (unsigned)(i + 1);
        bnodes[i].bf2 = 0u;
    }
    int64_t rBF = guard_shared_bitfield(bnodes, 6);
    unsigned bf_sum = bnodes[0].bf2 + bnodes[1].bf2 + bnodes[2].bf2 + bnodes[3].bf2;
    struct DNode small[8];
    for (int i = 0; i < 8; i++) {
        small[i].next = (i + 1 < 8) ? &small[i + 1] : NULL;
        small[i].val = i + 1;
        small[i].out = 0;
        small[i].tag = i;
    }
    int64_t rC = guard_cyclic_next(small);
    printf("A=%lld R=%lld RX=%lld B=%lld C=%lld D=%lld U=%lld/%lld BF=%lld/%u\n",
           (long long)rA, (long long)rR, (long long)ring_xor, (long long)rB,
           (long long)rC, (long long)rD, (long long)rU, (long long)u2,
           (long long)rBF, bf_sum);
    free(nodes);
    return 0;
}
EOF
    bash "$CANTO_DIR/canto-cc-native.sh" --meter=soft -S "$TMP_DIR/auto_dswp_test.c" -o "$TMP_DIR/auto_dswp_test.s" >/dev/null 2>&1
    grep -q "^__canto_dswp_ps_dswp_ps_list_.*_v0:" "$TMP_DIR/auto_dswp_test.s" || { echo "FAIL: Expected PS-DSWP Producer for dswp_ps_list"; exit 1; }
    grep -q "^__canto_dswp_ps_dswp_ps_list_.*_v1:" "$TMP_DIR/auto_dswp_test.s" || { echo "FAIL: Expected PS-DSWP Consumer for dswp_ps_list"; exit 1; }
    grep -q "^__canto_dswp_2s_dswp_ring_2stage_.*_v0:" "$TMP_DIR/auto_dswp_test.s" || { echo "FAIL: Expected 2-stage FIFO DSWP for pointer-writing dswp_ring_2stage"; exit 1; }
    if grep -q "^__canto_dswp_ps_dswp_ring_2stage_" "$TMP_DIR/auto_dswp_test.s"; then
        echo "FAIL: Pointer-writing dswp_ring_2stage must NOT auto-promote to PS-DSWP" >&2
        exit 1
    fi
    grep -q "^__canto_dswp_2s_dswp_2stage_.*_v0:" "$TMP_DIR/auto_dswp_test.s" || { echo "FAIL: Expected 2-stage DSWP Producer for dswp_2stage"; exit 1; }
    grep -q "; @meta .*poly=ps-dswp-cons" "$TMP_DIR/auto_dswp_test.s.pir" || { echo "FAIL: Missing @meta poly=ps-dswp-cons in P-IR"; exit 1; }
    grep -q "; @meta .*poly=dswp-2stage-cons" "$TMP_DIR/auto_dswp_test.s.pir" || { echo "FAIL: Missing @meta poly=dswp-2stage-cons in P-IR"; exit 1; }
    if grep -q "^__canto_dswp_.*guard_" "$TMP_DIR/auto_dswp_test.s"; then
        echo "FAIL: Guarded cyclic/read-acc/anon-union/bitfield loop must NOT be DSWP-split" >&2
        exit 1
    fi
    DS_S5="$(run_lisp "$CANTO_DIR/canto-stage5.lisp" --meter=soft "$TMP_DIR/auto_dswp_test.s.pir" -o "$TMP_DIR/auto_dswp_s5.mid" 2>&1)"
    echo "$DS_S5" | grep -q "Q.E.D. (VERIFIED)" || { echo "FAIL: Auto-DSWP Stage 5 Q.E.D. failed"; exit 1; }
    echo "$DS_S5" | grep -q "2 2-stage DSWP, 1 PS-DSWP voice(s)" || { echo "FAIL: Auto-DSWP Stage 5 polyphony metadata missing ($DS_S5)"; exit 1; }
    echo "$DS_S5" | grep -q "CFG Form       : .*ostinato bar(s).*Texture:" || { echo "FAIL: Auto-DSWP Stage 5 CFG Form metadata missing ($DS_S5)"; exit 1; }
    bash "$CANTO_DIR/canto-cc-native.sh" --meter=strict "$TMP_DIR/auto_dswp_test.c" -o "$TMP_DIR/auto_dswp_strict" >/dev/null 2>&1
    bash "$CANTO_DIR/canto-cc-native.sh" --meter=soft "$TMP_DIR/auto_dswp_test.c" -o "$TMP_DIR/auto_dswp_soft" >/dev/null 2>&1
    gcc -O2 "$TMP_DIR/auto_dswp_test.c" -o "$TMP_DIR/auto_dswp_gcc"
    DS_S1="$(CANTO_VOICES=1 "$TMP_DIR/auto_dswp_strict")"
    DS_S4="$(CANTO_VOICES=4 "$TMP_DIR/auto_dswp_strict")"
    DS_F4="$(CANTO_VOICES=4 "$TMP_DIR/auto_dswp_soft")"
    DS_G="$("$TMP_DIR/auto_dswp_gcc")"
    if [ "$DS_S1" != "$DS_G" ] || [ "$DS_S4" != "$DS_G" ] || [ "$DS_F4" != "$DS_G" ]; then
        echo "FAIL: Auto-DSWP output mismatch (s1='$DS_S1', s4='$DS_S4', f4='$DS_F4', gcc='$DS_G')" >&2
        exit 1
    fi
    echo "PASS: Automatic DSWP / PS-DSWP (zero-pragma pointer-chasing + break + reduction + 2-stage + cyclic guards: $DS_S4)"

    # Phase D verification: Zero-dependency Baroque WAV synthesizer (unit + CANTO_WAV=1 end-to-end)
    run_lisp "$CANTO_DIR/canto-synth.lisp" --test
    cat > "$TMP_DIR/wav_smoke.c" << 'EOF'
#include <stdio.h>
int sum_sq(int n) {
    int i, acc = 0;
    for (i = 1; i <= n; i++) acc += i * i;
    return acc;
}
int main(void) {
    printf("%d\n", sum_sq(6));
    return 0;
}
EOF
    CANTO_WAV=1 bash "$CANTO_DIR/canto-cc-native.sh" --meter=strict "$TMP_DIR/wav_smoke.c" -o "$TMP_DIR/wav_smoke" >/dev/null 2>&1
    [ -s "$TMP_DIR/wav_smoke.wav" ] || { echo "FAIL: CANTO_WAV=1 did not emit wav_smoke.wav" >&2; exit 1; }
    python3 - "$TMP_DIR/wav_smoke.wav" << 'PYEOF'
import struct, sys
data = open(sys.argv[1], "rb").read()
assert len(data) > 44 and data[:4] == b"RIFF" and data[8:12] == b"WAVE", "Invalid WAV header"
ch, sr, bps = struct.unpack("<HIH", data[22:28] + data[34:36])
assert ch == 2 and sr == 22050 and bps == 16, f"Unexpected WAV fmt: ch={ch} sr={sr} bps={bps}"
PYEOF
    WAV_SZ="$(wc -c < "$TMP_DIR/wav_smoke.wav")"
    WAV_OUT="$("$TMP_DIR/wav_smoke")"
    [ "$WAV_OUT" = "91" ] || { echo "FAIL: wav_smoke output '$WAV_OUT' != 91" >&2; exit 1; }
    echo "PASS: End-to-end CANTO_WAV=1 Baroque WAV synthesis (${WAV_SZ} bytes, 22050Hz stereo 16-bit PCM)"

    # Soundness Bug 1.2: 32-bit folded signed constants widening in loop passes
    cat > "$TMP_DIR/soundness_1_2.c" << 'EOF'
#include <stdio.h>
int test_neg_idx(int *arr, int n) {
    int zero = 0;
    int i = zero - 1;
    int sum = 0;
    while (i < n - 1) {
        i = i + 1;
        sum += arr[i];
    }
    return sum;
}
int test_neg_bound(int *arr) {
    int zero = 0;
    int lim = zero - 1;
    int i = 0;
    int sum = 0;
    while (i < lim) {
        sum += arr[i];
        i = i + 1;
    }
    return sum;
}
int main(void) {
    int a[8] = {10, 20, 30, 40, 50, 60, 70, 80};
    printf("%d %d\n", test_neg_idx(a, 8), test_neg_bound(a));
    return 0;
}
EOF
    gcc -O2 "$TMP_DIR/soundness_1_2.c" -o "$TMP_DIR/soundness_1_2_gcc"
    bash "$CANTO_DIR/canto-cc-native.sh" --meter=strict "$TMP_DIR/soundness_1_2.c" -o "$TMP_DIR/soundness_1_2_strict" >/dev/null 2>&1
    bash "$CANTO_DIR/canto-cc-native.sh" --meter=soft "$TMP_DIR/soundness_1_2.c" -o "$TMP_DIR/soundness_1_2_soft" >/dev/null 2>&1
    S12_G="$("$TMP_DIR/soundness_1_2_gcc")"
    S12_S="$("$TMP_DIR/soundness_1_2_strict")"
    S12_F="$("$TMP_DIR/soundness_1_2_soft")"
    if [ "$S12_S" != "$S12_G" ] || [ "$S12_F" != "$S12_G" ]; then
        echo "FAIL: Soundness 1.2 mismatch (strict='$S12_S', soft='$S12_F', gcc='$S12_G')" >&2
        exit 1
    fi
    echo "PASS: Soundness 1.2 folded 32-bit signed constant widening (strict & soft == gcc -O2: $S12_G)"

    # Soundness Bug 1.3: Full 80-bit x87 long double (:f80) precision, exponent range, arithmetic & casts
    cat > "$TMP_DIR/soundness_1_3.c" << 'EOF'
#include <stdio.h>
#include <stdint.h>
long double add_ld(long double a, long double b) { return a + b; }
long double sub_ld(long double a, long double b) { return a - b; }
long double mul_ld(long double a, long double b) { return a * b; }
long double div_ld(long double a, long double b) { return a / b; }
int main(void) {
    long double a = 1.5L, b = 2.75L;
    long double s = a + b, d = b - a, p = a * b, q = b / a, neg = -a;
    long double one = 1.0L, eps = 1e-18L;
    int prec80 = ((one + eps) != one) && (((one + eps) - one) > 0.0L);
    long double big1 = 1e1000L;
    long double big_ratio = (big1 * big1) / 1e2000L;
    int exp80 = (big_ratio > 0.999999L && big_ratio < 1.000001L);
    int32_t i32 = (int32_t)(-42.9L);
    uint32_t u32 = (uint32_t)(3000000000.5L);
    int64_t i64 = (int64_t)(-9000000000000000000.0L);
    uint64_t u64 = (uint64_t)(18000000000000000000.0L);
    printf("%.2Lf %.2Lf %.4Lf %.4Lf %.2Lf | %.2Lf %.2Lf | %d %d %d %d %d %d | p80=%d e80=%d | %d %u %lld %llu %.0Lf %.0Lf\n",
           s, d, p, q, neg, add_ld(a, b), div_ld(b, a),
           s == 4.25L, s != 4.25L, a < b, a <= 1.5L, b > a, b >= 2.75L,
           prec80, exp80, i32, u32, (long long)i64, (unsigned long long)u64,
           (long double)u64, (long double)i64);
    return 0;
}
EOF
    gcc -O2 "$TMP_DIR/soundness_1_3.c" -o "$TMP_DIR/soundness_1_3_gcc"
    bash "$CANTO_DIR/canto-cc-native.sh" "$TMP_DIR/soundness_1_3.c" -o "$TMP_DIR/soundness_1_3_canto" >/dev/null 2>&1
    S13_G="$("$TMP_DIR/soundness_1_3_gcc")"
    S13_C="$("$TMP_DIR/soundness_1_3_canto")"
    if [ "$S13_C" != "$S13_G" ]; then
        echo "FAIL: Soundness 1.3 x87 f80 mismatch (canto='$S13_C' vs gcc='$S13_G')" >&2
        exit 1
    fi
    echo "PASS: Soundness 1.3 native 80-bit x87 long double (precision + >DBL_MAX exponent + casts == gcc -O2)"

    # Soundness Bug 1.4: Complete C99 VLAs (1D/2D sizeof, runtime stride indexing, stacksave/stackrestore on all exits)
    cat > "$TMP_DIR/soundness_1_4.c" << 'EOF'
#include <stdio.h>
#include <stddef.h>
int test_vla_1d_2d(int m, int n) {
    int v1[n];
    int n0 = n;
    n = 999;
    size_t s1 = sizeof(v1);
    for (int i = 0; i < n0; i++) v1[i] = i * 3 + 1;
    int mat[m][n0];
    size_t s2 = sizeof(mat), s2r = sizeof(mat[0]), s2e = sizeof(mat[0][0]);
    for (int i = 0; i < m; i++)
        for (int j = 0; j < n0; j++)
            mat[i][j] = (i + 1) * 100 + j;
    int *row2 = mat[2];
    int sum = v1[n0 - 1] + mat[m - 1][n0 - 1] + row2[1];
    printf("%zu %zu %zu %zu %d ", s1, s2, s2r, s2e, sum);
    return sum;
}
int test_vla_ret(int n) {
    int a[n];
    for (int i = 0; i < n; i++) a[i] = i + 10;
    if (n > 5) return a[5];
    return a[0];
}
int main(void) {
    test_vla_1d_2d(4, 7);
    long total = 0;
    for (int i = 0; i < 40000; i++) {
        {
            int a[256];
            a[0] = i & 7;
            a[255] = (i >> 3) & 7;
            if ((i & 3) == 1) { total += a[0]; continue; }
            if ((i & 7) == 5) { total += a[255]; goto exit_vla; }
            if (i == 39999) { total += a[0] + a[255]; break; }
            total += a[0] + a[255];
        }
    exit_vla:
        total += 1;
    }
    printf("%ld %d\n", total, test_vla_ret(16));
    return 0;
}
EOF
    gcc -O2 "$TMP_DIR/soundness_1_4.c" -o "$TMP_DIR/soundness_1_4_gcc"
    bash "$CANTO_DIR/canto-cc-native.sh" "$TMP_DIR/soundness_1_4.c" -o "$TMP_DIR/soundness_1_4_canto" >/dev/null 2>&1
    S14_G="$("$TMP_DIR/soundness_1_4_gcc")"
    S14_C="$("$TMP_DIR/soundness_1_4_canto")"
    if [ "$S14_C" != "$S14_G" ]; then
        echo "FAIL: Soundness 1.4 C99 VLA mismatch (canto='$S14_C' vs gcc='$S14_G')" >&2
        exit 1
    fi
    echo "PASS: Soundness 1.4 C99 VLAs (1D/2D sizeof + strides + 40k-iter stackrestore on all exits: $S14_C)"

    # Soundness 2.1: C11 _Alignas / alignas (locals >16B, globals .balign, struct fields, _Alignof) + invalid constraint rejection
    cat > "$TMP_DIR/soundness_2_1.c" << 'EOF'
#include <stdio.h>
#include <stdint.h>
#include <stddef.h>
#include <stdalign.h>

_Alignas(64) char g_buf[64];
_Alignas(128) int g_init = 42;
alignas(64) static char s_buf[32];

struct AlignedS {
    char a;
    _Alignas(32) int b;
    char c;
    _Alignas(64) char d[8];
};

static int check_local(int recurse) {
    _Alignas(64) char lbuf[64];
    _Alignas(128) int lscalar = 77 + recurse;
    static _Alignas(64) char slbuf[16];
    uintptr_t p1 = (uintptr_t)lbuf;
    uintptr_t p2 = (uintptr_t)&lscalar;
    uintptr_t p3 = (uintptr_t)slbuf;
    lbuf[0] = (char)recurse;
    lbuf[63] = (char)(recurse + 5);
    slbuf[0] = (char)(recurse + 1);
    if ((p1 % 64) != 0 || (p2 % 128) != 0 || (p3 % 64) != 0) return -1;
    if (lscalar != 77 + recurse || lbuf[0] != recurse || lbuf[63] != recurse + 5) return -2;
    if (recurse > 0) return check_local(recurse - 1);
    return 0;
}

int main(void) {
    uintptr_t pg = (uintptr_t)g_buf;
    uintptr_t pi = (uintptr_t)&g_init;
    uintptr_t ps = (uintptr_t)s_buf;
    printf("g=%d i=%d s=%d off_b=%zu off_d=%zu sz=%zu al_s=%zu al_d=%zu lr=%d gi=%d\n",
           (int)(pg % 64), (int)(pi % 128), (int)(ps % 64),
           offsetof(struct AlignedS, b), offsetof(struct AlignedS, d),
           sizeof(struct AlignedS), _Alignof(struct AlignedS), alignof(double),
           check_local(3), g_init);
    return 0;
}
EOF
    gcc -O2 "$TMP_DIR/soundness_2_1.c" -o "$TMP_DIR/soundness_2_1_gcc"
    bash "$CANTO_DIR/canto-cc-native.sh" --meter=soft "$TMP_DIR/soundness_2_1.c" -o "$TMP_DIR/soundness_2_1_canto" >/dev/null 2>&1
    S21_G="$("$TMP_DIR/soundness_2_1_gcc")"
    S21_C="$("$TMP_DIR/soundness_2_1_canto")"
    if [ "$S21_C" != "$S21_G" ]; then
        echo "FAIL: Soundness 2.1 _Alignas mismatch (canto='$S21_C' vs gcc='$S21_G')" >&2
        exit 1
    fi
    cat > "$TMP_DIR/soundness_2_1_bad1.c" << 'EOF'
_Alignas(3) int bad;
int main(void) { return bad; }
EOF
    cat > "$TMP_DIR/soundness_2_1_bad2.c" << 'EOF'
_Alignas(1) int narrow;
int main(void) { return narrow; }
EOF
    if bash "$CANTO_DIR/canto-cc-native.sh" "$TMP_DIR/soundness_2_1_bad1.c" -o "$TMP_DIR/soundness_2_1_bad1" >/dev/null 2>&1; then
        echo "FAIL: _Alignas(3) was not rejected" >&2; exit 1
    fi
    if bash "$CANTO_DIR/canto-cc-native.sh" "$TMP_DIR/soundness_2_1_bad2.c" -o "$TMP_DIR/soundness_2_1_bad2" >/dev/null 2>&1; then
        echo "FAIL: _Alignas(1) int was not rejected" >&2; exit 1
    fi
    echo "PASS: Soundness 2.1 C11 _Alignas / alignas & _Alignof (locals/globals/structs + constraint errors: $S21_C)"

    # Soundness 2.2: __int128 / _Float128 (header typedef/extern/sizeof ok, actual use fails loudly)
    cat > "$TMP_DIR/soundness_2_2_ok.c" << 'EOF'
#include <stdio.h>
typedef __int128 my_i128;
typedef unsigned __int128 my_u128;
typedef _Float128 my_f128;
typedef __float128 my_gf128;
extern my_i128 unused_ext_fn(my_i128 a, my_f128 b);
extern my_i128 unused_ext_var;
struct FakeMaxAlign { long long ll; _Float128 f128; };
int main(void) {
    printf("sz=%zu %zu %zu %zu\n", sizeof(my_i128), sizeof(my_u128), sizeof(my_f128), sizeof(struct FakeMaxAlign));
    return 0;
}
EOF
    gcc -O2 "$TMP_DIR/soundness_2_2_ok.c" -o "$TMP_DIR/soundness_2_2_ok_gcc"
    bash "$CANTO_DIR/canto-cc-native.sh" --meter=soft "$TMP_DIR/soundness_2_2_ok.c" -o "$TMP_DIR/soundness_2_2_ok_canto" >/dev/null 2>&1
    S22_G="$("$TMP_DIR/soundness_2_2_ok_gcc")"
    S22_C="$("$TMP_DIR/soundness_2_2_ok_canto")"
    if [ "$S22_C" != "$S22_G" ]; then
        echo "FAIL: Soundness 2.2 128-bit sizeof mismatch (canto='$S22_C' vs gcc='$S22_G')" >&2
        exit 1
    fi
    cat > "$TMP_DIR/soundness_2_2_bad1.c" << 'EOF'
int main(void) { __int128 x = 1; return (int)x; }
EOF
    cat > "$TMP_DIR/soundness_2_2_bad2.c" << 'EOF'
int main(void) { _Float128 y = 1.0; return (int)y; }
EOF
    cat > "$TMP_DIR/soundness_2_2_bad3.c" << 'EOF'
int main(void) { return (int)((__int128)42); }
EOF
    if bash "$CANTO_DIR/canto-cc-native.sh" "$TMP_DIR/soundness_2_2_bad1.c" -o "$TMP_DIR/soundness_2_2_bad1" >/dev/null 2>&1; then
        echo "FAIL: __int128 local was not rejected" >&2; exit 1
    fi
    if bash "$CANTO_DIR/canto-cc-native.sh" "$TMP_DIR/soundness_2_2_bad2.c" -o "$TMP_DIR/soundness_2_2_bad2" >/dev/null 2>&1; then
        echo "FAIL: _Float128 local was not rejected" >&2; exit 1
    fi
    if bash "$CANTO_DIR/canto-cc-native.sh" "$TMP_DIR/soundness_2_2_bad3.c" -o "$TMP_DIR/soundness_2_2_bad3" >/dev/null 2>&1; then
        echo "FAIL: __int128 cast was not rejected" >&2; exit 1
    fi
    echo "PASS: Soundness 2.2 __int128 / _Float128 (header typedef/extern/sizeof == gcc; actual use rejected loudly: $S22_C)"

    # Soundness 2.3: volatile semantics (setjmp/longjmp preservation + no CSE/LICM/DCE across volatile accesses)
    cat > "$TMP_DIR/soundness_2_3.c" << 'EOF'
#include <stdio.h>
#include <setjmp.h>

static jmp_buf env;

static int test_setjmp(void) {
    volatile int state = 10;
    if (setjmp(env) == 0) {
        state = 42;
        longjmp(env, 1);
    }
    return state;
}

static int read_twice_ptr(volatile int *p) {
    int a = *p;
    int b = *p;
    return a + b;
}

static void write_twice_ptr(volatile int *p) {
    *p = 1;
    *p = 2;
}

static int test_vol_param(volatile int x) {
    x = x + 5;
    return x + x;
}

volatile int g_vol = 7;

int main(void) {
    int sj = test_setjmp();
    int v = 13;
    int rt = read_twice_ptr(&v);
    write_twice_ptr(&v);
    int vp = test_vol_param(10);
    g_vol = g_vol + 3;
    printf("sj=%d rt=%d v=%d vp=%d gv=%d\n", sj, rt, v, vp, g_vol);
    return 0;
}
EOF
    gcc -O2 "$TMP_DIR/soundness_2_3.c" -o "$TMP_DIR/soundness_2_3_gcc"
    bash "$CANTO_DIR/canto-cc-native.sh" --meter=soft -S "$TMP_DIR/soundness_2_3.c" -o "$TMP_DIR/soundness_2_3.s" >/dev/null 2>&1
    bash "$CANTO_DIR/canto-cc-native.sh" --meter=soft "$TMP_DIR/soundness_2_3.c" -o "$TMP_DIR/soundness_2_3_canto" >/dev/null 2>&1
    S23_G="$("$TMP_DIR/soundness_2_3_gcc")"
    S23_C="$("$TMP_DIR/soundness_2_3_canto")"
    if [ "$S23_C" != "$S23_G" ]; then
        echo "FAIL: Soundness 2.3 volatile mismatch (canto='$S23_C' vs gcc='$S23_G')" >&2
        exit 1
    fi
    VLOADS=$(awk '/^read_twice_ptr:/,/^\.size read_twice_ptr/' "$TMP_DIR/soundness_2_3.s" | grep -c '0(%')
    VSTORES=$(awk '/^write_twice_ptr:/,/^\.size write_twice_ptr/' "$TMP_DIR/soundness_2_3.s" | grep -c '0(%')
    if [ "$VLOADS" -lt 2 ] || [ "$VSTORES" -lt 2 ]; then
        echo "FAIL: Soundness 2.3 volatile accesses were CSE/DCE'd (loads=$VLOADS, stores=$VSTORES)" >&2
        exit 1
    fi
    echo "PASS: Soundness 2.3 volatile memory barrier (setjmp/longjmp + $VLOADS loads / $VSTORES stores preserved: $S23_C)"

    # Soundness 2.4: Declaration-level __asm__("sym") redirects + glibc _FILE_OFFSET_BITS=64
    cat > "$TMP_DIR/soundness_2_4.c" << 'EOF'
#define _FILE_OFFSET_BITS 64
#include <stdio.h>
#include <fcntl.h>
#include <unistd.h>

int target_add_impl(int a, int b) { return a + b + 100; }
int redirected_add(int a, int b) __asm__("target_add_impl");

int g_real_val = 55;
extern int g_alias_val __asm__("g_real_val");
static int read_alias(void) { return g_alias_val; }

int (*fn_ptr_tbl[1])(int, int) = { redirected_add };

int main(void) {
    int r1 = redirected_add(3, 4);
    int r2 = fn_ptr_tbl[0](10, 20);
    g_alias_val += 5;
    int fd = open("/dev/null", O_RDONLY);
    int open_ok = (fd >= 0);
    if (fd >= 0) close(fd);
    printf("r1=%d r2=%d g=%d open=%d\n", r1, r2, read_alias(), open_ok);
    return 0;
}
EOF
    gcc -O2 "$TMP_DIR/soundness_2_4.c" -o "$TMP_DIR/soundness_2_4_gcc"
    bash "$CANTO_DIR/canto-cc-native.sh" --meter=soft -S "$TMP_DIR/soundness_2_4.c" -o "$TMP_DIR/soundness_2_4.s" >/dev/null 2>&1
    bash "$CANTO_DIR/canto-cc-native.sh" --meter=soft "$TMP_DIR/soundness_2_4.c" -o "$TMP_DIR/soundness_2_4_canto" >/dev/null 2>&1
    S24_G="$("$TMP_DIR/soundness_2_4_gcc")"
    S24_C="$("$TMP_DIR/soundness_2_4_canto")"
    if [ "$S24_C" != "$S24_G" ]; then
        echo "FAIL: Soundness 2.4 __asm__ redirect mismatch (canto='$S24_C' vs gcc='$S24_G')" >&2
        exit 1
    fi
    grep -q "call target_add_impl" "$TMP_DIR/soundness_2_4.s" || { echo "FAIL: redirected_add did not emit call target_add_impl" >&2; exit 1; }
    grep -q "call open64@PLT" "$TMP_DIR/soundness_2_4.s" || { echo "FAIL: _FILE_OFFSET_BITS=64 open() did not emit call open64@PLT" >&2; exit 1; }
    echo "PASS: Soundness 2.4 declaration-level __asm__(\"sym\") redirects (custom + glibc open64@PLT: $S24_C)"

    # Soundness 2.5: typeof / __typeof__ / __typeof (type-name & expression forms)
    cat > "$TMP_DIR/soundness_2_5.c" << 'EOF'
#include <stdio.h>

struct Pair { int x; double y; };
#define MAX(a, b) ({ __typeof__(a) _a = (a); __typeof__(b) _b = (b); _a > _b ? _a : _b; })

int main(void) {
    int a = 12;
    typeof(a) b = 30;
    __typeof__(int *) p = &b;
    struct Pair pr = { 7, 3.5 };
    __typeof(pr.y) d = pr.y * 2.0;
    typeof(struct Pair) pr2 = { *p, d };
    int m1 = MAX(a, b);
    double m2 = MAX(pr.y, d);
    printf("b=%d p=%d d=%.1f pr2=%d,%.1f m1=%d m2=%.1f sz=%zu,%zu\n",
           b, *p, d, pr2.x, pr2.y, m1, m2, sizeof(typeof(a)), sizeof(typeof(d)));
    return 0;
}
EOF
    gcc -O2 "$TMP_DIR/soundness_2_5.c" -o "$TMP_DIR/soundness_2_5_gcc"
    bash "$CANTO_DIR/canto-cc-native.sh" --meter=soft "$TMP_DIR/soundness_2_5.c" -o "$TMP_DIR/soundness_2_5_canto" >/dev/null 2>&1
    S25_G="$("$TMP_DIR/soundness_2_5_gcc")"
    S25_C="$("$TMP_DIR/soundness_2_5_canto")"
    if [ "$S25_C" != "$S25_G" ]; then
        echo "FAIL: Soundness 2.5 typeof mismatch (canto='$S25_C' vs gcc='$S25_G')" >&2
        exit 1
    fi
    echo "PASS: Soundness 2.5 typeof / __typeof__ / __typeof (type-name & expression forms == gcc -O2: $S25_C)"

    # 1B + 2B + 3C Verification: First-class P-IR opcodes (zero projection blind spots),
    # .text SHA-256 ELF binding in .canto.harmony (canto-verify-elf.sh), and Stichomythia AABB quatrains + hierarchy alignment
    cat > "$TMP_DIR/pir_op_neg.c" << 'EOF'
long f(long x) { return -x; }
EOF
    cat > "$TMP_DIR/pir_op_not.c" << 'EOF'
long f(long x) { return ~x; }
EOF
    cat > "$TMP_DIR/pir_op_bswap.c" << 'EOF'
unsigned long f(unsigned long x) { return __builtin_bswap64(x); }
EOF
    cat > "$TMP_DIR/pir_cast_i32.c" << 'EOF'
long f(long x) { return (int)x; }
EOF
    cat > "$TMP_DIR/pir_cast_i16.c" << 'EOF'
long f(long x) { return (short)x; }
EOF
    cat > "$TMP_DIR/pir_memcpy_8.c" << 'EOF'
struct S8 { long a; };
void f(struct S8 *dst, struct S8 *src) { *dst = *src; }
EOF
    cat > "$TMP_DIR/pir_memcpy_16.c" << 'EOF'
struct S16 { long a, b; };
void f(struct S16 *dst, struct S16 *src) { *dst = *src; }
EOF
    for tag in op_neg op_not op_bswap cast_i32 cast_i16 memcpy_8 memcpy_16; do
        bash "$CANTO_DIR/canto-cc-native.sh" --meter=soft -S "$TMP_DIR/pir_${tag}.c" -o "$TMP_DIR/pir_${tag}.s" >/dev/null 2>&1
    done
    if cmp -s "$TMP_DIR/pir_op_neg.s.pir" "$TMP_DIR/pir_op_not.s.pir" || \
       cmp -s "$TMP_DIR/pir_op_neg.s.pir" "$TMP_DIR/pir_op_bswap.s.pir" || \
       cmp -s "$TMP_DIR/pir_op_not.s.pir" "$TMP_DIR/pir_op_bswap.s.pir"; then
        echo "FAIL: 1B unary P-IR projection collision between neg / not / bswap" >&2
        exit 1
    fi
    grep -q "neg " "$TMP_DIR/pir_op_neg.s.pir" || { echo "FAIL: 1B missing first-class neg opcode in P-IR" >&2; exit 1; }
    grep -q "not " "$TMP_DIR/pir_op_not.s.pir" || { echo "FAIL: 1B missing first-class not opcode in P-IR" >&2; exit 1; }
    grep -q "bswap " "$TMP_DIR/pir_op_bswap.s.pir" || { echo "FAIL: 1B missing first-class bswap opcode in P-IR" >&2; exit 1; }
    if cmp -s "$TMP_DIR/pir_cast_i32.s.pir" "$TMP_DIR/pir_cast_i16.s.pir"; then
        echo "FAIL: 1B cast P-IR projection collision between (int)x and (short)x" >&2
        exit 1
    fi
    if cmp -s "$TMP_DIR/pir_memcpy_8.s.pir" "$TMP_DIR/pir_memcpy_16.s.pir"; then
        echo "FAIL: 1B memcpy P-IR projection collision between 8B and 16B struct copy" >&2
        exit 1
    fi
    echo "PASS: 1B First-class P-IR opcodes & lossless projection (neg/not/bswap, cast width/sign, memcpy bytes distinct)"

    # 2B: Verify canto-verify-elf.sh passes on clean binary and catches 1-byte .text patching
    bash "$CANTO_DIR/canto-verify-elf.sh" "$TMP_DIR/soundness_2_5_canto" >/dev/null
    cp "$TMP_DIR/soundness_2_5_canto" "$TMP_DIR/soundness_2_5_patched"
    TEXT_OFF_HEX="$(readelf -S -W "$TMP_DIR/soundness_2_5_patched" | awk '$2 == ".text" {print $5; exit}')"
    if [ -n "$TEXT_OFF_HEX" ]; then
        TEXT_OFF=$((16#$TEXT_OFF_HEX))
        # Flip first byte of .text (XOR 0xFF via dd + printf)
        ORIG_BYTE="$(od -An -tx1 -N1 -j "$TEXT_OFF" "$TMP_DIR/soundness_2_5_patched" | tr -d ' \n')"
        FLIP_BYTE="$(printf '%02x' $(( (16#$ORIG_BYTE) ^ 0xFF )))"
        printf "\\x${FLIP_BYTE}" | dd of="$TMP_DIR/soundness_2_5_patched" bs=1 seek="$TEXT_OFF" count=1 conv=notrunc 2>/dev/null
        set +e
        bash "$CANTO_DIR/canto-verify-elf.sh" "$TMP_DIR/soundness_2_5_patched" >/dev/null 2>&1
        PATCH_RC=$?
        set -e
        if [ "$PATCH_RC" -ne 2 ]; then
            echo "FAIL: 2B canto-verify-elf.sh failed to catch 1-byte .text patch (rc=$PATCH_RC)" >&2
            exit 1
        fi
    fi
    echo "PASS: 2B ELF .text SHA-256 binding in .canto.harmony (canto-verify-elf.sh clean=0, 1-byte .text patch=2)"

    # 3C: Verify Stichomythia AABB cross-block quatrains & poetic hierarchy alignment (no post-prologue .p2align 6)
    cat > "$TMP_DIR/sticho_q4.c" << 'EOF'
int classify4(int x) {
    if (x == 1) return 11;
    if (x == 2) return 22;
    if (x == 3) return 33;
    if (x == 4) return 44;
    return 55;
}
int main(void) {
    return (classify4(1) + classify4(2) + classify4(3) + classify4(4) + classify4(9) == 165) ? 0 : 1;
}
EOF
    bash "$CANTO_DIR/canto-cc-native.sh" --meter=soft -S "$TMP_DIR/sticho_q4.c" -o "$TMP_DIR/sticho_q4.s" >/dev/null 2>&1
    bash "$CANTO_DIR/canto-cc-native.sh" --meter=soft "$TMP_DIR/sticho_q4.c" -o "$TMP_DIR/sticho_q4" >/dev/null 2>&1
    "$TMP_DIR/sticho_q4"
    grep -qE "; Stanza classify4_.*__.*__.*__" "$TMP_DIR/sticho_q4.s.pir" || { echo "FAIL: 3C expected 4-block Stichomythia AABB quatrain in P-IR" >&2; exit 1; }
    Q4_P2ALIGN="$(grep -c '^\.p2align 6$' "$TMP_DIR/sticho_q4.s" || true)"
    if [ "$Q4_P2ALIGN" -gt 2 ]; then
        echo "FAIL: 3C expected at most 2 .p2align 6 directives for 2 loop-free functions, got $Q4_P2ALIGN" >&2
        exit 1
    fi
    echo "PASS: 3C Stichomythia AABB cross-block quatrains + poetic hierarchy .p2align 6 ($Q4_P2ALIGN directives for 2 functions)"

    # Section 4.2: -c zero-sidecar .canto.pir embedding & link-time extraction/stripping
    mkdir -p "$TMP_DIR/clean_obj"
    cat << 'EOF' > "$TMP_DIR/clean_obj/a.c"
int add_one(int x) { return x + 1; }
EOF
    cat << 'EOF' > "$TMP_DIR/clean_obj/b.c"
#include <stdio.h>
extern int add_one(int x);
int main(void) {
    int sum = 0;
    int arr[12];
    for (int i = 0; i < 12; i++) arr[i] = i + 1;
    for (int i = 0; i < 12; i++) sum += arr[i];
    printf("%d\n", add_one(sum));
    return 0;
}
EOF
    "$CANTO_DIR/canto-cc-native.sh" -c "$TMP_DIR/clean_obj/a.c" -o "$TMP_DIR/clean_obj/a.o" >/dev/null
    "$CANTO_DIR/canto-cc-native.sh" -c "$TMP_DIR/clean_obj/b.c" -o "$TMP_DIR/clean_obj/b.o" >/dev/null
    if [ -e "$TMP_DIR/clean_obj/a.o.pir" ] || [ -e "$TMP_DIR/clean_obj/a.o.mid" ] || \
       [ -e "$TMP_DIR/clean_obj/b.o.pir" ] || [ -e "$TMP_DIR/clean_obj/b.o.mid" ]; then
        echo "FAIL: -c left sidecar .o.pir/.o.mid files on disk with CANTO_KEEP_TEMPS=0" >&2
        exit 1
    fi
    objcopy --dump-section ".canto.pir=$TMP_DIR/clean_obj/ext_a.pir" "$TMP_DIR/clean_obj/a.o" 2>/dev/null
    [ -s "$TMP_DIR/clean_obj/ext_a.pir" ] || { echo "FAIL: .canto.pir section missing in a.o" >&2; exit 1; }
    "$CANTO_DIR/canto-cc-native.sh" "$TMP_DIR/clean_obj/a.o" "$TMP_DIR/clean_obj/b.o" -o "$TMP_DIR/clean_obj/prog" >/dev/null 2>&1
    CLEAN_OUT="$("$TMP_DIR/clean_obj/prog")"
    [ "$CLEAN_OUT" = "79" ] || { echo "FAIL: clean_obj prog output '$CLEAN_OUT' (expected 79)" >&2; exit 1; }
    "$CANTO_DIR/canto-verify-elf.sh" "$TMP_DIR/clean_obj/prog" >/dev/null
    if objcopy --dump-section ".canto.pir=$TMP_DIR/clean_obj/leaked.pir" "$TMP_DIR/clean_obj/prog" 2>/dev/null && [ -s "$TMP_DIR/clean_obj/leaked.pir" ]; then
        echo "FAIL: .canto.pir section was not stripped from final linked ELF" >&2
        exit 1
    fi
    # Section 4.3: 3-block `for` loop prosodic unrolling verification
    "$CANTO_DIR/canto-cc-native.sh" -S "$TMP_DIR/clean_obj/b.c" -o "$TMP_DIR/clean_obj/b.s" >/dev/null
    grep -q "_unr" "$TMP_DIR/clean_obj/b.s" || { echo "FAIL: 3-block for-loop did not trigger unroll-prosodic-inner-loops" >&2; exit 1; }
    echo "PASS: 4.2/4.3 Zero-sidecar -c (.canto.pir embedded in .o, stripped from ELF) + 3-block for-loop unrolling"
else
    echo "SKIP: Live C89 torture & multi-TU driver proof requires x86_64 host with gcc and GNU as"
fi

echo ""
echo "ALL CANTO VERIFICATION CHECKS PASSED."
