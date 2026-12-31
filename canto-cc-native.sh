#!/usr/bin/env bash
# canto-cc-native.sh — Drop-in C89/C99 CC wrapper for CANTO's pure Common Lisp frontend
# Pipeline (-c or direct compile+link): gcc -E -> Lisp canto-c-frontend.lisp -> GNU as -> .o [-> gcc link]
# Link invocations (*.o -lX11 -lm -o bin) link via gcc (and merge .canto.harmony if CANTO_EMBED_MIDI=1).
#
# Environment toggles:
#   CANTO_LISP            (override Lisp runner: sbcl | ecl | clisp)
#   CANTO_ALLOW_C_GOTO=1  (default: 1 for legacy C89 TUs like Doom; set 0 for strict E0501)
#   CANTO_KEEP_TEMPS=1    (preserve .i, .s, .pir alongside .o)
#   CANTO_EMBED_MIDI=1    (embed readonly/noload .canto.harmony SMF section, merged on link)

set -euo pipefail

CANTO_DIR="$(cd "$(dirname "${BASH_SOURCE[0]}")" && pwd)"
FRONTEND="${CANTO_DIR}/canto-c-frontend.lisp"
STAGE5="${CANTO_DIR}/canto-stage5.lisp"
ALLOW_GOTO="${CANTO_ALLOW_C_GOTO:-1}"
KEEP_TEMPS="${CANTO_KEEP_TEMPS:-0}"
EMBED_MIDI="${CANTO_EMBED_MIDI:-0}"
METER_MODE="${CANTO_METER:-strict}"

IS_COMPILE=0
HAS_STD=0
OUT_FILE=""
C_FILES=()
OBJ_FILES=()
CPP_FLAGS=()
ALL_ARGS=("$@")

i=0
while [ $i -lt $# ]; do
    arg="${ALL_ARGS[$i]}"
    case "$arg" in
        -c)
            IS_COMPILE=1
            ;;
        -o)
            if [ $((i + 1)) -lt $# ]; then
                i=$((i + 1))
                OUT_FILE="${ALL_ARGS[$i]}"
            fi
            ;;
        -o?*)
            OUT_FILE="${arg#-o}"
            ;;
        -I|-D|-U|-isystem|-include)
            CPP_FLAGS+=("$arg")
            if [ $((i + 1)) -lt $# ]; then
                i=$((i + 1))
                CPP_FLAGS+=("${ALL_ARGS[$i]}")
            fi
            ;;
        -std=*)
            HAS_STD=1
            CPP_FLAGS+=("$arg")
            ;;
        -I*|-D*|-U*)
            CPP_FLAGS+=("$arg")
            ;;
        *.c)
            C_FILES+=("$arg")
            ;;
        *.o|*.a)
            OBJ_FILES+=("$arg")
            ;;
    esac
    i=$((i + 1))
done

run_lisp() {
    local script="$1"
    shift
    if [ -n "${CANTO_LISP:-}" ]; then
        case "$CANTO_LISP" in
            *sbcl*) "$CANTO_LISP" --script "$script" "$@" ;;
            *ecl*)  "$CANTO_LISP" --shell "$script" -- "$@" ;;
            *)      "$CANTO_LISP" "$script" "$@" ;;
        esac
    elif command -v sbcl >/dev/null 2>&1; then
        sbcl --script "$script" "$@"
    elif command -v ecl >/dev/null 2>&1; then
        ecl --shell "$script" -- "$@"
    elif command -v clisp >/dev/null 2>&1; then
        clisp "$script" "$@"
    else
        echo "canto-cc-native.sh: no supported Common Lisp implementation found (tried sbcl, ecl, clisp)" >&2
        exit 1
    fi
}

embed_harmony_section() {
    local elf_target="$1"
    local mid_file="$2"

    if [ -s "$mid_file" ] && command -v objcopy >/dev/null 2>&1; then
        objcopy --remove-section ".canto.harmony" "$elf_target" 2>/dev/null || true
        objcopy --add-section ".canto.harmony=$mid_file" \
                --set-section-flags ".canto.harmony=readonly,noload" \
                "$elf_target"
    fi
}

compile_c_to_obj() {
    local src="$1"
    local obj="$2"
    local idx="$3"
    local base
    base="$(basename "$src" .c)"
    local obj_dir
    obj_dir="$(dirname "$obj")"
    mkdir -p "$obj_dir"

    local tmp_i tmp_s tmp_pir tmp_mid
    if [ "$KEEP_TEMPS" = "1" ]; then
        tmp_i="${obj%.o}.i"
        tmp_s="${obj%.o}.s"
        tmp_pir="${obj}.pir"
        tmp_mid="${obj}.mid"
    else
        tmp_i="${TMP_DIR}/${idx}_${base}.i"
        tmp_s="${TMP_DIR}/${idx}_${base}.s"
        tmp_pir="${obj}.pir"
        tmp_mid="${TMP_DIR}/${idx}_${base}.mid"
    fi

    if [ "$HAS_STD" -eq 0 ]; then
        gcc -E -std=gnu11 "${CPP_FLAGS[@]}" "$src" -o "$tmp_i"
    else
        gcc -E "${CPP_FLAGS[@]}" "$src" -o "$tmp_i"
    fi

    local fe_args=("$tmp_i" "-o" "$tmp_s" "--meter=${METER_MODE}")
    if [ "$ALLOW_GOTO" = "1" ]; then
        fe_args+=("--allow-c-goto")
    fi
    if [ "$KEEP_TEMPS" = "1" ] || [ "$EMBED_MIDI" = "1" ]; then
        fe_args+=("--pir" "$tmp_pir")
    fi
    if [ "$EMBED_MIDI" = "1" ]; then
        fe_args+=("--midi" "$tmp_mid")
    fi

    run_lisp "$FRONTEND" "${fe_args[@]}"
    as "$tmp_s" -o "$obj"

    if [ "$EMBED_MIDI" = "1" ] && [ -f "$tmp_mid" ]; then
        embed_harmony_section "$obj" "$tmp_mid"
    fi
}

# Pure link or compiler-probe invocations (no .c sources)
if [ "${#C_FILES[@]}" -eq 0 ]; then
    if [ "$EMBED_MIDI" = "1" ] && [ "$IS_COMPILE" -eq 0 ] && [ "${#OBJ_FILES[@]}" -gt 0 ]; then
        gcc "$@"
        TARGET="${OUT_FILE:-a.out}"
        LINK_PIRS=()
        for obj in "${OBJ_FILES[@]}"; do
            if [ -s "${obj}.pir" ]; then
                LINK_PIRS+=("${obj}.pir")
            fi
        done
        if [ "${#LINK_PIRS[@]}" -gt 0 ] && [ -f "$TARGET" ]; then
            TMP_DIR="$(mktemp -d)"
            trap 'rm -rf "$TMP_DIR"' EXIT
            COMBINED_PIR="${TMP_DIR}/combined.pir"
            : > "$COMBINED_PIR"
            for p in "${LINK_PIRS[@]}"; do
                cat "$p" >> "$COMBINED_PIR"
                printf '\n' >> "$COMBINED_PIR"
            done
            run_lisp "$STAGE5" --pir "$COMBINED_PIR" -o "${TARGET}.mid" --bpm 112 >&2
            embed_harmony_section "$TARGET" "${TARGET}.mid"
        fi
        exit 0
    fi
    exec gcc "$@"
fi

# Single temp dir for the entire compile (or compile+link) invocation
TMP_DIR="$(mktemp -d)"
trap 'rm -rf "$TMP_DIR"' EXIT

# Single-step compile + link (e.g., canto-cc-native.sh foo.c -lm -o foo)
if [ "$IS_COMPILE" -eq 0 ]; then
    LINK_ARGS=()
    LINK_OBJS=("${OBJ_FILES[@]}")
    idx=0
    for arg in "${ALL_ARGS[@]}"; do
        case "$arg" in
            *.c)
                base="$(basename "$arg" .c)"
                tmp_obj="${TMP_DIR}/${idx}_${base}.o"
                compile_c_to_obj "$arg" "$tmp_obj" "$idx"
                LINK_ARGS+=("$tmp_obj")
                LINK_OBJS+=("$tmp_obj")
                idx=$((idx + 1))
                ;;
            *)
                LINK_ARGS+=("$arg")
                ;;
        esac
    done
    gcc "${LINK_ARGS[@]}"
    if [ "$EMBED_MIDI" = "1" ]; then
        TARGET="${OUT_FILE:-a.out}"
        LINK_PIRS=()
        for obj in "${LINK_OBJS[@]}"; do
            if [ -s "${obj}.pir" ]; then
                LINK_PIRS+=("${obj}.pir")
            fi
        done
        if [ "${#LINK_PIRS[@]}" -gt 0 ] && [ -f "$TARGET" ]; then
            COMBINED_PIR="${TMP_DIR}/combined.pir"
            : > "$COMBINED_PIR"
            for p in "${LINK_PIRS[@]}"; do
                cat "$p" >> "$COMBINED_PIR"
                printf '\n' >> "$COMBINED_PIR"
            done
            run_lisp "$STAGE5" --pir "$COMBINED_PIR" -o "${TARGET}.mid" --bpm 112 >&2
            embed_harmony_section "$TARGET" "${TARGET}.mid"
        fi
    fi
    exit 0
fi

# Compile-only (-c): compile each C source via gcc -E -> canto-c-frontend.lisp -> as
idx=0
for src in "${C_FILES[@]}"; do
    base="$(basename "$src" .c)"
    if [ "${#C_FILES[@]}" -eq 1 ] && [ -n "$OUT_FILE" ]; then
        obj="$OUT_FILE"
    else
        obj="${base}.o"
    fi
    compile_c_to_obj "$src" "$obj" "$idx"
    idx=$((idx + 1))
done
