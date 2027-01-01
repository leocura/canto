#!/usr/bin/env bash
# canto-cc-native.sh — Drop-in C89/C99 CC wrapper for CANTO's pure Common Lisp frontend
# Pipeline (-c or direct compile+link): gcc -E -> Lisp canto-c-frontend.lisp -> GNU as -> .o [-> gcc link]
# Link invocations (*.o -lX11 -lm -o bin) link via gcc (and merge .canto.harmony if CANTO_EMBED_MIDI=1).
#
# Environment toggles:
#   CANTO_LISP            (override Lisp runner: sbcl | ecl | clisp)
#   CANTO_METER           (meter mode: strict | soft; default: strict; also --meter=strict|soft)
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
IS_ASM_ONLY=0
IS_PREPROC_ONLY=0
PIC_MODE=0
HAS_STD=0
HAS_DEP=0
HAS_MF=0
HAS_MT=0
OUT_FILE=""
C_FILES=()
OBJ_FILES=()
CPP_FLAGS=()
DEP_FLAGS=()
ALL_ARGS=("$@")

i=0
while [ $i -lt $# ]; do
    arg="${ALL_ARGS[$i]}"
    case "$arg" in
        -E|-M|-MM)
            IS_PREPROC_ONLY=1
            ;;
        -S)
            IS_ASM_ONLY=1
            ;;
        -c)
            IS_COMPILE=1
            ;;
        --meter=strict|--meter=soft)
            METER_MODE="${arg#--meter=}"
            ;;
        --meter)
            if [ $((i + 1)) -lt $# ]; then
                i=$((i + 1))
                METER_MODE="${ALL_ARGS[$i]}"
            fi
            ;;
        -fPIC|-fpic|-fPIE|-fpie)
            PIC_MODE=1
            CPP_FLAGS+=("$arg")
            ;;
        -MD|-MMD)
            HAS_DEP=1
            DEP_FLAGS+=("$arg")
            ;;
        -MP)
            DEP_FLAGS+=("$arg")
            ;;
        -MF)
            HAS_MF=1
            DEP_FLAGS+=("$arg")
            if [ $((i + 1)) -lt $# ]; then
                i=$((i + 1))
                DEP_FLAGS+=("${ALL_ARGS[$i]}")
            fi
            ;;
        -MT|-MQ)
            HAS_MT=1
            DEP_FLAGS+=("$arg")
            if [ $((i + 1)) -lt $# ]; then
                i=$((i + 1))
                DEP_FLAGS+=("${ALL_ARGS[$i]}")
            fi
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

# Preprocessor-only (-E) or pure dependency-generation (-M/-MM)
if [ "$IS_PREPROC_ONLY" -eq 1 ]; then
    exec gcc "$@"
fi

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

compile_c_to_asm() {
    local src="$1"
    local asm_out="$2"
    local dep_target="$3"
    local idx="$4"
    local base
    base="$(basename "$src" .c)"
    local asm_dir
    asm_dir="$(dirname "$asm_out")"
    mkdir -p "$asm_dir"

    local tmp_i tmp_pir tmp_mid
    if [ "$KEEP_TEMPS" = "1" ]; then
        tmp_i="${asm_out%.s}.i"
        tmp_pir="${dep_target}.pir"
        tmp_mid="${dep_target}.mid"
    else
        tmp_i="${TMP_DIR}/${idx}_${base}.i"
        tmp_pir="${dep_target}.pir"
        tmp_mid="${TMP_DIR}/${idx}_${base}.mid"
    fi

    local extra_dep=()
    if [ "$HAS_DEP" -eq 1 ]; then
        extra_dep+=("${DEP_FLAGS[@]}")
        if [ "$HAS_MF" -eq 0 ]; then
            extra_dep+=("-MF" "${dep_target%.*}.d")
        fi
        if [ "$HAS_MT" -eq 0 ]; then
            extra_dep+=("-MT" "$dep_target")
        fi
    fi

    if [ "$HAS_STD" -eq 0 ]; then
        gcc -E -std=gnu11 "${CPP_FLAGS[@]}" "${extra_dep[@]}" "$src" -o "$tmp_i"
    else
        gcc -E "${CPP_FLAGS[@]}" "${extra_dep[@]}" "$src" -o "$tmp_i"
    fi

    local fe_args=("$tmp_i" "-o" "$asm_out" "--meter=${METER_MODE}")
    if [ "$ALLOW_GOTO" = "1" ]; then
        fe_args+=("--allow-c-goto")
    fi
    if [ "$PIC_MODE" -eq 1 ]; then
        fe_args+=("--fpic")
    fi
    if [ "$KEEP_TEMPS" = "1" ] || [ "$EMBED_MIDI" = "1" ]; then
        fe_args+=("--pir" "$tmp_pir")
    fi
    if [ "$EMBED_MIDI" = "1" ]; then
        fe_args+=("--midi" "$tmp_mid")
    fi

    run_lisp "$FRONTEND" "${fe_args[@]}"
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

    local tmp_s tmp_mid
    if [ "$KEEP_TEMPS" = "1" ]; then
        tmp_s="${obj%.o}.s"
        tmp_mid="${obj}.mid"
    else
        tmp_s="${TMP_DIR}/${idx}_${base}.s"
        tmp_mid="${TMP_DIR}/${idx}_${base}.mid"
    fi

    compile_c_to_asm "$src" "$tmp_s" "$obj" "$idx"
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

# Assembly-only (-S): compile each C source to .s without assembling
if [ "$IS_ASM_ONLY" -eq 1 ]; then
    idx=0
    for src in "${C_FILES[@]}"; do
        base="$(basename "$src" .c)"
        if [ "${#C_FILES[@]}" -eq 1 ] && [ -n "$OUT_FILE" ]; then
            asm_out="$OUT_FILE"
        else
            asm_out="${base}.s"
        fi
        compile_c_to_asm "$src" "$asm_out" "$asm_out" "$idx"
        idx=$((idx + 1))
    done
    exit 0
fi

# Single-step compile + link (e.g., canto-cc-native.sh foo.c -lm -o foo)
if [ "$IS_COMPILE" -eq 0 ]; then
    LINK_ARGS=()
    LINK_OBJS=("${OBJ_FILES[@]}")
    idx=0
    ai=0
    while [ $ai -lt "${#ALL_ARGS[@]}" ]; do
        arg="${ALL_ARGS[$ai]}"
        case "$arg" in
            -MD|-MMD|-MP|--meter=strict|--meter=soft)
                ;;
            -MF|-MT|-MQ|--meter)
                ai=$((ai + 1))
                ;;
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
        ai=$((ai + 1))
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
