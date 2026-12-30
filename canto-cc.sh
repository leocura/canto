#!/usr/bin/env bash
set -euo pipefail

CANTO_DIR="$(cd "$(dirname "${BASH_SOURCE[0]}")" && pwd)"
REAL_CC="${CANTO_REAL_CC:-clang}"

IS_COMPILE=0
IS_NO_LINK=0
OUT_FILE=""
C_FILES=()
OBJ_FILES=()
LL_FLAGS=()

args=("$@")
i=0
while [[ $i -lt ${#args[@]} ]]; do
    arg="${args[$i]}"
    case "$arg" in
        -c)
            IS_COMPILE=1
            ;;
        -E|-S|-M|-MM|--version|-v|-dumpmachine|-dumpversion|-print-*|--help)
            IS_NO_LINK=1
            ;;
        -o)
            if [[ $((i + 1)) -lt ${#args[@]} ]]; then
                OUT_FILE="${args[$((i+1))]}"
                i=$((i+1))
            fi
            ;;
        -o?*)
            OUT_FILE="${arg#-o}"
            ;;
        -MD|-MMD|-MP)
            # Do not forward depfile generation to the secondary -emit-llvm pass
            ;;
        -MF|-MT|-MQ)
            if [[ $((i + 1)) -lt ${#args[@]} ]]; then
                i=$((i+1))
            fi
            ;;
        -MF?*|-MT?*|-MQ?*)
            ;;
        *.c)
            C_FILES+=("$arg")
            ;;
        *.o|*.a)
            OBJ_FILES+=("$arg")
            ;;
        *)
            LL_FLAGS+=("$arg")
            ;;
    esac
    i=$((i+1))
done

emit_and_embed_harmony() {
    local src="$1"
    local elf_target="$2"
    local mid_out="$3"
    local ll_tmp="${elf_target}.canto.ll"

    "$REAL_CC" -S -emit-llvm "${LL_FLAGS[@]}" "$src" -o "$ll_tmp"
    sbcl --script "$CANTO_DIR/canto-llvm-bridge.lisp" "$ll_tmp" -o "$mid_out" >&2
    rm -f "$ll_tmp"

    if [[ -f "$mid_out" ]] && command -v objcopy >/dev/null 2>&1; then
        objcopy --add-section ".canto.harmony=$mid_out" \
                --set-section-flags ".canto.harmony=readonly,noload" \
                "$elf_target" 2>/dev/null || true
    fi
}

if [[ $IS_NO_LINK -eq 1 ]]; then
    exec "$REAL_CC" "$@"
elif [[ $IS_COMPILE -eq 1 && ${#C_FILES[@]} -gt 0 ]]; then
    # 1. Real C compilation to native .o
    "$REAL_CC" "$@"

    # 2. Compile-time CANTO prosodic verification + MIDI proof + ELF embedding
    for SRC in "${C_FILES[@]}"; do
        if [[ ${#C_FILES[@]} -eq 1 && -n "$OUT_FILE" ]]; then
            OBJ="$OUT_FILE"
        else
            OBJ="${SRC%.c}.o"
        fi
        emit_and_embed_harmony "$SRC" "$OBJ" "${OBJ}.mid"
    done
elif [[ ${#C_FILES[@]} -gt 0 ]]; then
    # Single-step compile + link (e.g. canto-cc.sh main.c -o main)
    "$REAL_CC" "$@"
    TARGET="${OUT_FILE:-a.out}"
    emit_and_embed_harmony "${C_FILES[0]}" "$TARGET" "${TARGET}.mid"
    if [[ -s "${TARGET}.mid" ]]; then
        echo "[canto-cc] Harmonic proof emitted: ${TARGET}.mid (ELF: ${TARGET})" >&2
    fi
elif [[ ${#OBJ_FILES[@]} -gt 0 ]]; then
    # Link step: build final ELF + expose a playable <target>.mid proof
    "$REAL_CC" "$@"
    TARGET="${OUT_FILE:-a.out}"
    FIRST_MID=""
    for obj in "${OBJ_FILES[@]}"; do
        if [[ -s "${obj}.mid" ]]; then
            FIRST_MID="${obj}.mid"
            break
        fi
    done
    if [[ -z "$FIRST_MID" ]]; then
        FIRST_MID=$(find . -maxdepth 3 -name "*.o.mid" -size +0c | head -n 1 || true)
    fi
    if [[ -n "$FIRST_MID" ]]; then
        cp "$FIRST_MID" "${TARGET}.mid"
        echo "[canto-cc] Harmonic proof emitted: ${TARGET}.mid (ELF: ${TARGET})" >&2
    fi
else
    exec "$REAL_CC" "$@"
fi
