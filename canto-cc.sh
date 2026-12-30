#!/usr/bin/env bash
set -euo pipefail

CANTO_DIR="$(cd "$(dirname "${BASH_SOURCE[0]}")" && pwd)"
REAL_CC="${CANTO_REAL_CC:-clang}"

IS_COMPILE=0
OUT_FILE=""
C_FILES=()
LL_FLAGS=()

args=("$@")
i=0
while [[ $i -lt ${#args[@]} ]]; do
    arg="${args[$i]}"
    case "$arg" in
        -c)
            IS_COMPILE=1
            ;;
        -o)
            OUT_FILE="${args[$((i+1))]}"
            i=$((i+1))
            ;;
        *.c)
            C_FILES+=("$arg")
            ;;
        *)
            LL_FLAGS+=("$arg")
            ;;
    esac
    i=$((i+1))
done

if [[ $IS_COMPILE -eq 1 && ${#C_FILES[@]} -gt 0 ]]; then
    # 1. Real C compilation to native .o
    "$REAL_CC" "$@"

    # 2. Compile-time CANTO prosodic verification + MIDI proof
    SRC="${C_FILES[0]}"
    OBJ="${OUT_FILE:-${SRC%.c}.o}"
    LL_TMP="${OBJ}.canto.ll"
    MID_OUT="${OBJ}.mid"

    "$REAL_CC" -S -emit-llvm "${LL_FLAGS[@]}" "$SRC" -o "$LL_TMP"
    sbcl --script "$CANTO_DIR/canto-llvm-bridge.lisp" "$LL_TMP" -o "$MID_OUT"
    rm -f "$LL_TMP"

    # 3. Embed harmonic proof into ELF .note.canto.harmony section
    if [[ -f "$MID_OUT" ]] && command -v objcopy >/dev/null 2>&1; then
        objcopy --add-section ".note.canto.harmony=$MID_OUT" \
                --set-section-flags ".note.canto.harmony=readonly,noload" \
                "$OBJ" 2>/dev/null || true
    fi
else
    # Link step: build final ELF + copy/expose a playable <target>.mid proof
    "$REAL_CC" "$@"
    TARGET="${OUT_FILE:-a.out}"
    FIRST_MID=$(find . -maxdepth 3 -name "*.o.mid" -size +0c | head -n 1 || true)
    if [[ -n "$FIRST_MID" ]]; then
        cp "$FIRST_MID" "${TARGET}.mid"
        echo "[canto-cc] Harmonic proof emitted: ${TARGET}.mid (ELF: ${TARGET})"
    fi
fi