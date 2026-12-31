#!/usr/bin/env bash
# canto-cc-native.sh — Drop-in C89/C99 CC wrapper for CANTO's pure Common Lisp frontend
# Pipeline (-c): gcc -E -P -> sbcl --script canto-c-frontend.lisp -> GNU as -> .o
# Link invocations (*.o -lSDL2 -lm -o bin) pass straight through to gcc.
#
# Environment toggles:
#   CANTO_ALLOW_C_GOTO=1  (default: 1 for legacy C89 TUs like Doom; set 0 for strict E0501)
#   CANTO_KEEP_TEMPS=1    (preserve .i, .s, .pir alongside .o)
#   CANTO_EMBED_MIDI=1    (embed .canto.harmony Stage 5 MIDI section via objcopy)

set -euo pipefail

CANTO_DIR="$(cd "$(dirname "${BASH_SOURCE[0]}")" && pwd)"
FRONTEND="${CANTO_DIR}/canto-c-frontend.lisp"
ALLOW_GOTO="${CANTO_ALLOW_C_GOTO:-1}"
KEEP_TEMPS="${CANTO_KEEP_TEMPS:-0}"
EMBED_MIDI="${CANTO_EMBED_MIDI:-0}"

IS_COMPILE=0
HAS_STD=0
OUT_FILE=""
C_FILES=()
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
            i=$((i + 1))
            OUT_FILE="${ALL_ARGS[$i]}"
            ;;
        -o*)
            OUT_FILE="${arg#-o}"
            ;;
        -I|-D|-U|-isystem|-include)
            CPP_FLAGS+=("$arg")
            i=$((i + 1))
            CPP_FLAGS+=("${ALL_ARGS[$i]}")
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
    esac
    i=$((i + 1))
done

# Non-compile (link or version/probe) invocations pass straight through to gcc
if [ "$IS_COMPILE" -eq 0 ] || [ "${#C_FILES[@]}" -eq 0 ]; then
    exec gcc "$@"
fi

# Compile each C source via gcc -E -P -> canto-c-frontend.lisp -> as
for src in "${C_FILES[@]}"; do
    base="$(basename "$src" .c)"
    if [ -n "$OUT_FILE" ]; then
        obj="$OUT_FILE"
    else
        obj="${base}.o"
    fi
    obj_dir="$(dirname "$obj")"
    mkdir -p "$obj_dir"

    if [ "$KEEP_TEMPS" = "1" ]; then
        tmp_i="${obj%.o}.i"
        tmp_s="${obj%.o}.s"
        tmp_pir="${obj%.o}.pir"
        tmp_mid="${obj%.o}.mid"
    else
        tmp_dir="$(mktemp -d)"
        trap 'rm -rf "$tmp_dir"' EXIT
        tmp_i="${tmp_dir}/${base}.i"
        tmp_s="${tmp_dir}/${base}.s"
        tmp_pir="${tmp_dir}/${base}.pir"
        tmp_mid="${tmp_dir}/${base}.mid"
    fi

    if [ "$HAS_STD" -eq 0 ]; then
        gcc -E -P -std=gnu11 "${CPP_FLAGS[@]}" "$src" -o "$tmp_i"
    else
        gcc -E -P "${CPP_FLAGS[@]}" "$src" -o "$tmp_i"
    fi

    fe_args=("$tmp_i" "-o" "$tmp_s")
    if [ "$ALLOW_GOTO" = "1" ]; then
        fe_args+=("--allow-c-goto")
    fi
    if [ "$KEEP_TEMPS" = "1" ]; then
        fe_args+=("--pir" "$tmp_pir")
    fi
    if [ "$EMBED_MIDI" = "1" ]; then
        fe_args+=("--midi" "$tmp_mid")
    fi

    sbcl --script "$FRONTEND" "${fe_args[@]}"
    as "$tmp_s" -o "$obj"

    if [ "$EMBED_MIDI" = "1" ] && [ -f "$tmp_mid" ]; then
        objcopy --add-section .canto.harmony="$tmp_mid" "$obj"
    fi
done
