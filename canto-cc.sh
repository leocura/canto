#!/usr/bin/env bash
set -euo pipefail

CANTO_DIR="$(cd "$(dirname "${BASH_SOURCE[0]}")" && pwd)"
REAL_CC="${CANTO_REAL_CC:-clang}"
CANTO_ISA="${CANTO_ISA:-fixed32}"

run_lisp_script() {
    if [[ -n "${CANTO_LISP:-}" ]]; then
        "$CANTO_LISP" "$@"
    elif command -v sbcl >/dev/null 2>&1; then
        sbcl --script "$@"
    elif command -v ecl >/dev/null 2>&1; then
        ecl --shell "$@"
    elif command -v clisp >/dev/null 2>&1; then
        clisp "$@"
    else
        echo "[canto-cc] ERROR: No supported Common Lisp runtime (sbcl, ecl, clisp) found." >&2
        return 1
    fi
}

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
        -l*|-L*|-Wl,*|-shared|-static|-pie|-no-pie|-rdynamic|-pthread|-s|-rpath*)
            # Do not forward linker-only flags to the secondary -S -emit-llvm pass
            ;;
        -T|-Map)
            if [[ $((i + 1)) -lt ${#args[@]} ]]; then
                i=$((i+1))
            fi
            ;;
        *)
            LL_FLAGS+=("$arg")
            ;;
    esac
    i=$((i+1))
done

embed_harmony_section() {
    local elf_target="$1"
    local mid_file="$2"

    if [[ -s "$mid_file" ]] && command -v objcopy >/dev/null 2>&1; then
        # Remove any prior or ld-concatenated .canto.harmony before embedding a single valid SMF
        objcopy --remove-section ".canto.harmony" "$elf_target" 2>/dev/null || true
        if ! objcopy --add-section ".canto.harmony=$mid_file" \
                     --set-section-flags ".canto.harmony=readonly,noload" \
                     "$elf_target" 2>/dev/null; then
            echo "[canto-cc] WARN: objcopy failed to embed .canto.harmony into $elf_target" >&2
        fi
    fi
}

emit_and_embed_harmony() {
    local src="$1"
    local elf_target="$2"
    local mid_out="$3"
    local pir_out="$4"
    local ll_tmp="${elf_target}.canto.ll"

    "$REAL_CC" -S -emit-llvm "${LL_FLAGS[@]}" "$src" -o "$ll_tmp"
    run_lisp_script "$CANTO_DIR/canto-llvm-bridge.lisp" "$ll_tmp" -o "$mid_out" --pir "$pir_out" --isa "$CANTO_ISA" >&2
    rm -f "$ll_tmp"

    embed_harmony_section "$elf_target" "$mid_out"
}

link_pir_proofs() {
    local elf_target="$1"
    local mid_out="$2"
    shift 2
    local pir_files=("$@")
    local combined_pir="${elf_target}.canto.combined.pir"

    : > "$combined_pir"
    for p in "${pir_files[@]}"; do
        if [[ -s "$p" ]]; then
            cat "$p" >> "$combined_pir"
            printf '\n' >> "$combined_pir"
        fi
    done

    if [[ -s "$combined_pir" ]]; then
        run_lisp_script "$CANTO_DIR/canto-stage5.lisp" --pir "$combined_pir" -o "$mid_out" --bpm 112 --isa "$CANTO_ISA" >&2
        embed_harmony_section "$elf_target" "$mid_out"
    fi
    rm -f "$combined_pir"
}

if [[ $IS_NO_LINK -eq 1 ]]; then
    exec "$REAL_CC" "$@"
elif [[ $IS_COMPILE -eq 1 && ${#C_FILES[@]} -gt 0 ]]; then
    # 1. Real C compilation to native .o
    "$REAL_CC" "$@"

    # 2. Compile-time CANTO prosodic verification + per-TU P-IR/MIDI proof + ELF embedding
    for SRC in "${C_FILES[@]}"; do
        if [[ ${#C_FILES[@]} -eq 1 && -n "$OUT_FILE" ]]; then
            OBJ="$OUT_FILE"
        else
            OBJ="${SRC%.c}.o"
        fi
        emit_and_embed_harmony "$SRC" "$OBJ" "${OBJ}.mid" "${OBJ}.pir"
    done
elif [[ ${#C_FILES[@]} -gt 0 ]]; then
    # Single-step compile + link (handles 1 or more .c files + any .o inputs)
    "$REAL_CC" "$@"
    TARGET="${OUT_FILE:-a.out}"
    if [[ ${#C_FILES[@]} -eq 1 && ${#OBJ_FILES[@]} -eq 0 ]]; then
        emit_and_embed_harmony "${C_FILES[0]}" "$TARGET" "${TARGET}.mid" "${TARGET}.canto.tmp.pir"
        rm -f "${TARGET}.canto.tmp.pir"
    else
        TMP_PIRS=()
        idx=0
        for SRC in "${C_FILES[@]}"; do
            ll_tmp="${TARGET}.canto.${idx}.ll"
            pir_tmp="${TARGET}.canto.${idx}.pir"
            "$REAL_CC" -S -emit-llvm "${LL_FLAGS[@]}" "$SRC" -o "$ll_tmp"
            run_lisp_script "$CANTO_DIR/canto-llvm-bridge.lisp" "$ll_tmp" --pir "$pir_tmp" --pir-only --isa "$CANTO_ISA" >&2
            rm -f "$ll_tmp"
            [[ -s "$pir_tmp" ]] && TMP_PIRS+=("$pir_tmp")
            idx=$((idx + 1))
        done
        for obj in "${OBJ_FILES[@]}"; do
            [[ -s "${obj}.pir" ]] && TMP_PIRS+=("${obj}.pir")
        done
        if [[ ${#TMP_PIRS[@]} -gt 0 ]]; then
            link_pir_proofs "$TARGET" "${TARGET}.mid" "${TMP_PIRS[@]}"
        fi
        for ((k = 0; k < idx; k++)); do
            rm -f "${TARGET}.canto.${k}.pir"
        done
    fi
    if [[ -s "${TARGET}.mid" ]]; then
        echo "[canto-cc] Harmonic proof emitted: ${TARGET}.mid (ELF: ${TARGET})" >&2
    fi
elif [[ ${#OBJ_FILES[@]} -gt 0 ]]; then
    # Link step: merge all TU P-IR proofs into one valid SMF and replace ld-concatenated ELF section
    "$REAL_CC" "$@"
    TARGET="${OUT_FILE:-a.out}"
    LINK_PIRS=()
    for obj in "${OBJ_FILES[@]}"; do
        if [[ -s "${obj}.pir" ]]; then
            LINK_PIRS+=("${obj}.pir")
        fi
    done
    if [[ ${#LINK_PIRS[@]} -eq 0 ]]; then
        while IFS= read -r p; do
            [[ -n "$p" ]] && LINK_PIRS+=("$p")
        done < <(find . -maxdepth 3 -name "*.o.pir" -size +0c | sort || true)
    fi
    if [[ ${#LINK_PIRS[@]} -gt 0 ]]; then
        link_pir_proofs "$TARGET" "${TARGET}.mid" "${LINK_PIRS[@]}"
        if [[ -s "${TARGET}.mid" ]]; then
            echo "[canto-cc] Unified harmonic proof emitted (${#LINK_PIRS[@]} TUs): ${TARGET}.mid (ELF: ${TARGET})" >&2
        fi
    else
        # Fallback if only pre-existing .o.mid files are available
        FIRST_MID=""
        for obj in "${OBJ_FILES[@]}"; do
            if [[ -s "${obj}.mid" ]]; then
                FIRST_MID="${obj}.mid"
                break
            fi
        done
        if [[ -z "$FIRST_MID" ]]; then
            FIRST_MID=$(find . -maxdepth 3 -name "*.o.mid" -size +0c | sort | head -n 1 || true)
        fi
        if [[ -n "$FIRST_MID" ]]; then
            cp "$FIRST_MID" "${TARGET}.mid"
            embed_harmony_section "$TARGET" "${TARGET}.mid"
            echo "[canto-cc] Harmonic proof emitted: ${TARGET}.mid (ELF: ${TARGET})" >&2
        fi
    fi
else
    exec "$REAL_CC" "$@"
fi
