#!/usr/bin/env bash
# canto-cc-native.sh — Drop-in C89/C99 CC wrapper for CANTO's pure Common Lisp frontend
# Pipeline (-c or direct compile+link): gcc -E -> Lisp canto-c-frontend.lisp -> GNU as -> .o [-> gcc link]
# Link invocations (*.o -lX11 -lm -o bin) link via gcc and emit/embed Stage 5 MIDI according to CANTO_MIDI.
#
# Environment toggles:
#   CANTO_LISP            (override Lisp runner: sbcl | ecl | clisp)
#   CANTO_NO_CACHE=1      (disable prebuilt SBCL core cache; run scripts directly)
#   CANTO_CACHE_DIR       (override SBCL core cache dir; default: ${XDG_CACHE_HOME:-$HOME/.cache}/canto)
#   CANTO_METER           (meter mode: strict | soft; default: strict; also --meter=strict|soft)
#   CANTO_MIDI            (MIDI output level: current | all | omit; default: current; also --midi=current|all|omit)
#                           current: emit MIDI matching active meter (strict 4/4&6/8 or honest soft odd-meter)
#                           all:     emit BOTH <out>.strict.mid and <out>.honest.mid
#                           omit:    do not emit a MIDI file or embed .canto.harmony
#   CANTO_ALLOW_C_GOTO=1  (default: 1 for legacy C89 TUs like Doom; set 0 for strict E0501)
#   CANTO_KEEP_TEMPS=1    (preserve .i, .s, .o.pir, .o.mid sidecars alongside .o)
#   CANTO_WAV=1           (also synthesize zero-dependency Baroque stereo WAV audio alongside MIDI; also --wav)
#   CANTO_EMBED_MIDI      (legacy alias: 0 -> omit, 1 -> current when CANTO_MIDI is unset)

set -euo pipefail

CANTO_DIR="$(cd "$(dirname "${BASH_SOURCE[0]}")" && pwd)"
FRONTEND="${CANTO_DIR}/canto-c-frontend.lisp"
STAGE5="${CANTO_DIR}/canto-stage5.lisp"
SYNTH="${CANTO_DIR}/canto-synth.lisp"
ALLOW_GOTO="${CANTO_ALLOW_C_GOTO:-1}"
KEEP_TEMPS="${CANTO_KEEP_TEMPS:-0}"
EMIT_WAV="${CANTO_WAV:-0}"
METER_MODE="${CANTO_METER:-strict}"
if [ -n "${CANTO_MIDI:-}" ]; then
    MIDI_LEVEL="$CANTO_MIDI"
elif [ "${CANTO_EMBED_MIDI:-}" = "0" ]; then
    MIDI_LEVEL="omit"
else
    MIDI_LEVEL="current"
fi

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
PASSTHROUGH_ARGS=()
ALL_ARGS=("$@")

i=0
while [ $i -lt $# ]; do
    arg="${ALL_ARGS[$i]}"
    case "$arg" in
        -E|-M|-MM)
            IS_PREPROC_ONLY=1
            PASSTHROUGH_ARGS+=("$arg")
            ;;
        -S)
            IS_ASM_ONLY=1
            PASSTHROUGH_ARGS+=("$arg")
            ;;
        -c)
            IS_COMPILE=1
            PASSTHROUGH_ARGS+=("$arg")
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
        --midi=all|--midi=current|--midi=omit)
            MIDI_LEVEL="${arg#--midi=}"
            ;;
        --midi)
            if [ $((i + 1)) -lt $# ]; then
                i=$((i + 1))
                MIDI_LEVEL="${ALL_ARGS[$i]}"
            fi
            ;;
        --wav)
            EMIT_WAV=1
            ;;
        -fPIC|-fpic|-fPIE|-fpie)
            PIC_MODE=1
            CPP_FLAGS+=("$arg")
            PASSTHROUGH_ARGS+=("$arg")
            ;;
        -MD|-MMD)
            HAS_DEP=1
            DEP_FLAGS+=("$arg")
            PASSTHROUGH_ARGS+=("$arg")
            ;;
        -MP)
            DEP_FLAGS+=("$arg")
            PASSTHROUGH_ARGS+=("$arg")
            ;;
        -MF)
            HAS_MF=1
            DEP_FLAGS+=("$arg")
            PASSTHROUGH_ARGS+=("$arg")
            if [ $((i + 1)) -lt $# ]; then
                i=$((i + 1))
                DEP_FLAGS+=("${ALL_ARGS[$i]}")
                PASSTHROUGH_ARGS+=("${ALL_ARGS[$i]}")
            fi
            ;;
        -MT|-MQ)
            HAS_MT=1
            DEP_FLAGS+=("$arg")
            PASSTHROUGH_ARGS+=("$arg")
            if [ $((i + 1)) -lt $# ]; then
                i=$((i + 1))
                DEP_FLAGS+=("${ALL_ARGS[$i]}")
                PASSTHROUGH_ARGS+=("${ALL_ARGS[$i]}")
            fi
            ;;
        -o)
            PASSTHROUGH_ARGS+=("$arg")
            if [ $((i + 1)) -lt $# ]; then
                i=$((i + 1))
                OUT_FILE="${ALL_ARGS[$i]}"
                PASSTHROUGH_ARGS+=("$OUT_FILE")
            fi
            ;;
        -o?*)
            OUT_FILE="${arg#-o}"
            PASSTHROUGH_ARGS+=("$arg")
            ;;
        -I|-D|-U|-isystem|-include)
            CPP_FLAGS+=("$arg")
            PASSTHROUGH_ARGS+=("$arg")
            if [ $((i + 1)) -lt $# ]; then
                i=$((i + 1))
                CPP_FLAGS+=("${ALL_ARGS[$i]}")
                PASSTHROUGH_ARGS+=("${ALL_ARGS[$i]}")
            fi
            ;;
        -std=*)
            HAS_STD=1
            CPP_FLAGS+=("$arg")
            PASSTHROUGH_ARGS+=("$arg")
            ;;
        -I*|-D*|-U*)
            CPP_FLAGS+=("$arg")
            PASSTHROUGH_ARGS+=("$arg")
            ;;
        *.c)
            C_FILES+=("$arg")
            PASSTHROUGH_ARGS+=("$arg")
            ;;
        *.o|*.a)
            OBJ_FILES+=("$arg")
            PASSTHROUGH_ARGS+=("$arg")
            ;;
        *)
            PASSTHROUGH_ARGS+=("$arg")
            ;;
    esac
    i=$((i + 1))
done

case "$MIDI_LEVEL" in
    all|current|omit) ;;
    *)
        echo "canto-cc-native.sh: invalid --midi/CANTO_MIDI level '$MIDI_LEVEL' (expected: current | all | omit)" >&2
        exit 2
        ;;
esac

case "$METER_MODE" in
    strict|soft) ;;
    *)
        echo "canto-cc-native.sh: invalid --meter/CANTO_METER mode '$METER_MODE' (expected: strict | soft)" >&2
        exit 2
        ;;
esac

# Preprocessor-only (-E) or pure dependency-generation (-M/-MM)
if [ "$IS_PREPROC_ONLY" -eq 1 ]; then
    exec gcc "${PASSTHROUGH_ARGS[@]}"
fi

# Shared Lisp runner (auto-invalidating SBCL core cache with ECL/CLISP fallback)
# shellcheck source=canto-run-lisp.sh
source "${CANTO_DIR}/canto-run-lisp.sh"

embed_pir_section() {
    local elf_target="$1"
    local pir_file="$2"
    if [ -s "$pir_file" ] && command -v objcopy >/dev/null 2>&1; then
        objcopy --remove-section .canto.pir "$elf_target" 2>/dev/null || true
        objcopy --add-section ".canto.pir=${pir_file}" \
                --set-section-flags ".canto.pir=readonly,noload" \
                "$elf_target"
    fi
}

strip_pir_section() {
    local elf_target="$1"
    if [ -f "$elf_target" ] && command -v objcopy >/dev/null 2>&1; then
        objcopy --remove-section .canto.pir "$elf_target" 2>/dev/null || true
    fi
}

collect_pir_into_file() {
    local out_pir="$1"
    local work_dir="$2"
    shift 2
    local count=0
    local idx=0
    local obj ext_pir
    : > "$out_pir"
    for obj in "$@"; do
        if [ -s "${obj}.pir" ]; then
            cat "${obj}.pir" >> "$out_pir"
            printf '\n' >> "$out_pir"
            count=$((count + 1))
        elif [ -f "$obj" ] && command -v objcopy >/dev/null 2>&1; then
            ext_pir="${work_dir}/ext_${idx}.pir"
            if objcopy --dump-section ".canto.pir=${ext_pir}" "$obj" 2>/dev/null && [ -s "$ext_pir" ]; then
                cat "$ext_pir" >> "$out_pir"
                printf '\n' >> "$out_pir"
                count=$((count + 1))
            fi
        fi
        idx=$((idx + 1))
    done
    [ "$count" -gt 0 ]
}

embed_harmony_section() {
    local elf_target="$1"
    local mid_file="$2"
    local sec_name="${3:-.canto.harmony}"

    if [ -s "$mid_file" ] && command -v objcopy >/dev/null 2>&1; then
        if command -v sha256sum >/dev/null 2>&1; then
            local tmp_text
            tmp_text="$(mktemp)"
            if objcopy -O binary --only-section=.text "$elf_target" "$tmp_text" 2>/dev/null; then
                local text_sha text_bytes
                text_sha="$(sha256sum "$tmp_text" | awk '{print $1}')"
                text_bytes="$(wc -c < "$tmp_text" | tr -d ' ')"
                if ! run_lisp "$STAGE5" --stamp-elf-binding "$mid_file" "$text_sha" "$text_bytes" >/dev/null; then
                    rm -f "$tmp_text"
                    echo "canto-cc-native.sh: failed to stamp ELF .text binding into '$mid_file'" >&2
                    return 1
                fi
            fi
            rm -f "$tmp_text"
        fi
        objcopy --remove-section "$sec_name" "$elf_target" 2>/dev/null || true
        objcopy --add-section "${sec_name}=${mid_file}" \
                --set-section-flags "${sec_name}=readonly,noload" \
                "$elf_target"
    fi
}

embed_midi_for_target() {
    local elf_target="$1"
    local base_prefix="$2"

    case "$MIDI_LEVEL" in
        current)
            embed_harmony_section "$elf_target" "${base_prefix}.mid" ".canto.harmony"
            ;;
        all)
            if [ "$METER_MODE" = "soft" ]; then
                embed_harmony_section "$elf_target" "${base_prefix}.honest.mid" ".canto.harmony"
            else
                embed_harmony_section "$elf_target" "${base_prefix}.strict.mid" ".canto.harmony"
            fi
            embed_harmony_section "$elf_target" "${base_prefix}.strict.mid" ".canto.harmony.strict"
            embed_harmony_section "$elf_target" "${base_prefix}.honest.mid" ".canto.harmony.honest"
            ;;
    esac
}

render_wav_for_target() {
    local base_prefix="$1"
    [ "$EMIT_WAV" = "1" ] || return 0
    case "$MIDI_LEVEL" in
        current)
            [ -s "${base_prefix}.mid" ] && run_lisp "$SYNTH" "${base_prefix}.mid" -o "${base_prefix}.wav" >&2
            ;;
        all)
            [ -s "${base_prefix}.strict.mid" ] && run_lisp "$SYNTH" "${base_prefix}.strict.mid" -o "${base_prefix}.strict.wav" >&2
            [ -s "${base_prefix}.honest.mid" ] && run_lisp "$SYNTH" "${base_prefix}.honest.mid" -o "${base_prefix}.honest.wav" >&2
            ;;
    esac
}

emit_merged_midi_for_target() {
    local elf_target="$1"
    local combined_pir="$2"
    local wav_flags=()
    if [ "$EMIT_WAV" = "1" ]; then
        wav_flags+=(--wav)
    fi

    case "$MIDI_LEVEL" in
        current)
            run_lisp "$STAGE5" --meter="$METER_MODE" --pir "$combined_pir" -o "${elf_target}.mid" --bpm 112 "${wav_flags[@]}" >&2
            embed_midi_for_target "$elf_target" "$elf_target"
            ;;
        all)
            run_lisp "$STAGE5" --meter=strict --pir "$combined_pir" -o "${elf_target}.strict.mid" --bpm 112 "${wav_flags[@]}" >&2
            run_lisp "$STAGE5" --meter=soft   --pir "$combined_pir" -o "${elf_target}.honest.mid" --bpm 112 "${wav_flags[@]}" >&2
            embed_midi_for_target "$elf_target" "$elf_target"
            ;;
    esac
}

compile_c_to_asm() {
    local src="$1"
    local asm_out="$2"
    local dep_target="$3"
    local idx="$4"
    local midi_prefix="${5:-$dep_target}"
    local pir_out="${6:-${dep_target}.pir}"
    local base
    base="$(basename "$src" .c)"
    local asm_dir
    asm_dir="$(dirname "$asm_out")"
    mkdir -p "$asm_dir"

    local tmp_i
    if [ "$KEEP_TEMPS" = "1" ]; then
        tmp_i="${asm_out%.s}.i"
    else
        tmp_i="${TMP_DIR}/${idx}_${base}.i"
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
        gcc -E -std=gnu11 -D__CANTO__=1 "${CPP_FLAGS[@]}" "${extra_dep[@]}" "$src" -o "$tmp_i"
    else
        gcc -E -D__CANTO__=1 "${CPP_FLAGS[@]}" "${extra_dep[@]}" "$src" -o "$tmp_i"
    fi

    local fe_args=("$tmp_i" "-o" "$asm_out" "--meter=${METER_MODE}")
    if [ "$ALLOW_GOTO" = "1" ]; then
        fe_args+=("--allow-c-goto")
    fi
    if [ "$PIC_MODE" -eq 1 ]; then
        fe_args+=("--fpic")
    fi
    if [ "$KEEP_TEMPS" = "1" ] || [ "$MIDI_LEVEL" != "omit" ]; then
        fe_args+=("--pir" "$pir_out")
    fi
    case "$MIDI_LEVEL" in
        current)
            fe_args+=("--midi" "${midi_prefix}.mid")
            ;;
        all)
            fe_args+=("--midi-strict" "${midi_prefix}.strict.mid" "--midi-honest" "${midi_prefix}.honest.mid")
            ;;
    esac

    run_lisp "$FRONTEND" "${fe_args[@]}"
}

compile_c_to_obj() {
    local src="$1"
    local obj="$2"
    local idx="$3"
    local midi_prefix="${4:-$obj}"
    local base
    base="$(basename "$src" .c)"
    local obj_dir
    obj_dir="$(dirname "$obj")"
    mkdir -p "$obj_dir"

    local tmp_s tmp_pir
    if [ "$KEEP_TEMPS" = "1" ]; then
        tmp_s="${obj%.o}.s"
        tmp_pir="${obj}.pir"
    else
        tmp_s="${TMP_DIR}/${idx}_${base}.s"
        tmp_pir="${TMP_DIR}/${idx}_${base}.pir"
    fi

    compile_c_to_asm "$src" "$tmp_s" "$obj" "$idx" "$midi_prefix" "$tmp_pir"
    as "$tmp_s" -o "$obj"

    if [ "$MIDI_LEVEL" != "omit" ]; then
        embed_pir_section "$obj" "$tmp_pir"
        embed_midi_for_target "$obj" "$midi_prefix"
    fi
}

POLYPHONY_LINK_FLAGS=()
maybe_link_polyphony_runtime() {
    # Auto-link runtime/canto_polyphony.c + -lpthread ONLY when linked objects
    # reference __canto_canon_run or __canto_fugue_run (zero overhead for normal C).
    local tmp_dir="$1"
    shift
    local need=0
    local obj
    for obj in "$@"; do
        if [ -f "$obj" ] && nm -u "$obj" 2>/dev/null | grep -Eq '(^|[[:space:]])(__canto_canon_run|__canto_fugue_run|__canto_dswp_run)$'; then
            need=1
            break
        fi
    done
    if [ "$need" -eq 1 ]; then
        local poly_obj="${tmp_dir}/canto_polyphony.o"
        gcc -O2 -pthread -c "${CANTO_DIR}/runtime/canto_polyphony.c" -o "$poly_obj"
        POLYPHONY_LINK_FLAGS=("$poly_obj" -lpthread)
    else
        POLYPHONY_LINK_FLAGS=()
    fi
}

# Pure link or compiler-probe invocations (no .c sources)
if [ "${#C_FILES[@]}" -eq 0 ]; then
    if [ "$IS_COMPILE" -eq 0 ] && [ "${#OBJ_FILES[@]}" -gt 0 ]; then
        TMP_DIR="$(mktemp -d)"
        trap 'rm -rf "$TMP_DIR"' EXIT
        maybe_link_polyphony_runtime "$TMP_DIR" "${OBJ_FILES[@]}"
        gcc "${PASSTHROUGH_ARGS[@]}" "${POLYPHONY_LINK_FLAGS[@]}"
        TARGET="${OUT_FILE:-a.out}"
        strip_pir_section "$TARGET"
        if [ "$MIDI_LEVEL" != "omit" ] && [ -f "$TARGET" ]; then
            COMBINED_PIR="${TMP_DIR}/combined.pir"
            if collect_pir_into_file "$COMBINED_PIR" "$TMP_DIR" "${OBJ_FILES[@]}"; then
                emit_merged_midi_for_target "$TARGET" "$COMBINED_PIR"
            fi
        fi
        exit 0
    fi
    exec gcc "${PASSTHROUGH_ARGS[@]}"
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
        compile_c_to_asm "$src" "$asm_out" "$asm_out" "$idx" "${asm_out%.s}"
        idx=$((idx + 1))
    done
    exit 0
fi

# Single-step compile + link (e.g., canto-cc-native.sh foo.c -lm -o foo)
if [ "$IS_COMPILE" -eq 0 ]; then
    LINK_ARGS=()
    LINK_OBJS=("${OBJ_FILES[@]}")
    TARGET="${OUT_FILE:-a.out}"
    SINGLE_TU_FAST=0
    if [ "${#C_FILES[@]}" -eq 1 ] && [ "${#OBJ_FILES[@]}" -eq 0 ]; then
        SINGLE_TU_FAST=1
    fi
    idx=0
    ai=0
    while [ $ai -lt "${#ALL_ARGS[@]}" ]; do
        arg="${ALL_ARGS[$ai]}"
        case "$arg" in
            -MD|-MMD|-MP|--meter=strict|--meter=soft|--midi=all|--midi=current|--midi=omit|--wav)
                ;;
            -MF|-MT|-MQ|--meter|--midi)
                ai=$((ai + 1))
                ;;
            *.c)
                base="$(basename "$arg" .c)"
                tmp_obj="${TMP_DIR}/${idx}_${base}.o"
                if [ "$SINGLE_TU_FAST" -eq 1 ]; then
                    compile_c_to_obj "$arg" "$tmp_obj" "$idx" "$TARGET"
                else
                    compile_c_to_obj "$arg" "$tmp_obj" "$idx" "$tmp_obj"
                fi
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
    maybe_link_polyphony_runtime "$TMP_DIR" "${LINK_OBJS[@]}"
    gcc "${LINK_ARGS[@]}" "${POLYPHONY_LINK_FLAGS[@]}"
    strip_pir_section "$TARGET"
    if [ "$MIDI_LEVEL" != "omit" ] && [ -f "$TARGET" ]; then
        if [ "$SINGLE_TU_FAST" -eq 1 ]; then
            embed_midi_for_target "$TARGET" "$TARGET"
            render_wav_for_target "$TARGET"
        else
            COMBINED_PIR="${TMP_DIR}/combined.pir"
            if collect_pir_into_file "$COMBINED_PIR" "$TMP_DIR" "${LINK_OBJS[@]}"; then
                emit_merged_midi_for_target "$TARGET" "$COMBINED_PIR"
            fi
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
    if [ "$KEEP_TEMPS" = "1" ]; then
        midi_pfx="$obj"
    else
        midi_pfx="${TMP_DIR}/${idx}_${base}"
    fi
    compile_c_to_obj "$src" "$obj" "$idx" "$midi_pfx"
    idx=$((idx + 1))
done
