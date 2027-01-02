#!/usr/bin/env bash
# canto-verify-elf.sh — Verify ELF .text integrity against the embedded .canto.harmony MIDI section
# (and optionally verify P-IR D_12 harmonic seals via Stage 5).
#
# Usage:
#   ./canto-verify-elf.sh <elf-binary> [--section .canto.harmony]
#                         [--expected-sha256 <hex>]
#                         [--pir <file.pir>] [--verify-seal <seals>]
#
# Exit codes:
#   0  VERIFIED (Q.E.D.)
#   1  Usage / missing dependency / missing file error
#   2  TAMPER DETECTED (.text mismatch, missing/corrupt .canto.harmony, or D_12 dc != 0)

set -euo pipefail

CANTO_DIR="$(cd "$(dirname "${BASH_SOURCE[0]}")" && pwd)"
STAGE5="${CANTO_DIR}/canto-stage5.lisp"

ELF_TARGET=""
SECTION=".canto.harmony"
EXPECTED_SHA=""
PIR_FILE=""
VERIFY_SEAL=""
LISP_BIN="${CANTO_LISP:-}"

usage() {
    echo "Usage: $0 <elf-binary> [--section .canto.harmony] [--expected-sha256 <hex>] [--pir <file.pir>] [--verify-seal <seals>]" >&2
    exit 1
}

while [ "$#" -gt 0 ]; do
    case "$1" in
        --section)
            [ "$#" -ge 2 ] || usage
            SECTION="$2"; shift 2 ;;
        --section=*)
            SECTION="${1#*=}"; shift ;;
        --expected-sha256)
            [ "$#" -ge 2 ] || usage
            EXPECTED_SHA="$(echo "$2" | tr 'A-F' 'a-f')"; shift 2 ;;
        --expected-sha256=*)
            EXPECTED_SHA="$(echo "${1#*=}" | tr 'A-F' 'a-f')"; shift ;;
        --pir)
            [ "$#" -ge 2 ] || usage
            PIR_FILE="$2"; shift 2 ;;
        --verify-seal)
            [ "$#" -ge 2 ] || usage
            VERIFY_SEAL="$2"; shift 2 ;;
        -h|--help)
            usage ;;
        -*)
            echo "canto-verify-elf.sh: unknown option '$1'" >&2
            usage ;;
        *)
            if [ -z "$ELF_TARGET" ]; then
                ELF_TARGET="$1"; shift
            else
                echo "canto-verify-elf.sh: unexpected argument '$1'" >&2
                usage
            fi ;;
    esac
done

[ -n "$ELF_TARGET" ] || usage
if [ ! -f "$ELF_TARGET" ]; then
    echo "canto-verify-elf.sh: file not found: $ELF_TARGET" >&2
    exit 1
fi

for cmd in objcopy sha256sum; do
    if ! command -v "$cmd" >/dev/null 2>&1; then
        echo "canto-verify-elf.sh: required tool '$cmd' not found" >&2
        exit 1
    fi
done

run_lisp() {
    local script="$1"
    shift
    if [ -n "$LISP_BIN" ]; then
        case "$LISP_BIN" in
            sbcl)  sbcl --script "$script" "$@" ;;
            ecl)   ecl --shell "$script" -- "$@" ;;
            clisp) clisp "$script" "$@" ;;
            *)     "$LISP_BIN" "$script" "$@" ;;
        esac
    elif command -v sbcl >/dev/null 2>&1; then
        sbcl --script "$script" "$@"
    elif command -v ecl >/dev/null 2>&1; then
        ecl --shell "$script" -- "$@"
    elif command -v clisp >/dev/null 2>&1; then
        clisp "$script" "$@"
    else
        echo "canto-verify-elf.sh: no supported Common Lisp implementation found (tried sbcl, ecl, clisp)" >&2
        exit 1
    fi
}

TMP_DIR="$(mktemp -d)"
trap 'rm -rf "$TMP_DIR"' EXIT

DUMP_MID="${TMP_DIR}/harmony.mid"
DUMP_TEXT="${TMP_DIR}/text.bin"

if ! objcopy --dump-section "${SECTION}=${DUMP_MID}" "$ELF_TARGET" 2>/dev/null || [ ! -s "$DUMP_MID" ]; then
    echo "TAMPER DETECTED: ELF section '${SECTION}' missing or empty in ${ELF_TARGET}" >&2
    exit 2
fi

if ! objcopy -O binary --only-section=.text "$ELF_TARGET" "$DUMP_TEXT" 2>/dev/null; then
    echo "TAMPER DETECTED: ELF section '.text' missing in ${ELF_TARGET}" >&2
    exit 2
fi

ACTUAL_SHA="$(sha256sum "$DUMP_TEXT" | awk '{print $1}')"
ACTUAL_BYTES="$(wc -c < "$DUMP_TEXT" | tr -d ' ')"

BIND_OUT=""
if ! BIND_OUT="$(run_lisp "$STAGE5" --inspect-elf-binding "$DUMP_MID")"; then
    echo "TAMPER DETECTED: '${SECTION}' is missing a valid CANTO-ELF-BIND v1 SMF meta-event" >&2
    exit 2
fi

EMBED_SHA="$(echo "$BIND_OUT" | awk '{print $1}')"
EMBED_BYTES="$(echo "$BIND_OUT" | awk '{print $2}')"

if [ "$ACTUAL_SHA" != "$EMBED_SHA" ] || [ "$ACTUAL_BYTES" != "$EMBED_BYTES" ]; then
    echo "TAMPER DETECTED: .text does not match ${SECTION} binding in ${ELF_TARGET}" >&2
    echo "  Actual .text  : sha256=${ACTUAL_SHA} (${ACTUAL_BYTES} B)" >&2
    echo "  MIDI binding  : sha256=${EMBED_SHA} (${EMBED_BYTES} B)" >&2
    exit 2
fi

if [ -n "$EXPECTED_SHA" ] && [ "$ACTUAL_SHA" != "$EXPECTED_SHA" ]; then
    echo "TAMPER DETECTED: .text does not match external --expected-sha256" >&2
    echo "  Actual .text  : sha256=${ACTUAL_SHA}" >&2
    echo "  Expected      : sha256=${EXPECTED_SHA}" >&2
    exit 2
fi

if [ -n "$PIR_FILE" ]; then
    S5_ARGS=(--pir "$PIR_FILE" -o "${TMP_DIR}/verify.mid")
    if [ -n "$VERIFY_SEAL" ]; then
        S5_ARGS+=(--verify-seal "$VERIFY_SEAL")
    fi
    if ! run_lisp "$STAGE5" "${S5_ARGS[@]}" >/dev/null; then
        echo "TAMPER DETECTED: Stage 5 P-IR D_12 attestation failed (dc != 0)" >&2
        exit 2
    fi
fi

echo "CANTO ELF Verification: Q.E.D. (VERIFIED)"
echo "  Target   : ${ELF_TARGET} (${SECTION})"
echo "  .text    : ${ACTUAL_BYTES} B | sha256=${ACTUAL_SHA}"
if [ -n "$EXPECTED_SHA" ]; then
    echo "  Anchor   : matched external --expected-sha256"
fi
if [ -n "$PIR_FILE" ]; then
    echo "  P-IR D12 : dc = 0 (${PIR_FILE})"
fi
exit 0
