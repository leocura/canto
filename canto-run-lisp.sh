#!/usr/bin/env bash
# canto-run-lisp.sh — Shared Common Lisp runner with auto-invalidating SBCL core cache
# Sourced by canto-cc-native.sh, canto-verify-elf.sh, and verify-all.sh.
#
# Environment toggles:
#   CANTO_LISP        Override Lisp runtime (sbcl | ecl | clisp | /path/to/lisp)
#   CANTO_NO_CACHE=1  Disable prebuilt SBCL core cache and run scripts directly
#   CANTO_CACHE_DIR   Override core cache directory (default: ${XDG_CACHE_HOME:-$HOME/.cache}/canto)

_CANTO_RUNNER_DIR="$(cd "$(dirname "${BASH_SOURCE[0]}")" && pwd)"

_canto_entry_for_script() {
    case "$(basename "$1")" in
        canto-stage1.lisp)     echo "stage1" ;;
        canto-stage4.lisp)     echo "stage4" ;;
        canto-stage5.lisp)     echo "stage5" ;;
        canto-synth.lisp)      echo "synth" ;;
        canto-mini.lisp)       echo "mini" ;;
        canto-c-frontend.lisp) echo "c-frontend" ;;
        *)                     echo "" ;;
    esac
}

_canto_ensure_sbcl_core() {
    local sbcl_bin="$1"
    local cache_dir="${CANTO_CACHE_DIR:-${XDG_CACHE_HOME:-$HOME/.cache}/canto}"
    local core="${cache_dir}/canto-core.sbcl"
    local need_build=0

    if [ ! -x "$core" ]; then
        need_build=1
    else
        local f
        for f in "${_CANTO_RUNNER_DIR}"/*.lisp "${_CANTO_RUNNER_DIR}"/vendor/vacietis/ansi-c/*.lisp; do
            if [ -f "$f" ] && [ "$f" -nt "$core" ]; then
                need_build=1
                break
            fi
        done
    fi

    if [ "$need_build" -eq 1 ]; then
        mkdir -p "$cache_dir" 2>/dev/null || return 1
        local tmp_core="${core}.tmp.$$"
        if "$sbcl_bin" --script "${_CANTO_RUNNER_DIR}/canto-build-core.lisp" "$tmp_core" >/dev/null 2>&1 \
           && [ -x "$tmp_core" ]; then
            mv -f "$tmp_core" "$core" 2>/dev/null || { rm -f "$tmp_core"; return 1; }
        else
            rm -f "$tmp_core"
            return 1
        fi
    fi

    printf '%s\n' "$core"
    return 0
}

run_lisp() {
    local script="$1"
    shift

    local sbcl_bin=""
    if [ -n "${CANTO_LISP:-}" ]; then
        case "$CANTO_LISP" in
            *sbcl*) sbcl_bin="$CANTO_LISP" ;;
            *ecl*)  "$CANTO_LISP" --shell "$script" -- "$@"; return $? ;;
            *)      "$CANTO_LISP" "$script" "$@"; return $? ;;
        esac
    elif command -v sbcl >/dev/null 2>&1; then
        sbcl_bin="sbcl"
    elif command -v ecl >/dev/null 2>&1; then
        ecl --shell "$script" -- "$@"
        return $?
    elif command -v clisp >/dev/null 2>&1; then
        clisp "$script" "$@"
        return $?
    else
        echo "canto: no supported Common Lisp runtime (sbcl, ecl, clisp) found." >&2
        return 1
    fi

    if [ "${CANTO_NO_CACHE:-0}" != "1" ]; then
        local entry
        entry="$(_canto_entry_for_script "$script")"
        if [ -n "$entry" ]; then
            local core
            if core="$(_canto_ensure_sbcl_core "$sbcl_bin")"; then
                "$core" "$entry" "$@"
                return $?
            fi
        fi
    fi

    "$sbcl_bin" --script "$script" "$@"
}
