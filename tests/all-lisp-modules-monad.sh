#!/bin/sh
set -eu

root=$(CDPATH= cd -- "$(dirname -- "$0")/.." && pwd)
cd "$root"
glemax=${GLEMAX_BIN:-$root/glemax}
modules='lisp/subr.mon lisp/derived.mon lisp/progmodes/prog-mode.mon lisp/backtrace.mon lisp/apropos.mon lisp/minor-mode.mon lisp/minibuffer.mon lisp/dired.mon lisp/diredfl.mon lisp/face-remap.mon lisp/files.mon lisp/find-func.mon lisp/frames.mon lisp/keymap.mon lisp/help.mon lisp/help-fns.mon lisp/live-markers.mon lisp/hl-todo.mon lisp/paren.mon lisp/profiler.mon lisp/isearch.mon lisp/timer.mon lisp/savehist.mon lisp/rainbow-delimiters.mon lisp/rainbow-mode.mon lisp/treesit-explorer.mon lisp/which-key.mon lisp/ert.mon lisp/progmodes/c-mode.mon lisp/progmodes/json-mode.mon lisp/progmodes/monad-mode.mon lisp/progmodes/python-mode.mon lisp/progmodes/rust-mode.mon lisp/progmodes/scheme-mode.mon lisp/progmodes/zig-mode.mon'

expected_count=$(printf '%s\n' $modules | wc -w | tr -d ' ')
actual_inventory=$(rg --files lisp -g '*.mon' | sort)
expected_inventory=$(printf '%s\n' $modules | sort)
actual_count=$(printf '%s\n' "$actual_inventory" | wc -l | tr -d ' ')
if [ "$actual_count" -ne "$expected_count" ] ||
   [ "$actual_inventory" != "$expected_inventory" ]; then
    printf 'all-lisp-modules-monad: expected %s explicit module sources, found %s\n' \
        "$expected_count" "$actual_count" >&2
    printf '%s\n' "$actual_inventory" >&2
    exit 1
fi

if rg -n 'False[0-9A-Fa-f]' "$root/lisp"; then
    printf '%s\n' 'all-lisp-modules-monad: malformed migrated literal found' >&2
    exit 1
fi

set -- --batch
for module in $modules; do
    if [ "$module" = "lisp/subr.mon" ]; then
        set -- "$@" --eval "(display \"loaded:$module\\n\")"
    else
        set -- "$@" \
            --eval "(begin (primitive-load \"$root/$module\") (display \"loaded:$module\\n\"))"
    fi
done
set -- "$@" --load "$root/tests/fixtures/module-library-behaviors.mon"

output=$("$glemax" "$@" 2>&1) || {
    printf '%s\n' "$output" >&2
    exit 1
}
for module in $modules; do
    case "$output" in
        *"loaded:$module"*) ;;
        *) printf 'all-lisp-modules-monad: missing load proof for %s\n' "$module" >&2; exit 1 ;;
    esac
done
for module in lisp/subr.mon lisp/derived.mon lisp/progmodes/prog-mode.mon \
              lisp/progmodes/c-mode.mon lisp/progmodes/json-mode.mon \
              lisp/progmodes/monad-mode.mon lisp/progmodes/python-mode.mon \
              lisp/progmodes/rust-mode.mon lisp/progmodes/scheme-mode.mon \
              lisp/progmodes/zig-mode.mon lisp/minibuffer.mon lisp/frames.mon \
              lisp/files.mon lisp/find-func.mon lisp/keymap.mon lisp/face-remap.mon; do
    case "$output" in
        *"exercised:$module"*) ;;
        *) printf 'all-lisp-modules-monad: missing behavior proof for %s\n' "$module" >&2; exit 1 ;;
    esac
done
case "$output" in
    *"exercised:lisp/minor-mode.mon"*) ;;
    *) printf '%s\n' 'all-lisp-modules-monad: missing minor-mode registry proof' >&2; exit 1 ;;
esac
printf 'ok: loaded %s Monad lisp modules and checked representative behaviors\n' "$expected_count"
