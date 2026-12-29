#!/bin/sh
set -eu

root=$(CDPATH= cd -- "$(dirname -- "$0")/.." && pwd)
cd "$root"
glemax=${GLEMAX_BIN:-$root/glemax}
temporary_directory=$(mktemp -d)
trap 'rm -rf "$temporary_directory"' EXIT HUP INT TERM
gzip -c "$root/tests/fixtures/info-history-b.info" \
    > "$temporary_directory/history-b.info.gz"
modules='lisp/subr.mon lisp/display-line-numbers.mon lisp/cus-start.mon lisp/derived.mon lisp/progmodes/prog-mode.mon lisp/bindings.mon lisp/apropos.mon lisp/minor-mode.mon lisp/minibuffer.mon lisp/dired.mon lisp/diredfl.mon lisp/face-remap.mon lisp/files.mon lisp/find-func.mon lisp/frames.mon lisp/keymap.mon lisp/help.mon lisp/help-fns.mon lisp/live-markers.mon lisp/hl-todo.mon lisp/paren.mon lisp/isearch.mon lisp/timer.mon lisp/savehist.mon lisp/rainbow-delimiters.mon lisp/rainbow-mode.mon lisp/treesit-explorer.mon lisp/vertico.mon lisp/vertico-directory.mon lisp/vertico-flat.mon lisp/vertico-grid.mon lisp/vertico-indexed.mon lisp/vertico-mouse.mon lisp/vertico-reverse.mon lisp/vertico-unobtrusive.mon lisp/which-key.mon lisp/ewm.mon lisp/ert.mon lisp/progmodes/c-mode.mon lisp/progmodes/json-mode.mon lisp/progmodes/monad-mode.mon lisp/progmodes/python-mode.mon lisp/progmodes/rust-mode.mon lisp/progmodes/scheme-mode.mon lisp/progmodes/text-mode.mon lisp/progmodes/zig-mode.mon lisp/info.mon lisp/abbrev.mon lisp/bookmark.mon lisp/buff-menu.mon lisp/global-keys.mon lisp/grep.mon lisp/help-keys.mon lisp/kmacro.mon lisp/misc.mon lisp/paragraphs.mon lisp/rect.mon lisp/register.mon lisp/replace.mon lisp/simple.mon lisp/window.mon lisp/marginalia.mon lisp/nerd-icons.mon lisp/elisp.el lisp/faces.el lisp/button.el lisp/backtrace.el lisp/profiler-native.el lisp/profiler.el lisp/tutorial-look.el lisp/tutorial.el lisp/font-lock.el lisp/org-faces.el lisp/isearch-invisible.el lisp/outline.el lisp/porg.el lisp/rx.el lisp/helpful-lib.el lisp/helpful.el lisp/olivetti.mon'

expected_count=$(printf '%s\n' $modules | wc -w | tr -d ' ')
actual_inventory=$(rg --files lisp -g '*.mon' -g '*.el' | sort)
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

set -- --batch \
    --eval "(begin (Info-find-node \"$temporary_directory/history-b.info.gz\" \"Target\") (let ([buffer (find-file-noselect \"$temporary_directory/history-b.info.gz\")]) (set-buffer buffer) (let ([contents (buffer-substring 0 (buffer-size-current))]) (unless (>= (Info--find-node-position-in-text \"Target\" contents) 0) (error \"gzip Info node was not decoded\")))) (display \"exercised:Info gzip\\n\"))"
set -- "$@" --load "$root/tests/fixtures/module-library-behaviors.mon"

output=$(GLEMAX_MODULE_TIMINGS=1 "$glemax" "$@" 2>&1) || {
    printf '%s\n' "$output" >&2
    exit 1
}
for module in $modules; do
    if ! printf '%s\n' "$output" |
         grep -F "[glemax-module] $root/$module " |
         grep -F ' ok' >/dev/null; then
        printf '%s\n' "$output" >&2
        printf 'all-lisp-modules-monad: missing successful load proof for %s\n' \
            "$module" >&2
        exit 1
    fi
done

external_output=$(cd "$temporary_directory" &&
    GLEMAX_MODULE_TIMINGS=1 "$glemax" --batch \
        --eval '(begin
          (unless (string-contains (find-library-name "files") "lisp/files.mon")
            (error "module library search failed outside project directory"))
          (c-mode)
          (unless (and (commandp c-mode)
                       (eq? (buffer-local-value (quote major-mode)
                                                (current-buffer))
                            (quote c-mode)))
            (error "loaded major mode failed outside project directory"))
          (display "external-cwd-started\n"))' 2>&1) || {
    printf '%s\n' "$external_output" >&2
    printf '%s\n' 'all-lisp-modules-monad: startup failed outside the project directory' >&2
    exit 1
}
case "$external_output" in
    *"external-cwd-started"*) ;;
    *)
        printf '%s\n' "$external_output" >&2
        printf '%s\n' 'all-lisp-modules-monad: batch evaluation did not run outside the project directory' >&2
        exit 1
        ;;
esac
for module in $modules; do
    if ! printf '%s\n' "$external_output" |
         grep -F "[glemax-module] $root/$module " |
         grep -F ' ok' >/dev/null; then
        printf '%s\n' "$external_output" >&2
        printf 'all-lisp-modules-monad: failed to load %s outside the project directory\n' \
            "$module" >&2
        exit 1
    fi
done

for module in lisp/subr.mon lisp/derived.mon lisp/progmodes/prog-mode.mon \
              lisp/progmodes/c-mode.mon lisp/progmodes/json-mode.mon \
              lisp/progmodes/monad-mode.mon lisp/progmodes/python-mode.mon \
              lisp/progmodes/rust-mode.mon lisp/progmodes/scheme-mode.mon \
              lisp/progmodes/zig-mode.mon lisp/minibuffer.mon lisp/frames.mon \
              lisp/files.mon lisp/find-func.mon lisp/keymap.mon lisp/face-remap.mon \
              lisp/info.mon; do
    case "$output" in
        *"exercised:$module"*) ;;
        *)
            printf '%s\n' "$output" >&2
            printf 'all-lisp-modules-monad: missing behavior proof for %s\n' "$module" >&2
            exit 1
            ;;
    esac
done
case "$output" in
    *"exercised:Info gzip"*) ;;
    *) printf '%s\n' 'all-lisp-modules-monad: missing gzip Info behavior proof' >&2; exit 1 ;;
esac
case "$output" in
    *"exercised:lisp/minor-mode.mon"*) ;;
    *) printf '%s\n' 'all-lisp-modules-monad: missing minor-mode registry proof' >&2; exit 1 ;;
esac
printf 'ok: loaded %s Monad lisp modules and checked representative behaviors\n' "$expected_count"
