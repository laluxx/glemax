#!/bin/sh
set -eu

if [ -z "${DISPLAY:-}" ] && [ -z "${WAYLAND_DISPLAY:-}" ]; then
    echo "SKIP: no display"
    exit 0
fi

root=$(CDPATH= cd -- "$(dirname -- "$0")/.." && pwd)
"$root/glemax" \
    --eval '(define gui-backtrace-failure (lambda ([required : Int] -> Int) required))' \
    --eval '(set-procedure-property! gui-backtrace-failure '\''interactive-spec "")' \
    --eval '(keymap-global-set "C-c e" gui-backtrace-failure)' \
    --eval '(keychord-process-key "C-c e")' \
    --eval '(unless (equal? (buffer-name (window-buffer (selected-window))) "*Backtrace*") (error "Backtrace window not selected"))' \
    --eval '(unless (string-contains (buffer-local-value '\''header-line-format (current-buffer)) "n/p frame") (error "Backtrace modeline hints missing"))' \
    --eval '(unless (not (string-contains (buffer-substring 0 (buffer-size)) "n/p frames")) (error "Backtrace report still contains the key footer"))' \
    --eval '(kill-emacs)'

echo "ok: GUI debugger selects Backtrace and displays key hints in its modeline"
