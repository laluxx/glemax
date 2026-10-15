#!/bin/sh
set -eu

root=$(CDPATH= cd -- "$(dirname -- "$0")/.." && pwd)
output=$("$root/glemax" --batch \
  --eval '(primitive-load "init.mon")' \
  --load "$root/tests/show-paren-dired-timer.mon")
printf '%s\n' "$output"
printf '%s\n' "$output" | grep -Fq 'ok: delayed Show Paren updates return safely while Dired is active'
