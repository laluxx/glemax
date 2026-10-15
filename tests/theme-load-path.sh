#!/bin/sh
set -eu

root=$(CDPATH= cd -- "$(dirname -- "$0")/.." && pwd)
bin=$(realpath "${GLEMAX_BIN:-$root/glemax}")
tmp=$(mktemp -d "${TMPDIR:-/tmp}/glemax-theme-load-path.XXXXXX")
trap 'rm -rf "$tmp"' EXIT HUP INT TERM

mkdir -p "$tmp/.glemax/themes"
cp "$root/tests/fixtures/user-path-theme.mon" "$tmp/.glemax/themes/"

if output=$(HOME="$tmp" FONTCONFIG_FILE=/etc/fonts/fonts.conf "$bin" --batch \
    --eval "(unless (load-theme 'glemax-test-user-path) (error \"configured user theme was not loaded\"))" \
    --eval "(unless (and (string=? (face-foreground 'default) \"#123456\") (string=? (face-background 'default) \"#654321\")) (error \"configured user theme faces were not applied\"))" \
    --eval '(display "ok: headless theme loading searches the configured theme path\n")' 2>&1); then
    :
else
    status=$?
    printf '%s\n' "$output" >&2
    exit "$status"
fi
printf '%s\n' "$output" | grep -F 'ok: headless theme loading searches the configured theme path'
