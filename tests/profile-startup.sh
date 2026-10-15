#!/bin/sh
set -eu

root=$(CDPATH= cd -- "$(dirname -- "$0")/.." && pwd)
tmp=$(mktemp -d "${TMPDIR:-/tmp}/glemax-profile-startup.XXXXXX")
trap 'rm -rf "$tmp"' EXIT HUP INT TERM

help=$("$root/glemax" --help)
printf '%s\n' "$help" | grep -F -- '--profile[=FILE]' >/dev/null

(
    cd "$tmp"
    env -u GLEMAX_TRACE -u GLEMAX_TRACE_FILE \
        "$root/glemax" --profile --batch --eval '(display "profile-startup-ok\n")'
)

report="$tmp/glemax-profile.trace"
test -s "$report"
grep -E '^session: wall_ms=[0-9].*user_ms=[0-9].*system_ms=[0-9].*peak_rss_kib=[0-9]' \
    "$report" >/dev/null
grep -E '^preload_lisp[[:space:]]+[0-9]' "$report" >/dev/null
grep -F -- '-- sampled Monad closure call stacks --' "$report" >/dev/null
grep -F -- '-- Monad arena allocation bytes by call stack --' "$report" >/dev/null
grep -E '^allocated_bytes: [0-9]+' "$report" >/dev/null

echo "ok: --profile samples startup CPU/Monad arena allocations and saves session timing/RSS"
