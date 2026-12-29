#!/bin/sh
# Starting must replay the baked image: a difference starts the compiler, which
# takes many seconds.  The window and --batch take different paths.
set -eu

root=$(CDPATH= cd -- "$(dirname -- "$0")/.." && pwd)
bin=${GLEMAX_BIN:-$root/glemax}
log=$(mktemp "${TMPDIR:-/tmp}/glemax-startup.XXXXXX")
form=$(mktemp "${TMPDIR:-/tmp}/glemax-startup.XXXXXX.mon")
trap 'rm -f "$log" "$form"' EXIT INT TERM

check() {
    if grep -q '\[live-image\].*\(differs\|not used\)\|Starting the compiler' "$log"; then
        echo "FAIL: the baked image was not used as it is ($1)"
        head -n 5 "$log"
        exit 1
    fi
}

echo '(display "ready\n")' >"$form"
(cd "$root" && MONAD_LIVE_IMAGE_TRACE=1 "$bin" --batch --load "$form") >"$log" 2>&1
check "--batch"
if [ -n "${DISPLAY:-}" ]; then
    (cd "$root" && env -u WAYLAND_DISPLAY MONAD_LIVE_IMAGE_TRACE=1 \
        timeout 3 "$bin" README.md) >"$log" 2>&1 </dev/null || true
    check "window"
fi
echo "ok: the baked image is replayed as it was recorded"
