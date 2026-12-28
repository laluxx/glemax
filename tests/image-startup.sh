#!/bin/sh
# Starting the editor uses the baked image alone: loading the compiler, which
# any difference from what was baked causes, takes seconds.
set -eu

if [ -z "${DISPLAY:-}" ]; then
    echo "SKIP: startup from the image needs a display"
    exit 0
fi

root=$(CDPATH= cd -- "$(dirname -- "$0")/.." && pwd)
if [ ! -f "$root/glemax.img" ] || [ "$root/glemax" -nt "$root/glemax.img" ]; then
    echo "SKIP: no current glemax.img; run make image"
    exit 0
fi
log=$(mktemp "${TMPDIR:-/tmp}/glemax-image.XXXXXX")
trap 'kill "$pid" 2>/dev/null || true; rm -f "$log"' EXIT HUP INT TERM

(cd "$root" && MONAD_LIVE_IMAGE_TRACE=1 GLEMAX_PROFILE_STARTUP=1 \
    exec ./glemax) >"$log" 2>&1 &
pid=$!
for _ in $(seq 1 150); do
    grep -q "first-ui-ready" "$log" && break
    kill -0 "$pid" 2>/dev/null || break
    sleep 0.1
done

if ! grep -q "first-ui-ready" "$log"; then
    echo "FAIL: the editor did not start"
    cat "$log"
    exit 1
fi
if grep "live-image" "$log"; then
    echo "FAIL: startup went past the image"
    exit 1
fi
echo "ok: startup needs nothing but the image"
