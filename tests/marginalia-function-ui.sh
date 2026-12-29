#!/bin/sh
set -eu

root=$(CDPATH= cd -- "$(dirname -- "$0")/.." && pwd)
bin=${GLEMAX_BIN:-$root/glemax}
if [ -z "${DISPLAY:-}" ]; then
    echo "SKIP: XWayland/X11 DISPLAY is unavailable"
    exit 0
fi
if ! command -v xdotool >/dev/null 2>&1; then
    echo "SKIP: xdotool is unavailable"
    exit 0
fi

mkdir -p "$root/build/test"
rm -f "$root/build/test/marginalia-ui-functions-pass" "$root/build/test/marginalia-ui-ready"
log=$(mktemp "${TMPDIR:-/tmp}/glemax-marginalia-function-ui.XXXXXX")
pid=
cleanup() {
    if [ -n "$pid" ] && kill -0 "$pid" 2>/dev/null; then
        kill "$pid" 2>/dev/null || true
        wait "$pid" 2>/dev/null || true
    fi
    rm -f "$log"
}
trap cleanup EXIT INT TERM

(cd "$root" && env -u WAYLAND_DISPLAY "$bin" \
    --load tests/marginalia-ui-hook.mon) >"$log" 2>&1 &
pid=$!

window=
for _ in $(seq 1 150); do
    window=$(xdotool search --pid "$pid" --name 'Glemax' 2>/dev/null |
        head -n 1 || true)
    [ -n "$window" ] && break
    sleep 0.1
done
if [ -z "$window" ]; then
    echo "FAIL: Glemax XWayland window did not appear"
    cat "$log"
    exit 1
fi

if command -v wmctrl >/dev/null 2>&1; then
    wmctrl -ia "$window"
fi
xdotool windowfocus --sync "$window"
for _ in $(seq 1 600); do
    [ -f "$root/build/test/marginalia-ui-ready" ] && break
    sleep 0.1
done
sleep 1
xdotool key --clearmodifiers ctrl+h
xdotool key --clearmodifiers f
sleep 0.3
# Replace the text that the setup hook of the C-h v test inserts.
xdotool key --clearmodifiers ctrl+a ctrl+k
xdotool type --delay 20 marginalia-ui-
sleep 0.5
xdotool key --clearmodifiers ctrl+c w

for _ in $(seq 1 100); do
    [ -f "$root/build/test/marginalia-ui-functions-pass" ] && break
    sleep 0.1
done
if ! grep -q '^ok: C-h f shows typed functions only with Marginalia faces$' \
    "$root/build/test/marginalia-ui-functions-pass" 2>/dev/null; then
    echo "FAIL: C-h f function candidates, arrow types, or Marginalia faces were not verified"
    cat "$log"
    exit 1
fi

cat "$root/build/test/marginalia-ui-functions-pass"
