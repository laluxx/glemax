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
rm -f "$root/build/test/marginalia-ui-pass"
log=$(mktemp "${TMPDIR:-/tmp}/glemax-marginalia-ui.XXXXXX")
pid=
cleanup() {
    if [ -n "$pid" ] && kill -0 "$pid" 2>/dev/null; then
        kill "$pid" 2>/dev/null || true
        wait "$pid" 2>/dev/null || true
    fi
    rm -f "$log"
}
trap cleanup EXIT INT TERM

# On Wayland, force GLFW's X11 backend so xdotool can exercise the real
# minibuffer and completion window through XWayland.
(cd "$root" && env -u WAYLAND_DISPLAY GLEMAX_PROFILE_COMPLETION_RENDER=1 "$bin" \
    --load tests/marginalia-ui-hook.mon --funcall describe-variable) >"$log" 2>&1 &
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

for _ in $(seq 1 400); do
    [ -f "$root/build/test/marginalia-ui-pass" ] && break
    sleep 0.1
done
if ! grep -q '^ok: broad C-h v row and Marginalia face spans$' \
    "$root/build/test/marginalia-ui-pass" 2>/dev/null; then
    echo "FAIL: C-h v broad completion row/faces were not verified"
    cat "$log"
    exit 1
fi

cat "$root/build/test/marginalia-ui-pass"
grep -E 'C-h v profile|vertico-render|completion render' "$log" || true
