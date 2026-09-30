#!/bin/sh
set -eu

if [ -z "${DISPLAY:-}" ] && [ -z "${WAYLAND_DISPLAY:-}" ]; then
    echo "SKIP: no display"
    exit 0
fi

root=$(CDPATH= cd -- "$(dirname -- "$0")/.." && pwd)
log=$(mktemp "${TMPDIR:-/tmp}/glemax-gui.XXXXXX")
pid=

cleanup() {
    if [ -n "$pid" ] && kill -0 "$pid" 2>/dev/null; then
        kill "$pid" 2>/dev/null || true
        wait "$pid" 2>/dev/null || true
    fi
    rm -f "$log"
}
trap cleanup EXIT INT TERM

# This does not need window-manager introspection and works on both X11 and
# Wayland.  It exercises the native-window lifecycle, including the
# command-buffer ownership path used when a frame is deleted.
if ! timeout 20s "$root/glemax" --eval '(make-frame)' --eval '(kill-emacs)' >"$log" 2>&1; then
    echo "FAIL: creating and destroying a second native frame failed"
    cat "$log"
    exit 1
fi
if grep -Eq 'Segmentation fault|VUID-vkQueueSubmit-pCommandBuffers|VUID-vkFreeCommandBuffers' "$log"; then
    echo "FAIL: multi-frame lifecycle emitted a native resource error"
    cat "$log"
    exit 1
fi

# xdotool can only inspect X11 windows.  On a Wayland session GLFW may use
# the native Wayland backend even when DISPLAY is also exported, so treating
# an empty xdotool result as an application failure would make this test
# report a false negative.
if { [ "${XDG_SESSION_TYPE:-}" = wayland ] || [ -n "${WAYLAND_DISPLAY:-}" ]; } &&
   [ "${GLFW_PLATFORM:-}" != x11 ]; then
    echo "SKIP: native Wayland windows are not discoverable through xdotool"
    exit 0
fi

(cd "$root" && exec ./glemax >"$log" 2>&1) &
pid=$!

primary=
for _ in $(seq 1 150); do
    primary=$(xdotool search --name 'Glemax' 2>/dev/null | head -n 1 || true)
    if [ -n "$primary" ]; then break; fi
    sleep 0.1
done

if [ -z "$primary" ]; then
    echo "FAIL: Glemax did not create its primary window"
    cat "$log"
    exit 1
fi

xdotool key --window "$primary" ctrl+x
xdotool key --window "$primary" 5
xdotool key --window "$primary" 2

for _ in $(seq 1 100); do
    count=$(xdotool search --name 'Glemax' 2>/dev/null | wc -l)
    if [ "$count" -ge 2 ]; then
        echo "ok: C-x 5 2 created a second native frame"
        exit 0
    fi
    sleep 0.1
done

echo "FAIL: C-x 5 2 did not create a second native frame"
cat "$log"
exit 1
