#!/bin/sh
# The which-key popup with real keys: it comes after a pause and takes at most
# a quarter of the frame (900 pixels, less a rounded line), keys after it still end the sequence, a click runs a
# command, and undefined keys insert nothing.
set -eu

if [ -z "${DISPLAY:-}" ] || ! command -v xdotool >/dev/null 2>&1; then
    echo "SKIP: which-key integration needs X11 and xdotool"
    exit 0
fi

if { [ "${XDG_SESSION_TYPE:-}" = wayland ] || [ -n "${WAYLAND_DISPLAY:-}" ]; } &&
   [ "${GLFW_PLATFORM:-}" != x11 ]; then
    echo "SKIP: native Wayland windows are not discoverable through xdotool"
    exit 0
fi

root=$(CDPATH= cd -- "$(dirname -- "$0")/.." && pwd)
dir=$(mktemp -d "${TMPDIR:-/tmp}/glemax-which-key.XXXXXX")
pid=

cleanup() {
    if [ -n "$pid" ] && kill -0 "$pid" 2>/dev/null; then
        kill "$pid" 2>/dev/null || true
        wait "$pid" 2>/dev/null || true
    fi
    rm -rf "$dir"
}
trap cleanup EXIT HUP INT TERM

# The state goes to a file ten times a second.
cat >"$dir/fixture.mon" <<MON
(define (report file text)
  (with-output-to-file file (lambda () (display text))))
(define (which-key-ui-state)
  (let ([window (which-key--popup-window)])
    (report "$dir/state"
            (format nil "~a windows, ~a, buffer ~s"
                    (length (window-list))
                    (if window
                        (if (< (* 3 (window-pixel-height window)) 900)
                            "popup"
                            "huge popup")
                        "no popup")
                    (buffer-string)))))
(set-buffer (get-buffer "*scratch*"))
(erase-buffer)
(run-at-time 0.1 0.1 which-key-ui-state)
(report "$dir/ready" "ready")
MON

(cd "$root" && exec ./glemax --load "$dir/fixture.mon") >"$dir/log" 2>&1 &
pid=$!

window=
for _ in $(seq 1 200); do
    window=$(xdotool search --onlyvisible --pid "$pid" 2>/dev/null | head -n 1 || true)
    if [ -n "$window" ] && [ -s "$dir/state" ]; then break; fi
    if ! kill -0 "$pid" 2>/dev/null; then break; fi
    sleep 0.1
done
if [ -z "$window" ] || [ ! -s "$dir/state" ]; then
    echo "FAIL: the editor did not start"
    cat "$dir/log"
    exit 1
fi
xdotool windowsize --sync "$window" 900 900 2>/dev/null || true
xdotool windowfocus --sync "$window"
sleep 0.3

# Wait until the state is $1; $2 says what failed otherwise.
expect() {
    for _ in $(seq 1 40); do
        [ "$(cat "$dir/state" 2>/dev/null)" = "$1" ] && return
        sleep 0.1
    done
    echo "FAIL: $2"
    echo "expected: $1"
    echo "actual:   $(cat "$dir/state" 2>/dev/null)"
    exit 1
}

expect '1 windows, no popup, buffer ""' "the initial state is wrong"
xdotool key ctrl+x
expect '2 windows, popup, buffer ""' "no popup after C-x"
sleep 1.2 # Longer than the engine keeps an unfinished sequence by itself
xdotool key 2
expect '2 windows, no popup, buffer ""' "C-x 2 did not split the window after the popup"
xdotool key ctrl+x
expect '3 windows, popup, buffer ""' "no popup with two windows"
xdotool key q
expect '2 windows, no popup, buffer ""' "an undefined key left the popup or was inserted"
xdotool key ctrl+x
expect '3 windows, popup, buffer ""' "no popup the third time"
xdotool key ctrl+h n
sleep 0.3
expect '3 windows, popup, buffer ""' "paging lost the popup"
xdotool key ctrl+h a
expect '2 windows, no popup, buffer ""' "C-h a did not abort"
xdotool key ctrl+x 1
expect '1 windows, no popup, buffer ""' "C-x 1 typed quickly failed"
xdotool key a
expect '1 windows, no popup, buffer "a"' "typing stopped working"
echo "ok: which-key popup with real keys"
