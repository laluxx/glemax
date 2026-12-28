#!/bin/sh
# A click on the mode line's line number shows columns too, even before the window was ever
# resized: its size used to be wrong until then.
set -eu

if [ -z "${DISPLAY:-}" ] || ! command -v xdotool >/dev/null 2>&1; then
    echo "SKIP: mode line mouse integration needs X11 and xdotool"
    exit 0
fi

if { [ "${XDG_SESSION_TYPE:-}" = wayland ] || [ -n "${WAYLAND_DISPLAY:-}" ]; } &&
   [ "${GLFW_PLATFORM:-}" != x11 ]; then
    echo "SKIP: native Wayland windows are not discoverable through xdotool"
    exit 0
fi

root=$(CDPATH= cd -- "$(dirname -- "$0")/.." && pwd)
dir=$(mktemp -d "${TMPDIR:-/tmp}/glemax-mode-line.XXXXXX")
pid=

cleanup() {
    if [ -n "$pid" ] && kill -0 "$pid" 2>/dev/null; then
        kill "$pid" 2>/dev/null || true
        wait "$pid" 2>/dev/null || true
    fi
    rm -rf "$dir"
}
trap cleanup EXIT HUP INT TERM

cat >"$dir/fixture.mon" <<MON
(define (report file text) (with-output-to-file file (lambda () (display text))))
(defun mode-line-mouse-report () (interactive) (report "$dir/report" (if column-number-mode "columns" "lines")))
(global-set-key (kbd "C-c w") 'mode-line-mouse-report)
(report "$dir/ready" "ready")
MON

(cd "$root" && exec ./glemax --load "$dir/fixture.mon") >"$dir/log" 2>&1 &
pid=$!

window=
for _ in $(seq 1 200); do
    window=$(xdotool search --onlyvisible --pid "$pid" 2>/dev/null | head -n 1 || true)
    if [ -n "$window" ] && [ -s "$dir/ready" ]; then break; fi
    if ! kill -0 "$pid" 2>/dev/null; then break; fi
    sleep 0.1
done
if [ -z "$window" ] || [ ! -s "$dir/ready" ]; then
    echo "FAIL: the editor did not start"
    cat "$dir/log"
    exit 1
fi

eval "$(xdotool getwindowgeometry --shell "$window")"
xdotool windowfocus --sync "$window"

# The line number ends the mode line, just above the last line; find its row
# from the bottom up.
y=$((HEIGHT - 20))
while [ "$y" -gt "$((HEIGHT - 110))" ]; do
    xdotool mousemove --window "$window" "$((WIDTH * 93 / 100))" "$y"
    sleep 0.1
    xdotool click 1
    sleep 0.1
    rm -f "$dir/report"
    xdotool key ctrl+c w
    for _ in $(seq 1 30); do
        [ -s "$dir/report" ] && break
        sleep 0.1
    done
    if [ "$(cat "$dir/report" 2>/dev/null)" = columns ]; then
        echo "ok: clicking the line number in the mode line toggles column numbers"
        exit 0
    fi
    y=$((y - 10))
done

echo "FAIL: clicking the line number in the mode line does nothing"
cat "$dir/log"
exit 1
