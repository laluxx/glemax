#!/bin/sh
set -eu

if [ -z "${DISPLAY:-}" ] || ! command -v xdotool >/dev/null 2>&1; then
    echo "SKIP: terminal interrupt test needs X11 and xdotool"
    exit 0
fi

root=$(CDPATH= cd -- "$(dirname -- "$0")/.." && pwd)
log=$(mktemp "${TMPDIR:-/tmp}/glemax-terminal-interrupt.XXXXXX")
trace=$(mktemp "${TMPDIR:-/tmp}/glemax-terminal-interrupt-trace.XXXXXX")
launcher_pid=
app_pid=
cleanup() {
    if [ -n "$app_pid" ] && kill -0 "$app_pid" 2>/dev/null; then
        kill -TERM "$app_pid" 2>/dev/null || true
    fi
    if [ -n "$launcher_pid" ] && kill -0 "$launcher_pid" 2>/dev/null; then
        kill -TERM "$launcher_pid" 2>/dev/null || true
        wait "$launcher_pid" 2>/dev/null || true
    fi
    rm -f "$log" "$trace"
}
trap cleanup EXIT HUP INT TERM

(
    cd "$root"
    timeout --signal=TERM 30s env -u WAYLAND_DISPLAY GLEMAX_TRACE=1 \
        GLEMAX_TRACE_FILE="$trace" ./glemax
) >"$log" 2>&1 &
launcher_pid=$!

window=
for _ in $(seq 1 200); do
    window=$(xdotool search --pid "$launcher_pid" --name 'Glemax' 2>/dev/null |
        head -n 1 || true)
    if [ -n "$window" ]; then
        break
    fi
    if ! kill -0 "$launcher_pid" 2>/dev/null; then
        break
    fi
    sleep 0.1
done
if [ -z "$window" ]; then
    echo "FAIL: Glemax did not create its test window"
    cat "$log"
    exit 1
fi

app_pid=$(xdotool getwindowpid "$window")
kill -INT "$app_pid"
if ! wait "$launcher_pid"; then
    echo "FAIL: Glemax did not complete normal shutdown after terminal SIGINT"
    cat "$log"
    exit 1
fi
launcher_pid=
app_pid=
if [ ! -s "$trace" ]; then
    echo "FAIL: SIGINT skipped normal shutdown and trace reporting"
    cat "$log"
    exit 1
fi

echo "Terminal interrupt: SIGINT exits the GUI through normal cleanup"
