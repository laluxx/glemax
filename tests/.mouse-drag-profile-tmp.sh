#!/bin/sh
set -eu

root=$(CDPATH= cd -- "$(dirname -- "$0")/.." && pwd)
buffer=$(mktemp "${TMPDIR:-/tmp}/glemax-mouse-drag.XXXXXX.c")
log=$(mktemp "${TMPDIR:-/tmp}/glemax-mouse-drag.XXXXXX.log")
trace=/tmp/glemax-mouse-drag-before.trace
pid=

cleanup() {
    if [ -n "$pid" ] && kill -0 "$pid" 2>/dev/null; then
        kill "$pid" 2>/dev/null || true
        wait "$pid" 2>/dev/null || true
    fi
    rm -f "$buffer" "$log"
}
trap cleanup EXIT INT TERM

printf 'int main(void) {\n' >"$buffer"
i=0
while [ "$i" -lt 100 ]; do
    printf '    int value_%s = %s;\n' "$i" "$i" >>"$buffer"
    i=$((i + 1))
done
printf '    return 0;\n}\n' >>"$buffer"

(cd "$root" && exec env -u WAYLAND_DISPLAY -u WAYLAND_SOCKET \
    DISPLAY=:0 XAUTHORITY="$HOME/.Xauthority" GLFW_PLATFORM=x11 \
    MONAD_CORE=../monadc/core "$root/glemax" --profile="$trace" \
    --eval "(find-file \"$buffer\")") >"$log" 2>&1 &
pid=$!

window=
for _ in $(seq 1 150); do
    window=$(xdotool search --onlyvisible --pid "$pid" --name Glemax \
        2>/dev/null || true)
    if [ -n "$window" ]; then
        break
    fi
    if ! kill -0 "$pid" 2>/dev/null; then
        break
    fi
    sleep 0.1
done
if [ -z "$window" ]; then
    cat "$log"
    echo "FAIL: Glemax window did not appear"
    exit 1
fi

xdotool mousemove --window "$window" 120 120
sleep 0.2
xdotool mousedown 1
i=1
while [ "$i" -le 240 ]; do
    x=$((120 + i * 780 / 240))
    y=$((120 + i * 500 / 240))
    xdotool mousemove --sync --window "$window" "$x" "$y"
    sleep 0.01
    i=$((i + 1))
done
xdotool mouseup 1
sleep 0.2
xdotool key --window "$window" ctrl+x ctrl+c
wait "$pid"
pid=
cat "$trace"
