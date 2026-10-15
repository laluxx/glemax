#!/bin/sh
set -eu

if [ -z "${DISPLAY:-}" ] || ! command -v xdotool >/dev/null 2>&1 || \
   ! command -v xdpyinfo >/dev/null 2>&1 || \
   ! xdpyinfo -display "$DISPLAY" >/dev/null 2>&1; then
    echo "SKIP: a reachable X11 server, xdotool, and xdpyinfo are required"
    exit 0
fi

root=$(CDPATH= cd -- "$(dirname -- "$0")/.." && pwd)
buffer=$(mktemp "${TMPDIR:-/tmp}/glemax-treesit-delete.XXXXXX.c")
log=$(mktemp "${TMPDIR:-/tmp}/glemax-treesit-delete.XXXXXX.log")
pid=

cleanup() {
    if [ -n "$pid" ] && kill -0 "$pid" 2>/dev/null; then
        kill "$pid" 2>/dev/null || true
        wait "$pid" 2>/dev/null || true
    fi
    rm -f "$buffer" "$log"
}
trap cleanup EXIT INT TERM

printf 'int x = 1;\n' >"$buffer"
(cd "$root" && exec env WAYLAND_DISPLAY= GLFW_PLATFORM=x11 \
    MONAD_CORE=../monadc/core "$root/glemax" \
    --eval "(find-file \"$buffer\")" \
    --eval '(c-mode)' \
    --eval '(set-mark 0)' \
    --eval '(goto-char 4)') >"$log" 2>&1 &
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
    echo "FAIL: Tree-sitter editing window did not appear"
    exit 1
fi

# Exercise region kill and word kill as real key events while C mode's parser
# is dirty, then save only after the frame loop has had a chance to flush it.
xdotool key --window "$window" ctrl+w
xdotool key --window "$window" End
xdotool type --window "$window" word
xdotool key --window "$window" ctrl+BackSpace
xdotool key --window "$window" ctrl+x
xdotool key --window "$window" ctrl+s

for _ in $(seq 1 100); do
    if [ "$(cat "$buffer")" = "x = 1;" ]; then
        echo "ok: C-w and C-backspace edit a Tree-sitter buffer through the GUI"
        exit 0
    fi
    sleep 0.1
done

cat "$log"
printf 'saved buffer contents: '
cat "$buffer"
echo "FAIL: raw deletion keys did not produce the expected saved buffer"
exit 1
