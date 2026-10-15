#!/bin/sh
set -eu

if [ -z "${DISPLAY:-}" ] || ! command -v xdotool >/dev/null 2>&1; then
    echo "SKIP: mouse wheel integration needs X11 and xdotool"
    exit 0
fi

if { [ "${XDG_SESSION_TYPE:-}" = wayland ] || [ -n "${WAYLAND_DISPLAY:-}" ]; } &&
   [ "${GLFW_PLATFORM:-}" != x11 ]; then
    echo "SKIP: native Wayland windows are not discoverable through xdotool"
    exit 0
fi

root=$(CDPATH= cd -- "$(dirname -- "$0")/.." && pwd)
report=/tmp/glemax-mouse-wheel-report
log=$(mktemp "${TMPDIR:-/tmp}/glemax-wheel.XXXXXX")
pid=

cleanup() {
    if [ -n "$pid" ] && kill -0 "$pid" 2>/dev/null; then
        kill "$pid" 2>/dev/null || true
        wait "$pid" 2>/dev/null || true
    fi
    rm -f "$log" "$report.before" "$report.up" "$report.down" \
        "$report.control" "$report.control-meta"
}
trap cleanup EXIT HUP INT TERM
rm -f "$report.before" "$report.up" "$report.down" \
    "$report.control" "$report.control-meta"

(cd "$root" && exec ./glemax --load tests/mouse-wheel-fixture.mon) >"$log" 2>&1 &
pid=$!

primary=
for _ in $(seq 1 200); do
    primary=$(xdotool search --onlyvisible --pid "$pid" 2>/dev/null | head -n 1 || true)
    if [ -n "$primary" ] && [ -f "$report.before" ]; then break; fi
    if ! kill -0 "$pid" 2>/dev/null; then break; fi
    sleep 0.1
done

if [ -z "$primary" ] || [ ! -f "$report.before" ]; then
    echo "FAIL: mouse wheel fixture did not start"
    cat "$log"
    exit 1
fi

eval "$(xdotool getwindowgeometry --shell "$primary")"
xdotool windowfocus --sync "$primary"
xdotool mousemove --window "$primary" "$((WIDTH / 2))" "$((HEIGHT / 2))"

xdotool click 4
xdotool key --window "$primary" F12
for _ in $(seq 1 50); do
    [ -f "$report.up" ] && break
    sleep 0.1
done

xdotool click 5
xdotool key --window "$primary" F12
for _ in $(seq 1 50); do
    [ -f "$report.down" ] && break
    sleep 0.1
done

xdotool keydown ctrl
xdotool click 4
xdotool keyup ctrl
xdotool key --window "$primary" F12
for _ in $(seq 1 50); do
    [ -f "$report.control" ] && break
    sleep 0.1
done

xdotool keydown ctrl
xdotool keydown alt
xdotool click 4
xdotool keyup alt
xdotool keyup ctrl
xdotool key --window "$primary" F12
for _ in $(seq 1 50); do
    [ -f "$report.control-meta" ] && break
    sleep 0.1
done

if [ ! -f "$report.up" ] || [ ! -f "$report.down" ] ||
   [ ! -f "$report.control" ] || [ ! -f "$report.control-meta" ]; then
    echo "FAIL: mouse wheel reports were not written"
    cat "$log"
    exit 1
fi

read before_start before_point before_selected before_scale before_global before_message_empty < "$report.before"
read up_start up_point up_selected up_scale up_global up_message_empty < "$report.up"
read down_start down_point down_selected down_scale down_global down_message_empty < "$report.down"
read control_start control_point control_selected control_scale control_global control_message_empty < "$report.control"
read cm_start cm_point cm_selected cm_scale cm_global cm_message_empty < "$report.control-meta"

if [ "$before_start" -le 0 ] || [ "$up_start" -ge "$before_start" ] ||
   [ "$down_start" -le "$up_start" ] || [ "$before_selected" -ne 1 ] ||
   [ "$up_selected" -ne 1 ] || [ "$down_selected" -ne 1 ]; then
    echo "FAIL: wheel direction or selected-window state was wrong"
    printf 'before: start=%s point=%s selected=%s\n' "$before_start" "$before_point" "$before_selected"
    printf 'up:     start=%s point=%s selected=%s\n' "$up_start" "$up_point" "$up_selected"
    printf 'down:   start=%s point=%s selected=%s\n' "$down_start" "$down_point" "$down_selected"
    cat "$log"
    exit 1
fi

if [ "$control_scale" -ne 1 ] || [ "$control_global" -ne 0 ] ||
   [ "$control_message_empty" -ne 1 ] ||
   [ "$cm_scale" -ne 1 ] || [ "$cm_global" -ne 1 ] ||
   [ "$cm_message_empty" -ne 1 ]; then
    echo "FAIL: modified wheel zoom state or showed transient help in the minibuffer"
    printf 'control: local=%s global=%s message_empty=%s\n' "$control_scale" "$control_global" "$control_message_empty"
    printf 'C-M:     local=%s global=%s message_empty=%s\n' "$cm_scale" "$cm_global" "$cm_message_empty"
    cat "$log"
    exit 1
fi

echo "ok: physical wheel scrolls and C-wheel/C-M-wheel zoom without minibuffer help"
