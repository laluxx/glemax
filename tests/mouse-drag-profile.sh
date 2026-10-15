#!/bin/sh
set -eu

if [ -z "${DISPLAY:-}" ] || ! command -v xdotool >/dev/null 2>&1; then
    echo "SKIP: mouse drag profile needs X11 and xdotool"
    exit 0
fi

root=$(CDPATH= cd -- "$(dirname -- "$0")/.." && pwd)
report=/tmp/glemax-mouse-drag-report
log=$(mktemp "${TMPDIR:-/tmp}/glemax-mouse-drag.XXXXXX")
pid=
cleanup() {
    if [ -n "${app_pid:-}" ] && kill -0 "$app_pid" 2>/dev/null; then
        kill "$app_pid" 2>/dev/null || true
    fi
    if [ -n "$pid" ] && kill -0 "$pid" 2>/dev/null; then
        kill "$pid" 2>/dev/null || true
        wait "$pid" 2>/dev/null || true
    fi
    rm -f "$log" "$report.before"
}
trap cleanup EXIT HUP INT TERM
rm -f "$report.before"

(cd "$root" && env -u WAYLAND_DISPLAY GLEMAX_PROFILE_MOUSE_DRAG=1 \
    ./glemax --load tests/mouse-drag-fixture.mon) >"$log" 2>&1 &
pid=$!

primary=
for _ in $(seq 1 200); do
    primary=$(xdotool search --pid "$pid" 2>/dev/null |
        head -n 1 || true)
    if [ -n "$primary" ] && [ -f "$report.before" ]; then
        break
    fi
    if ! kill -0 "$pid" 2>/dev/null; then
        break
    fi
    sleep 0.1
done
if [ -z "$primary" ] || [ ! -f "$report.before" ]; then
    echo "FAIL: mouse drag fixture did not start"
    cat "$log"
    exit 1
fi

app_pid=$(xdotool getwindowpid "$primary")
sleep 1
eval "$(xdotool getwindowgeometry --shell "$primary")"
xdotool windowfocus --sync "$primary"
start_x=100
start_y=100
end_x=$((WIDTH * 3 / 4))
end_y=$((HEIGHT * 3 / 4))
xdotool mousemove --window "$primary" "$start_x" "$start_y"
xdotool mousedown 1
for step in $(seq 1 120); do
    x=$((start_x + (end_x - start_x) * step / 120))
    y=$((start_y + (end_y - start_y) * step / 120))
    xdotool mousemove --sync --window "$primary" "$x" "$y"
    sleep 0.005
done
xdotool mouseup 1

for _ in $(seq 1 50); do
    grep -q 'mouse-drag result' "$log" && break
    sleep 0.1
done
if ! grep -q 'mouse-drag result' "$log"; then
    echo "FAIL: drag did not produce a report"
    cat "$log"
    exit 1
fi
profile=$(grep 'mouse-drag callbacks=' "$log" || true)
set -- $profile
callbacks=${2#callbacks=}
if [ -z "$callbacks" ] || [ "$callbacks" -lt 50 ]; then
    echo "FAIL: drag delivered only ${callbacks:-0} profiled motion callbacks"
    cat "$log"
    exit 1
fi

read before_point before_mark before_active < "$report.before" || true
set -- $(grep 'mouse-drag result' "$log")
after_point=${3#point=}
after_mark=${4#mark=}
after_active=${5#active=}
if [ "$after_point" -eq "$before_point" ] ||
   [ "$after_mark" -eq "$before_mark" ] || [ "$after_active" -ne 1 ]; then
    echo "FAIL: drag did not extend an active region"
    printf 'before: point=%s mark=%s active=%s\n' \
        "$before_point" "$before_mark" "$before_active"
    printf 'after:  point=%s mark=%s active=%s\n' \
        "$after_point" "$after_mark" "$after_active"
    cat "$log"
    exit 1
fi

printf 'drag selection: point %s -> %s; mark %s -> %s; active=%s\n' \
    "$before_point" "$after_point" "$before_mark" "$after_mark" "$after_active"
grep 'mouse-drag' "$log" || true
rss_hwm_kb=$(awk '$1 == "VmHWM:" { print $2 }' "/proc/$app_pid/status")
app_comm=$(cat "/proc/$app_pid/comm")
app_cgroup=$(awk -F: '$1 == "0" { print $3 }' "/proc/$app_pid/cgroup")
app_pss_kb=$(awk '$1 == "Pss:" { print $2 }' \
    "/proc/$app_pid/smaps_rollup")
printf 'profiled process: pid=%s comm=%s peak-rss=%s KiB\n' \
    "$app_pid" "$app_comm" "$rss_hwm_kb"
printf 'profiled process proportional resident set: %s KiB\n' "$app_pss_kb"
if [ -r "/sys/fs/cgroup$app_cgroup/memory.max" ]; then
    printf 'profiled cgroup: path=%s memory.max=%s memory.current=%s memory.peak=%s\n' \
        "$app_cgroup" \
        "$(cat "/sys/fs/cgroup$app_cgroup/memory.max")" \
        "$(cat "/sys/fs/cgroup$app_cgroup/memory.current")" \
        "$(cat "/sys/fs/cgroup$app_cgroup/memory.peak")"
fi
