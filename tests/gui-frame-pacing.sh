#!/bin/sh
set -eu

root=$(CDPATH= cd -- "$(dirname -- "$0")/.." && pwd)
engine=$(CDPATH= cd -- "$root/../obsidian" && pwd)

fail() { echo "FAIL: $1" >&2; exit 1; }

# The editor and the minibuffer share one loop.
grep -q 'event_loop_step()' "$root/src/main.c" || fail "the main loop has its own event handling"
grep -q 'event_loop_step()' "$root/src/minibuf.c" || fail "the minibuffer has its own event handling"
[ "$(grep -l 'obs_poll_events' "$root"/src/*.c)" = "$root/src/event_loop.c" ] ||
    fail "events are handled outside event_loop.c"

# It sleeps, and draws at the rate of the display; frames follow each other
# without a pause only to measure how fast that is.
grep -q 'obs_wait_events_timeout' "$root/src/event_loop.c" || fail "the loop never sleeps"
grep -q 'obs_display_refresh_rate' "$root/src/event_loop.c" || fail "the display's rate is ignored"
grep -q 'GLEMAX_CONTINUOUS_REDRAW' "$root/src/event_loop.c" || fail "throughput cannot be measured"
grep -q 'GLEMAX_MAX_FPS' "$root/src/render_scheduler.c"
if grep -Eq '1\.0[[:space:]]*/[[:space:]]*60\.0|60-Hz' "$root/src/main.c" "$root/src/event_loop.c"; then
    fail "a fixed 60-Hz ceiling is back"
fi

# Every window event must be noticed, or its effect would not be shown.
for event in char key mouse_button cursor_position scroll window_resize window_focus window_close window_pos drop; do
    awk -v name="internal_${event}_callback(" 'index($0, "void " name) == 1 {inside = 1}
        inside && /obs_note_event\(\)/ {found = 1}
        inside && /^}/ {exit}
        END {exit !found}' "$engine/src/platform/input.c" || fail "$event events are not noticed"
done

echo "ok: one event loop that draws when something changed"
