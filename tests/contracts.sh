#!/bin/sh
set -eu

root=$(CDPATH= cd -- "$(dirname -- "$0")/.." && pwd)
engine="$root/../obsidian"

grep -Eq 'obs_poll_events\(\);' "$root/main.c"
grep -Eq 'obs_set_editor_enabled\(false\);' "$root/main.c"
grep -Eq 'glemax_render_frames_once\(\)' "$root/minibuf.c"
grep -Eq 'obs_set_editor_enabled\(bool enabled\)' "$engine/window.c"
grep -Eq 'if \(s_editor_enabled\)' "$engine/window.c"
grep -Eq 'obs_editor_enabled\(\)' "$engine/input.c"
grep -Eq 'faceData0\[4\]' "$engine/renderer.h"
grep -Eq 'character_ex\(' "$engine/font.h"
grep -Eq 'fragFaceData0' "$engine/shaders/2D.frag"
grep -Eq 'fragFaceEventData' "$engine/shaders/2D.frag"
grep -Eq 'shader_params' "$root/faces.h"
grep -Eq 'shader_on_delete' "$root/faces.h"
grep -Eq 'shader_delete_event' "$root/buffer.h"
grep -Eq 'record_shader_insert_event' "$root/edit.c"
grep -Eq 'record_shader_delete_event' "$root/edit.c"
grep -Eq 'keymap_owner' "$root/buffer.h"
if grep -Eq 'keymap_free\(buffer->keymap\)' "$root/buffer.c"; then
    echo "buffer_destroy must not free Scheme-owned local keymaps" >&2
    exit 1
fi
grep -Eq 'describe-face' "$root/lisp.c"
grep -Eq 'face-names' "$root/faces.c"
grep -Eq 'C-h C-f' "$root/init.scm"
grep -Eq 'Cwm fjord bank glyphs vext quiz' "$root/minibuf.c"
grep -Eq 'face_completion_description' "$root/minibuf.c"

# Closing a minibuffer after a native frame resize must restore the saved
# window tree onto the frame's current rectangle, not the rectangle captured
# when the minibuffer was entered.
restore_body=$(sed -n '/^void restore_window_configuration(/,/^}/p' "$root/wm.c")
printf '%s\n' "$restore_body" | grep -Eq 'selected_frame->width'
printf '%s\n' "$restore_body" | grep -Eq 'selected_frame->height'

# Face previews need a steady-state shader as well as event hooks; otherwise
# insert/delete example faces are intentionally white in *Completions*.
grep -Eq ':shader 2' "$root/init.scm"
grep -Eq ':shader 3' "$root/init.scm"
grep -Eq 'fragFaceData0.x == 2u' "$engine/shaders/2D.frag"
grep -Eq 'fragFaceData0.x == 3u' "$engine/shaders/2D.frag"

# Nested C-x 2 modelines must resize their nearest horizontal ancestor. The
# recursive child search must therefore happen before the outer-parent check.
modeline_parent_body=$(sed -n '/^static Window\* find_horizontal_split_parent(/,/^}/p' "$root/main.c")
child_search_line=$(printf '%s\n' "$modeline_parent_body" |
    grep -n 'find_horizontal_split_parent(root->left' | cut -d: -f1)
outer_check_line=$(printf '%s\n' "$modeline_parent_body" |
    grep -n 'root->split_type == SPLIT_HORIZONTAL' | cut -d: -f1)
test "$child_search_line" -lt "$outer_check_line"

echo "ok: engine/editor and multi-frame contracts"
