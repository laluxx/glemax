#!/bin/sh
set -eu

root=$(CDPATH= cd -- "$(dirname -- "$0")/.." && pwd)
engine="$root/../obsidian"

grep -Eq 'obs_poll_events\(\);' "$root/src/main.c"
grep -Eq 'obs_set_editor_enabled\(false\);' "$root/src/main.c"
grep -Eq 'glemax_render_frames_once\(\)' "$root/src/minibuf.c"
grep -Eq 'obs_set_editor_enabled\(bool enabled\)' "$engine/src/platform/window.c"
grep -Eq 'if \(s_editor_enabled\)' "$engine/src/platform/window.c"
grep -Eq 'obs_editor_enabled\(\)' "$engine/src/platform/input.c"
grep -Eq 'faceData0\[4\]' "$engine/src/graphics/renderer.h"
grep -Eq 'character_ex\(' "$engine/src/graphics/font.h"
grep -Eq 'fragFaceData0' "$engine/shaders/2D.frag"
grep -Eq 'fragFaceEventData' "$engine/shaders/2D.frag"
grep -Eq 'shader_params' "$root/src/faces.h"
grep -Eq 'shader_on_delete' "$root/src/faces.h"
grep -Eq 'shader_delete_event' "$root/src/buffer.h"
grep -Eq 'record_shader_insert_event' "$root/src/buffer_edit.c"
grep -Eq 'record_shader_delete_event' "$root/src/buffer_edit.c"
grep -Eq 'has_newline' "$root/src/buffer.h"
deleted_event_body=$(sed -n '/^static float draw_deleted_shader_event(/,/^}/p' "$root/src/buffer.c")
printf '%s\n' "$deleted_event_body" | grep -Eq '!face->shader_on_delete'
grep -Eq 'deletion_layout_offset' "$root/src/buffer.c"
grep -Eq 'modeline_frame_tick' "$root/src/main.c"
grep -Eq 'ModeLineSpan' "$root/src/modeline.h"
grep -Eq 'FACE_SUCCESS' "$root/src/modeline.c"
grep -Eq 'FACE_WARNING' "$root/src/modeline.c"
grep -Eq 'FACE_ERROR' "$root/src/modeline.c"
grep -q 'define mode-line-format' "$root/lisp/bindings.mon"
if grep -Eq 'mode-line-fps|:shader 4' "$root/init.mon"; then
    echo "FPS must use the existing success/warning/error faces" >&2
    exit 1
fi
grep -Eq 'ENGINE_LIB' "$root/Makefile"
grep -Eq '\$\(ENGINE_LIB\)' "$root/Makefile"
grep -Eq 'keymap_owner' "$root/src/buffer.h"
if grep -Eq 'keymap_free\(buffer->keymap\)' "$root/src/buffer.c"; then
    echo "buffer_destroy must not free Scheme-owned local keymaps" >&2
    exit 1
fi
grep -Eq 'describe-face' "$root/src/lisp.c"
grep -Eq 'describe-variable' "$root/src/lisp.c"
grep -Eq 'describe-function' "$root/src/lisp.c"
grep -Eq 'face-names' "$root/src/faces.c"
grep -Eq 'C-h c' "$root/init.mon"
grep -Eq 'C-h C-f' "$root/init.mon"
grep -Eq 'C-h v' "$root/init.mon"
grep -Eq 'C-h f' "$root/init.mon"
grep -Eq 'C-x C-=' "$root/init.mon"
grep -Eq 'C-x C--' "$root/init.mon"
grep -Eq 'C-x C-0' "$root/init.mon"
grep -Eq 'mouse-wheel-text-scale' "$root/init.mon"
grep -Eq 'mouse-wheel-global-text-scale' "$root/init.mon"
grep -Eq 'KEY_LEFT_ALT' "$root/src/main.c"
grep -Eq 'get_buffer_face_font' "$root/src/buffer.c"
grep -Eq 'Font \*font = get_buffer_face_font\(buffer, default_face\)' "$root/src/wm.c"
grep -Eq 'Font \*modeline_font = get_face_font\(default_face\)' "$root/src/wm.c"
grep -Eq 'float column_width = space \? space->ax' "$root/src/wm.c"
grep -Eq 'text-scale-wheel-amount' "$root/src/faces.c"
grep -Eq '"ts"' "$root/src/modeline.c"
grep -Eq 'lisp_c_define_gsubr\("select-window"' "$root/src/lisp.c"
grep -Eq 'log_to_messages' "$root/src/minibuf.c"
grep -Eq 'Cwm fjord bank glyphs vext quiz' "$root/src/minibuf.c"
grep -Eq 'face_completion_description' "$root/src/minibuf.c"
grep -Eq 'MINIBUFFER_COMPLETION_VARIABLE_MARGINALIA' "$root/src/lisp.c"
grep -Eq 'completion_display == MINIBUFFER_COMPLETION_VARIABLE_MARGINALIA' "$root/src/minibuf.c"
grep -Eq 'MINIBUFFER_COMPLETION_FACE_PREVIEW' "$root/src/minibuf.c"
grep -Fq 'variable_completion_description(items[item_idx].str' "$root/src/minibuf.c"
grep -Eq 'completion_display = display;' "$root/src/minibuf.c"
grep -Eq 'completion_display = previous_display;' "$root/src/minibuf.c"
grep -Eq 'style->documentation_face' "$root/src/minibuf.c"
grep -Eq 'style->value_face' "$root/src/minibuf.c"
grep -Fq 'completion_face_id_or("marginalia-type",' "$root/src/minibuf.c"
grep -Fq 'FACE_FONT_LOCK_TYPE' "$root/src/minibuf.c"
grep -Fq '"marginalia-documentation", FACE_FONT_LOCK_DOC' "$root/src/minibuf.c"
completion_display_body=$(sed -n '/^static void display_completions(/,/^}/p' "$root/src/minibuf.c")
if printf '%s\n' "$completion_display_body" |
   grep -Eq 'VARIABLE_COMPLETION_DESCRIPTION_LIMIT|count <= .*DESCRIPTION|input && \*input'; then
    echo "broad C-h v completion must retain marginalia" >&2
    exit 1
fi
grep -Eq 'strcmp\(variables.names\[i\], variables.names\[i - 1\]\)' "$root/src/lisp.c"
if grep -A12 -B2 -F 'static void variable_names_add' "$root/src/lisp.c" | grep -F 'strcmp(variables->names'; then
    echo "variable completion candidate insertion must not deduplicate quadratically" >&2
    exit 1
fi
grep -Eq 'update_window_scroll\(completions_window\)' "$root/src/minibuf.c"
grep -Eq 'fit-window-to-buffer' "$root/lisp/which-key.mon"
grep -Eq 'which-key--window' "$root/lisp/which-key.mon"
grep -Eq 'which-key-command' "$root/src/lisp.c"
grep -Eq 'setq truncate-lines (True|t)' "$root/lisp/which-key.mon"
grep -Eq 'textprop_copy_range' "$root/src/textprop.c"
grep -Eq 'textprop_apply_spans' "$root/src/textprop.c"
grep -Eq 'cursor_in_non_selected' "$root/src/buffer.c"
grep -Eq 'wrap_cache_visual_line_at\(buffer, new_point\)' "$root/src/wm.c"
grep -Eq 'wrap_cache_line_start_at\(buffer, target_visual_line\)' "$root/src/buffer.c"
grep -Eq 'cursor_in_view' "$root/src/buffer.c"
grep -Eq 'cursor_y \+ cursor_height >= window_bottom' "$root/src/buffer.c"
grep -Eq 'renderer2D_set_clip_rect' "$root/src/buffer.c"
grep -Eq 'clipRect' "$engine/src/graphics/renderer.h"
grep -Eq 'extern Vertex2D \*vertices2D' "$engine/src/graphics/renderer.h"
grep -Eq 'renderer2D_reserve\(uint32_t additional_vertices\)' "$engine/src/graphics/renderer.h"
renderer_upload_body=$(sed -n '/^void renderer2D_upload(/,/^}/p' "$engine/src/graphics/renderer.c")
if printf '%s\n' "$renderer_upload_body" | grep -Eq 'memcpy|vkCmdCopyBuffer'; then
    echo "2D renderer must not copy the prepared frame payload during upload" >&2
    exit 1
fi
grep -Eq 'fragClipRect' "$engine/shaders/2D.frag"
grep -Eq 'location[[:space:]]*=[[:space:]]*13' "$engine/src/graphics/vulkan_setup.c"
grep -Eq 'set-transient-map' "$root/init.mon"
grep -Eq 'keymap-set-overriding map' "$root/init.mon"
grep -Eq 'keymap-set-overriding' "$root/src/lisp.c"
grep -Eq 'message_with_text_property' "$root/src/minibuf.c"
grep -Eq 'message-with-text-property' "$root/src/lisp.c"
grep -Eq 'init_paren_bindings' "$root/src/lisp.c"
grep -Eq 'show-paren--native-function' "$root/lisp/paren.mon"
grep -Eq 'textprop_add_face' "$root/src/paren.c"
grep -Eq 'FACE_SHOW_PAREN_MISMATCH' "$root/src/faces.h"

# Closing a minibuffer after a native frame resize must restore the saved
# window tree onto the frame's current rectangle, not the rectangle captured
# when the minibuffer was entered.
restore_body=$(sed -n '/^void restore_window_configuration(/,/^}/p' "$root/src/wm.c")
printf '%s\n' "$restore_body" | grep -Eq 'selected_frame->width'
printf '%s\n' "$restore_body" | grep -Eq 'selected_frame->height'

# Face previews need a steady-state shader as well as event hooks; otherwise
# insert/delete example faces are intentionally white in *Completions*.
grep -Eq ':shader 2' "$root/init.mon"
grep -Eq ':shader 3' "$root/init.mon"
grep -Eq 'fragFaceData0.x == 2u' "$engine/shaders/2D.frag"
grep -Eq 'fragFaceData0.x == 3u' "$engine/shaders/2D.frag"
grep -Eq 'warning_bloom' "$engine/shaders/2D.frag"
grep -Eq 'ember_dissolve' "$engine/shaders/2D.frag"
grep -Eq 'prism_flow' "$engine/shaders/2D.frag"

echo "ok: engine/editor and multi-frame contracts"
