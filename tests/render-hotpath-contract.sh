#!/bin/sh
set -eu
root=$(CDPATH= cd -- "$(dirname -- "$0")/.." && pwd)
cd "$root"

grep -q 'RenderFontCache' src/buffer.c || { echo 'error: per-frame render font cache missing' >&2; exit 1; }
grep -q 'measure_line_render_metrics' src/buffer.c || { echo 'error: unified line metrics pass missing' >&2; exit 1; }
! grep -q 'measure_line_max_font_height' src/buffer.c || { echo 'error: duplicate line height pass returned' >&2; exit 1; }
! grep -q 'line_has_box_face_fast' src/buffer.c || { echo 'error: duplicate box scan returned' >&2; exit 1; }
grep -q 'render_plan_prepare' src/buffer.c || { echo 'error: persistent redisplay plan missing' >&2; exit 1; }
grep -q 'prepared_face_id_and_next_change' src/buffer.c || { echo 'error: draw path bypasses prepared face runs' >&2; exit 1; }
! grep -q 'textprop_set_viewport(current_buffer' src/buffer.c || { echo 'error: redisplay viewport must target the drawn buffer' >&2; exit 1; }
grep -q 'GLEMAX_MAX_FPS' src/render_scheduler.c || { echo 'error: explicit frame cap control missing' >&2; exit 1; }

echo 'ok: render hot-path structural contract'
