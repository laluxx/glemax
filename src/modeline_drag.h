#pragma once

#include <math.h>

/* Snap against the modeline's actual vertical bounds.  MODELINE-TOP is the
 * upper edge; a line-sized resize starts only after the pointer exits it. */
static inline float modeline_drag_line_delta(float pointer_y,
                                             float modeline_top,
                                             float line_height) {
  if (line_height <= 0.0f)
    return 0.0f;

  float modeline_bottom = modeline_top - line_height;
  if (pointer_y > modeline_top) {
    float lines = ceilf((pointer_y - modeline_top) / line_height);
    return lines * line_height;
  }
  if (pointer_y < modeline_bottom) {
    float lines = ceilf((modeline_bottom - pointer_y) / line_height);
    return -lines * line_height;
  }
  return 0.0f;
}
