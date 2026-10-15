#include "modeline_drag.h"

#include <assert.h>

int main(void) {
  const float modeline_bottom = 100.0f;
  const float line_height = 18.0f;
  const float modeline_top = modeline_bottom + line_height;
  assert(modeline_drag_line_delta(modeline_bottom, modeline_top, line_height) ==
         0.0f);
  assert(modeline_drag_line_delta(modeline_top - 0.1f, modeline_top,
                                  line_height) == 0.0f);
  assert(modeline_drag_line_delta(modeline_top, modeline_top, line_height) ==
         0.0f);
  assert(modeline_drag_line_delta(modeline_top + 0.1f, modeline_top,
                                  line_height) == line_height);
  assert(modeline_drag_line_delta(modeline_top + line_height, modeline_top,
                                  line_height) == line_height);
  assert(modeline_drag_line_delta(modeline_top + line_height + 0.1f,
                                  modeline_top,
                                  line_height) == 2.0f * line_height);
  assert(modeline_drag_line_delta(modeline_bottom - 0.1f, modeline_top,
                                  line_height) == -line_height);
  assert(modeline_drag_line_delta(modeline_bottom - line_height, modeline_top,
                                  line_height) == -line_height);
  assert(modeline_drag_line_delta(modeline_bottom - line_height - 0.1f,
                                  modeline_top,
                                  line_height) == -2.0f * line_height);
  assert(modeline_drag_line_delta(modeline_top + 1.0f, modeline_top, 0.0f) ==
         0.0f);
  return 0;
}
