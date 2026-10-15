#ifndef GLEMAX_MOUSE_WHEEL_H
#define GLEMAX_MOUSE_WHEEL_H

#include <math.h>

/* GLFW can report fractional touchpad offsets. Convert wheel distance to line
 * motion without turning every tiny event into a full two-line jump. Keep the
 * fractional remainder on the target window so independent panes do not
 * consume each other's partial motion. */
static inline int mouse_wheel_take_lines(double *remainder, double yoffset) {
    if (!remainder || !isfinite(yoffset)) return 0;

    if (yoffset > 64.0) yoffset = 64.0;
    if (yoffset < -64.0) yoffset = -64.0;

    double accumulated = *remainder + yoffset * 2.0;
    int lines = (int)trunc(accumulated);
    *remainder = accumulated - (double)lines;
    return lines;
}

#endif
