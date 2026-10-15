#include "mouse_wheel.h"

#include <assert.h>
#include <math.h>
#include <stdio.h>

int main(void) {
    double remainder = 0.0;

    assert(mouse_wheel_take_lines(&remainder, 1.0) == 2);
    assert(remainder == 0.0);

    assert(mouse_wheel_take_lines(&remainder, 0.25) == 0);
    assert(mouse_wheel_take_lines(&remainder, 0.25) == 1);
    assert(fabs(remainder) < 1e-12);

    assert(mouse_wheel_take_lines(&remainder, 0.25) == 0);
    assert(mouse_wheel_take_lines(&remainder, -0.25) == 0);
    assert(fabs(remainder) < 1e-12);

    assert(mouse_wheel_take_lines(&remainder, -0.75) == -1);
    assert(mouse_wheel_take_lines(&remainder, -0.25) == -1);
    assert(fabs(remainder) < 1e-12);

    remainder = 0.375;
    assert(mouse_wheel_take_lines(&remainder, NAN) == 0);
    assert(remainder == 0.375);

    puts("ok: mouse wheel offsets preserve direction and fractional motion");
    return 0;
}
