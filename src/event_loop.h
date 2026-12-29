#pragma once
#include <stdbool.h>

/* One loop serves the editor and every recursive edit.
 *
 * What is on the screen changes because of a window event, a timer, or the
 * passing of time.  The first two are noticed here; whoever draws something
 * that depends on the time says with `redraw_at' when it changes next.
 * Otherwise nothing is drawn and the process sleeps, so a key press finds the
 * processor and the graphics card idle and is shown at once. */
void event_loop_init(void);

/* Wait for something to happen, handle it, and draw if that is due.  False once
 * the editor is to end. */
bool event_loop_step(void);

/* Draw at TIME, on the clock of `getTime', or earlier. */
void redraw_at(double time);

/* Draw as soon as the display can show it. */
void redraw_soon(void);

/* Run `timer-event-handler' at TIME, or earlier. */
void timers_due_at(double time);

/* Do not sleep longer than SECONDS this time. */
void loop_step_within(double seconds);

/* Called by anything on another thread that has news. */
void event_loop_wake(void);

void init_event_loop_bindings(void);
