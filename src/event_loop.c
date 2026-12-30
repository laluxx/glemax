#include "event_loop.h"
#include "file_watch.h"
#include "subprocess.h"
#include "undo.h"
#include "frame.h"
#include "glemax.h"
#include "keystrokes.h"
#include "lisp.h"
#include "obsidian.h"
#include "render_scheduler.h"
#include <math.h>
#include <stdlib.h>

/* Some of what a frame computes, such as a scroll position, shows in the next
 * one.  Two more are enough for everything to settle. */
enum { SETTLING_FRAMES = 2 };

/* Mode lines may show the time or the state of a file. */
static const double longest_sleep = 1.0;

static RenderScheduler scheduler;
static bool continuous;         // Measuring how fast frames can be drawn
static double frame_interval;   // The display shows no more than this
static double drawn_at = -INFINITY;
static double next_redraw;      // INFINITY if nothing will change
static double next_timer;
static int settling;
static uint64_t events_seen;
static double step_limit; // See `loop_step_within'
static bool timer_ran;

void redraw_at(double time) {
  if (time < next_redraw)
    next_redraw = time;
}

void redraw_soon(void) { redraw_at(0.0); }

void timers_due_at(double time) {
  if (time < next_timer)
    next_timer = time;
}

void loop_step_within(double seconds) {
  step_limit = fmin(step_limit, getTime() + seconds);
}

void event_loop_wake(void) { obs_wake(); }

void event_loop_init(void) {
  render_scheduler_init(&scheduler);
  const char *setting = getenv("GLEMAX_CONTINUOUS_REDRAW");
  continuous = scheduler.frame_interval > 0.0 ||
               scheduler.benchmark_duration > 0.0 ||
               (setting && *setting && *setting != '0');
  double rate = obs_display_refresh_rate();
  frame_interval = 1.0 / (rate > 0.0 ? rate : 240.0);
  next_redraw = next_timer = 0.0;
  settling = SETTLING_FRAMES;
}

static bool draw(void) {
  next_redraw = INFINITY;
  if (!glemax_render_frames_once())
    return false;
  drawn_at = getTime();
  render_scheduler_note_frame(&scheduler, render_scheduler_now());
  if (settling > 0) {
    settling--;
    redraw_soon();
  }
  return true;
}

/* An event or a timer may have changed anything. */
static void something_changed(void) {
  settling = SETTLING_FRAMES;
  redraw_soon();
}

static void run_timers(void) {
  next_timer = INFINITY;
  timer_ran = false;
  if (echo_keystrokes_tick())
    timer_ran = true;
  call_scheme_procedure("timer-event-handler");
  if (timer_ran)
    something_changed();
}

bool event_loop_step(void) {
  if (should_quit || live_frame_count() <= 0)
    return false;
  update_input();
  obs_poll_events();
  step_limit = INFINITY;
  bool events = obs_event_count() != events_seen;
  events_seen = obs_event_count();
  if (events)
    something_changed();
  undo_timer_tick();
  bool files_changed = file_watch_dispatch();
  if (subprocess_dispatch() || files_changed) {
    events = true;
    something_changed();
  }
  if (events || getTime() >= next_timer)
    run_timers();
  if (render_scheduler_benchmark_done(&scheduler, render_scheduler_now()))
    should_quit = true;

  if (continuous) {
    if (render_scheduler_frame_due(&scheduler, render_scheduler_now()) &&
        !draw())
      return false;
    double wait =
        render_scheduler_wait_seconds(&scheduler, render_scheduler_now());
    if (wait > 0.0)
      obs_wait_events_timeout(wait);
    return !should_quit;
  }

  double now = getTime();
  double due = fmax(next_redraw, drawn_at + frame_interval);
  if (now >= due) {
    if (!draw())
      return false;
    due = fmax(next_redraw, drawn_at + frame_interval);
  }
  double until = fmin(fmin(due, next_timer),
                      fmin(step_limit, drawn_at + longest_sleep));
  double wait = until - getTime();
  if (wait > 0.0 && !should_quit)
    obs_wait_events_timeout(wait);
  if (getTime() >= drawn_at + longest_sleep)
    redraw_soon();
  return !should_quit;
}

/* (timers-scheduled RAN DELAY): the handler says whether it ran a timer, and in
 * how many seconds it is to be called again, nil for never. */
static Lisp timers_scheduled(Lisp ran, Lisp delay) {
  if (lisp_is_true(ran))
    timer_ran = true;
  if (lisp_is_number(delay))
    timers_due_at(getTime() + lisp_to_double(delay));
  return lisp_own(LISP_NIL);
}

void init_event_loop_bindings(void) {
  lisp_c_define_gsubr("timers-scheduled", 2, 0, 0, timers_scheduled);
}
