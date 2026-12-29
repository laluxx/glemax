#include "file_watch.h"
#include "event_loop.h"
#include "glemax.h"
#include "hooks.h"
#include "lisp.h"
#include <errno.h>
#include <pthread.h>
#include <signal.h>
#include <stdlib.h>
#include <string.h>
#include <sys/inotify.h>
#include <time.h>
#include <unistd.h>

typedef struct {
  char *name;
  int id;       // The kernel's
  bool wanted;  // Used while the set of directories changes
  bool changed; // Shared with the reader
} Watch;

static const uint32_t changes = IN_CREATE | IN_DELETE | IN_MOVED_FROM |
                                IN_MOVED_TO | IN_CLOSE_WRITE | IN_ATTRIB |
                                IN_DELETE_SELF | IN_MOVE_SELF | IN_ONLYDIR;

/* A command such as `tar x' makes many changes; answer them together. */
static const double burst = 0.03;
/* And however many follow, spend no more than a part of the time on them. */
static const double rest_factor = 6.0;

static pthread_mutex_t lock = PTHREAD_MUTEX_INITIALIZER;
static Watch *watches;
static size_t watch_count;
static double first_change; // 0 without one that Lisp has not heard of
static double rest_until;
static int notifier = -1;

static double now(void) {
  struct timespec time;
  clock_gettime(CLOCK_MONOTONIC, &time);
  return (double)time.tv_sec + (double)time.tv_nsec * 1e-9;
}

/* Reading must not wait for the editor, nor the editor for it. */
static void *read_changes(void *unused) {
  (void)unused;
  alignas(struct inotify_event) char data[16384];
  for (;;) {
    ssize_t size = read(notifier, data, sizeof(data));
    if (size < 0 && errno == EINTR)
      continue;
    if (size <= 0)
      return NULL;
    bool news = false;
    pthread_mutex_lock(&lock);
    for (ssize_t at = 0; at < size;) {
      const struct inotify_event *event = (const void *)(data + at);
      at += (ssize_t)(sizeof(*event) + event->len);
      if (event->mask & IN_IGNORED)
        continue;
      bool all = event->mask & IN_Q_OVERFLOW;
      for (size_t i = 0; i < watch_count; i++)
        if (all || watches[i].id == event->wd)
          news = watches[i].changed = true;
    }
    bool first = news && first_change == 0.0;
    if (first)
      first_change = now();
    pthread_mutex_unlock(&lock);
    if (first && !batch_mode)
      event_loop_wake();
  }
}

static bool start_reading(void) {
  if (notifier >= 0)
    return true;
  notifier = inotify_init1(IN_CLOEXEC);
  if (notifier < 0)
    return false;
  /* Signals are for the editor's thread. */
  sigset_t all, old;
  sigfillset(&all);
  pthread_sigmask(SIG_SETMASK, &all, &old);
  pthread_t thread;
  bool started = pthread_create(&thread, NULL, read_changes, NULL) == 0;
  pthread_sigmask(SIG_SETMASK, &old, NULL);
  if (started)
    pthread_detach(thread);
  return started;
}

bool file_watch_dispatch(void) {
  pthread_mutex_lock(&lock);
  double due = first_change > 0.0 ? first_change + burst : 0.0;
  if (due < rest_until && due > 0.0)
    due = rest_until;
  double left = due - now();
  if (due == 0.0 || left > 0.0) {
    pthread_mutex_unlock(&lock);
    if (due > 0.0)
      loop_step_within(left);
    return false;
  }
  Lisp names = lisp_own(LISP_NIL);
  for (size_t i = 0; i < watch_count; i++)
    if (watches[i].changed) {
      watches[i].changed = false;
      Lisp name = lisp_string(watches[i].name);
      Lisp longer = lisp_cons(name, names);
      lisp_drop(&name);
      lisp_drop(&names);
      names = longer;
    }
  first_change = 0.0;
  pthread_mutex_unlock(&lock);

  double started = now();
  run_hook1("directories-changed-functions", names);
  lisp_drop(&names);
  double ended = now();
  rest_until = ended + (ended - started) * rest_factor;
  return true;
}

/* (watch-directories DIRECTORIES): report changes in these, and no others. */
static Lisp watch_directories(Lisp directories) {
  if (!start_reading())
    return lisp_own(LISP_NIL);
  pthread_mutex_lock(&lock);
  for (size_t i = 0; i < watch_count; i++)
    watches[i].wanted = false;
  for (Lisp rest = directories; lisp_is_pair(rest);
       rest = lisp_cdr_borrowed(rest)) {
    Lisp value = lisp_car_borrowed(rest);
    if (!lisp_is_string(value))
      continue;
    const char *name = lisp_c_string(value);
    size_t i = 0;
    while (i < watch_count && strcmp(watches[i].name, name) != 0)
      i++;
    if (i == watch_count) {
      int id = inotify_add_watch(notifier, name, changes);
      Watch *more = id < 0 ? NULL
                           : realloc(watches, (watch_count + 1) * sizeof(*more));
      if (!more)
        continue;
      watches = more;
      watches[watch_count++] = (Watch){.name = strdup(name), .id = id};
    }
    watches[i].wanted = true;
  }
  for (size_t i = 0; i < watch_count;) {
    if (watches[i].wanted) {
      i++;
      continue;
    }
    /* The same directory under two names has one id. */
    bool shared = false;
    for (size_t j = 0; j < watch_count; j++)
      shared = shared || (j != i && watches[j].id == watches[i].id);
    if (!shared)
      inotify_rm_watch(notifier, watches[i].id);
    free(watches[i].name);
    watches[i] = watches[--watch_count];
  }
  pthread_mutex_unlock(&lock);
  return lisp_own(LISP_T);
}

void init_file_watch_bindings(void) {
  lisp_c_define_gsubr("watch-directories", 1, 0, 0, watch_directories);
}
