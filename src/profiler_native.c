#include "profiler_native.h"

#include "../../monadc/src/runtime.h"
#include <monad/embed.h>

#include <signal.h>
#include <stdlib.h>
#include <string.h>
#include <sys/time.h>

enum {
  PROFILE_STACK_FRAMES = 24,
  PROFILE_NAME_BYTES = 64,
  PROFILE_LOG_CAPACITY = 2048
};

typedef struct {
  uint64_t hash;
  uint64_t samples;
  uint16_t depth;
  char frames[PROFILE_STACK_FRAMES][PROFILE_NAME_BYTES];
} ProfileLogEntry;

static ProfileLogEntry *cpu_log;
static ProfileLogEntry *memory_log;
static volatile sig_atomic_t cpu_running;
static volatile sig_atomic_t memory_running;
static struct sigaction previous_sigprof;
static struct itimerval previous_timer;
static bool have_previous_sigprof;
static bool have_previous_timer;

static uint64_t profile_hash_frames(char frames[][PROFILE_NAME_BYTES],
                                    size_t depth) {
  uint64_t hash = UINT64_C(1469598103934665603);
  for (size_t i = 0; i < depth; i++) {
    for (size_t j = 0; frames[i][j]; j++) {
      hash ^= (unsigned char)frames[i][j];
      hash *= UINT64_C(1099511628211);
    }
    hash ^= 0xff;
    hash *= UINT64_C(1099511628211);
  }
  return hash ? hash : 1;
}

static bool profile_frames_equal(const ProfileLogEntry *entry,
                                 char frames[][PROFILE_NAME_BYTES],
                                 size_t depth) {
  if (entry->depth != depth)
    return false;
  for (size_t i = 0; i < depth; i++) {
    size_t j = 0;
    while (j < PROFILE_NAME_BYTES && entry->frames[i][j] == frames[i][j] &&
           frames[i][j])
      j++;
    if (j == PROFILE_NAME_BYTES || entry->frames[i][j] != frames[i][j])
      return false;
  }
  return true;
}

static void profile_record_sample(void) {
  char frames[PROFILE_STACK_FRAMES][PROFILE_NAME_BYTES] = {{0}};
  size_t depth = rt_profile_call_stack_snapshot(frames, PROFILE_STACK_FRAMES);
  if (depth == 0) {
    memcpy(frames[0], "event_loop (C function)",
           sizeof("event_loop (C function)"));
    depth = 1;
  }
  uint64_t hash = profile_hash_frames(frames, depth);
  size_t index = (size_t)hash & (PROFILE_LOG_CAPACITY - 1);
  for (size_t probe = 0; probe < PROFILE_LOG_CAPACITY; probe++) {
    ProfileLogEntry *entry = &cpu_log[index];
    if (entry->samples == 0) {
      entry->hash = hash;
      entry->depth = (uint16_t)depth;
      for (size_t i = 0; i < depth; i++)
        memcpy(entry->frames[i], frames[i], PROFILE_NAME_BYTES);
      entry->samples = 1;
      return;
    }
    if (entry->hash == hash && profile_frames_equal(entry, frames, depth)) {
      entry->samples++;
      return;
    }
    index = (index + 1) & (PROFILE_LOG_CAPACITY - 1);
  }
}

static void profiler_sigprof(int signal_number) {
  (void)signal_number;
  if (cpu_running && cpu_log)
    profile_record_sample();
}

static bool keep_call_stack; // For the debugger

static void profile_sync_stack_capture(void) {
  rt_profile_call_stack_enable(keep_call_stack || cpu_running ||
                               memory_running);
}

void profiler_keep_call_stack(bool keep) {
  keep_call_stack = keep;
  profile_sync_stack_capture();
}

static void profile_record_memory(size_t bytes, void *context) {
  (void)context;
  if (!memory_running || !memory_log)
    return;
  char frames[PROFILE_STACK_FRAMES][PROFILE_NAME_BYTES] = {{0}};
  size_t depth = rt_profile_call_stack_snapshot(frames, PROFILE_STACK_FRAMES);
  if (depth == 0) {
    memcpy(frames[0], "event_loop (C function)",
           sizeof("event_loop (C function)"));
    depth = 1;
  }
  uint64_t hash = profile_hash_frames(frames, depth);
  size_t index = (size_t)hash & (PROFILE_LOG_CAPACITY - 1);
  for (size_t probe = 0; probe < PROFILE_LOG_CAPACITY; probe++) {
    ProfileLogEntry *entry = &memory_log[index];
    if (entry->samples == 0) {
      entry->hash = hash;
      entry->depth = (uint16_t)depth;
      for (size_t i = 0; i < depth; i++)
        memcpy(entry->frames[i], frames[i], PROFILE_NAME_BYTES);
      entry->samples = bytes;
      return;
    }
    if (entry->hash == hash && profile_frames_equal(entry, frames, depth)) {
      entry->samples += bytes;
      return;
    }
    index = (index + 1) & (PROFILE_LOG_CAPACITY - 1);
  }
}

static void profile_block_sigprof(sigset_t *previous) {
  sigset_t blocked;
  sigemptyset(&blocked);
  sigaddset(&blocked, SIGPROF);
  sigprocmask(SIG_BLOCK, &blocked, previous);
}

static void profile_restore_signals(const sigset_t *previous) {
  sigprocmask(SIG_SETMASK, previous, NULL);
}

bool profiler_native_cpu_start(uint64_t interval_ns) {
  if (cpu_running)
    profiler_native_cpu_stop();
  if (!cpu_log)
    cpu_log = calloc(PROFILE_LOG_CAPACITY, sizeof(*cpu_log));
  if (!cpu_log)
    return false;
  memset(cpu_log, 0, PROFILE_LOG_CAPACITY * sizeof(*cpu_log));

  struct sigaction action = {0};
  action.sa_handler = profiler_sigprof;
  sigemptyset(&action.sa_mask);
  action.sa_flags = SA_RESTART;
  have_previous_sigprof = sigaction(SIGPROF, &action, &previous_sigprof) == 0;
  have_previous_timer = getitimer(ITIMER_PROF, &previous_timer) == 0;

  if (interval_ns == 0)
    interval_ns = UINT64_C(1000000);
  uint64_t interval_us = interval_ns / 1000;
  if (interval_us == 0)
    interval_us = 1;
  struct itimerval timer = {0};
  timer.it_interval.tv_sec = (time_t)(interval_us / UINT64_C(1000000));
  timer.it_interval.tv_usec = (suseconds_t)(interval_us % UINT64_C(1000000));
  timer.it_value = timer.it_interval;

  sigset_t previous_mask;
  profile_block_sigprof(&previous_mask);
  rt_profile_call_stack_enable(true);
  cpu_running = 1;
  int timer_status = setitimer(ITIMER_PROF, &timer, NULL);
  if (timer_status != 0) {
    cpu_running = 0;
    profile_sync_stack_capture();
    if (have_previous_sigprof)
      sigaction(SIGPROF, &previous_sigprof, NULL);
  }
  profile_restore_signals(&previous_mask);
  return timer_status == 0;
}

void profiler_native_cpu_stop(void) {
  if (!cpu_running)
    return;
  sigset_t previous_mask;
  profile_block_sigprof(&previous_mask);
  cpu_running = 0;
  struct itimerval disabled = {0};
  setitimer(ITIMER_PROF, &disabled, NULL);
  profile_sync_stack_capture();
  if (have_previous_sigprof)
    sigaction(SIGPROF, &previous_sigprof, NULL);
  if (have_previous_timer)
    setitimer(ITIMER_PROF, &previous_timer, NULL);
  profile_restore_signals(&previous_mask);
}

static void profile_record_value(size_t bytes) {
  profile_record_memory(bytes, NULL);
}

bool profiler_native_memory_start(void) {
  if (!memory_log)
    memory_log = calloc(PROFILE_LOG_CAPACITY, sizeof(*memory_log));
  if (!memory_log)
    return false;
  memset(memory_log, 0, PROFILE_LOG_CAPACITY * sizeof(*memory_log));
  memory_running = 1;
  profile_sync_stack_capture();
  arena_set_allocation_hook(profile_record_memory, NULL);
  monad_value_set_allocation_hook(profile_record_value);
  return true;
}

void profiler_native_memory_stop(void) {
  memory_running = 0;
  arena_set_allocation_hook(NULL, NULL);
  monad_value_set_allocation_hook(NULL);
  profile_sync_stack_capture();
}

void profiler_native_reset(void) {
  sigset_t previous_mask;
  profile_block_sigprof(&previous_mask);
  if (cpu_log)
    memset(cpu_log, 0, PROFILE_LOG_CAPACITY * sizeof(*cpu_log));
  if (memory_log)
    memset(memory_log, 0, PROFILE_LOG_CAPACITY * sizeof(*memory_log));
  profile_restore_signals(&previous_mask);
}

static Lisp profiler_native_cpu_start_primitive(Lisp interval) {
  int64_t requested = lisp_to_ssize_t(interval);
  if (requested < 0)
    lisp_errorf("profiler-native-cpu-start", "interval must be non-negative");
  if (!profiler_native_cpu_start((uint64_t)requested))
    lisp_errorf("profiler-native-cpu-start", "could not start CPU sampler");
  return LISP_T;
}

static Lisp profiler_native_cpu_stop_primitive(void) {
  profiler_native_cpu_stop();
  return LISP_T;
}

static Lisp profiler_native_cpu_running_primitive(void) {
  return cpu_running ? LISP_T : LISP_NIL;
}

static Lisp profiler_native_reset_primitive(void) {
  profiler_native_reset();
  return LISP_T;
}

static Lisp profiler_native_memory_start_primitive(void) {
  profiler_native_memory_start();
  if (!memory_running)
    lisp_errorf("profiler-native-memory-start",
                "could not start allocation profiler");
  return LISP_T;
}

static Lisp profiler_native_memory_stop_primitive(void) {
  profiler_native_memory_stop();
  return LISP_T;
}

static Lisp profiler_native_memory_running_primitive(void) {
  return memory_running ? LISP_T : LISP_NIL;
}

static Lisp profiler_native_cpu_log_primitive(void) {
  Lisp result = LISP_NIL;
  sigset_t previous_mask;
  profile_block_sigprof(&previous_mask);
  if (cpu_log) {
    for (size_t i = PROFILE_LOG_CAPACITY; i > 0; i--) {
      ProfileLogEntry *entry = &cpu_log[i - 1];
      if (entry->samples == 0)
        continue;
      Lisp stack = LISP_NIL;
      for (size_t frame = entry->depth; frame > 0; frame--) {
        Lisp name = lisp_string(entry->frames[frame - 1]);
        Lisp cell = lisp_cons(name, stack);
        lisp_drop(&name);
        lisp_drop(&stack);
        stack = cell;
      }
      Lisp count = lisp_int((int64_t)entry->samples);
      Lisp record = lisp_cons(stack, count);
      Lisp cell = lisp_cons(record, result);
      lisp_drop(&stack);
      lisp_drop(&count);
      lisp_drop(&record);
      lisp_drop(&result);
      result = cell;
    }
  }
  profile_restore_signals(&previous_mask);
  return result;
}

static Lisp profiler_native_memory_log_primitive(void) {
  Lisp result = LISP_NIL;
  sig_atomic_t was_running = memory_running;
  memory_running = 0;
  if (memory_log) {
    for (size_t i = PROFILE_LOG_CAPACITY; i > 0; i--) {
      ProfileLogEntry *entry = &memory_log[i - 1];
      if (entry->samples == 0)
        continue;
      Lisp stack = LISP_NIL;
      for (size_t frame = entry->depth; frame > 0; frame--) {
        Lisp name = lisp_string(entry->frames[frame - 1]);
        Lisp cell = lisp_cons(name, stack);
        lisp_drop(&name);
        lisp_drop(&stack);
        stack = cell;
      }
      Lisp weight = lisp_int((int64_t)entry->samples);
      Lisp record = lisp_cons(stack, weight);
      Lisp cell = lisp_cons(record, result);
      lisp_drop(&stack);
      lisp_drop(&weight);
      lisp_drop(&record);
      lisp_drop(&result);
      result = cell;
    }
  }
  memory_running = was_running;
  return result;
}

void profiler_native_append(FILE *out) {
  if (!out || !cpu_log)
    return;
  profiler_native_cpu_stop();
  profiler_native_memory_stop();
  uint64_t total = 0;
  for (size_t i = 0; i < PROFILE_LOG_CAPACITY; i++)
    total += cpu_log[i].samples;
  fprintf(out, "\n-- sampled Monad closure call stacks --\n");
  fprintf(out, "samples: %llu\n", (unsigned long long)total);
  fprintf(
      out,
      "Note: native C frames and inline-assembly functions are not sampled.\n");
  for (size_t i = 0; i < PROFILE_LOG_CAPACITY; i++) {
    ProfileLogEntry *entry = &cpu_log[i];
    if (entry->samples == 0)
      continue;
    fprintf(out, "%10llu  ", (unsigned long long)entry->samples);
    for (size_t frame = 0; frame < entry->depth; frame++)
      fprintf(out, "%s%s", frame ? " <- " : "", entry->frames[frame]);
    fputc('\n', out);
  }
  uint64_t allocated_bytes = 0;
  for (size_t i = 0; memory_log && i < PROFILE_LOG_CAPACITY; i++)
    allocated_bytes += memory_log[i].samples;
  fprintf(out, "\n-- Monad arena allocation bytes by call stack --\n");
  fprintf(out, "allocated_bytes: %llu\n", (unsigned long long)allocated_bytes);
  fprintf(out,
          "Note: excludes malloc-family allocations outside Monad arenas.\n");
  for (size_t i = 0; memory_log && i < PROFILE_LOG_CAPACITY; i++) {
    ProfileLogEntry *entry = &memory_log[i];
    if (entry->samples == 0)
      continue;
    fprintf(out, "%10llu  ", (unsigned long long)entry->samples);
    for (size_t frame = 0; frame < entry->depth; frame++)
      fprintf(out, "%s%s", frame ? " <- " : "", entry->frames[frame]);
    fputc('\n', out);
  }
}

void profiler_native_init(void) {
  lisp_c_define_gsubr("profiler-native-cpu-start", 1, 0, 0,
                      profiler_native_cpu_start_primitive);
  lisp_c_define_gsubr("profiler-native-cpu-stop", 0, 0, 0,
                      profiler_native_cpu_stop_primitive);
  lisp_c_define_gsubr("profiler-native-cpu-running-p", 0, 0, 0,
                      profiler_native_cpu_running_primitive);
  lisp_c_define_gsubr("profiler-native-reset", 0, 0, 0,
                      profiler_native_reset_primitive);
  lisp_c_define_gsubr("profiler-native-cpu-log", 0, 0, 0,
                      profiler_native_cpu_log_primitive);
  lisp_c_define_gsubr("profiler-native-memory-start", 0, 0, 0,
                      profiler_native_memory_start_primitive);
  lisp_c_define_gsubr("profiler-native-memory-stop", 0, 0, 0,
                      profiler_native_memory_stop_primitive);
  lisp_c_define_gsubr("profiler-native-memory-running-p", 0, 0, 0,
                      profiler_native_memory_running_primitive);
  lisp_c_define_gsubr("profiler-native-memory-log", 0, 0, 0,
                      profiler_native_memory_log_primitive);
}
