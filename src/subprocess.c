#define _GNU_SOURCE
#include "util.h"
#include "subprocess.h"
#include "event_loop.h"
#include "glemax.h"
#include "lisp.h"
#include <errno.h>
#include <fcntl.h>
#include <pthread.h>
#include <signal.h>
#include <spawn.h>
#include <stdatomic.h>
#include <stdlib.h>
#include <string.h>
#include <poll.h>
#include <sys/epoll.h>
#include <sys/eventfd.h>
#include <sys/ioctl.h>
#include <sys/syscall.h>
#include <sys/wait.h>
#include <termios.h>
#include <unistd.h>

enum {
  MOST_PROCESSES = 256,
  /* What one process may say before the others and the user get their turn */
  MOST_BYTES = 1 << 16,
};

typedef struct {
  pid_t pid; /* 0 if the slot is free */
  int in, out, exit; /* `in' is `out' with a terminal; `exit' is a pidfd */
  bool terminal, ended;
  int status;
  char rest[4]; /* The start of a character that has not arrived in full */
  size_t rest_length;
  char *unsent; /* Input that the program has not taken yet */
  size_t unsent_length;
  bool close_after; /* No more input will follow */
} Subprocess;

static Subprocess processes[MOST_PROCESSES];
static int poller = -1;
static atomic_bool news;
static int bell = -1; /* An eventfd, for who waits for a process */

/// Waiting for news

/* Descriptors are watched once and again after they were read, so that this
 * sleeps while the editor is busy. */
static void *wait_for_news(void *unused) {
  (void)unused;
  for (;;) {
    struct epoll_event event;
    int count = epoll_wait(poller, &event, 1, -1);
    if (count < 0 && errno != EINTR)
      return NULL;
    if (count <= 0)
      continue;
    static const uint64_t one = 1;
    (void)!write(bell, &one, sizeof(one));
    if (!atomic_exchange(&news, true) && !batch_mode)
      event_loop_wake();
  }
}

static bool start_waiting(void) {
  if (poller >= 0)
    return true;
  bell = eventfd(0, EFD_CLOEXEC | EFD_NONBLOCK);
  poller = epoll_create1(EPOLL_CLOEXEC);
  if (poller < 0 || bell < 0)
    return false;
  pthread_t thread;
  sigset_t all, old;
  sigfillset(&all);
  pthread_sigmask(SIG_SETMASK, &all, &old); /* Signals are for the editor */
  bool ok = pthread_create(&thread, NULL, wait_for_news, NULL) == 0;
  pthread_sigmask(SIG_SETMASK, &old, NULL);
  if (ok)
    pthread_detach(thread);
  return ok;
}

static void watch(int descriptor, uint32_t what) {
  if (descriptor < 0)
    return;
  struct epoll_event event = {.events = what | EPOLLONESHOT,
                              .data.fd = descriptor};
  if (epoll_ctl(poller, EPOLL_CTL_MOD, descriptor, &event) < 0 &&
      errno == ENOENT)
    epoll_ctl(poller, EPOLL_CTL_ADD, descriptor, &event);
}

static void shut(int *descriptor) {
  if (*descriptor >= 0)
    close(*descriptor); /* This ends the watch as well */
  *descriptor = -1;
}

/// Starting

/* The elements of LIST as strings, with NULL at the end. */
static char **strings(Lisp list) {
  size_t count = 0;
  for (Lisp at = list; lisp_is_cons(at); at = lisp_cdr_borrowed(at))
    count++;
  char **result = calloc(count + 1, sizeof(*result));
  if (!result)
    abort();
  size_t used = 0;
  for (Lisp at = list; lisp_is_cons(at); at = lisp_cdr_borrowed(at))
    if (lisp_is_string(lisp_car_borrowed(at)))
      result[used++] = strdup(lisp_c_string(lisp_car_borrowed(at)));
  return result;
}

static void free_strings(char **list) {
  for (size_t i = 0; list[i]; i++)
    free(list[i]);
  free(list);
}

/* A terminal that passes on what is written as it is. */
static int open_terminal(char *name, size_t size) {
  int terminal = posix_openpt(O_RDWR | O_NOCTTY | O_CLOEXEC);
  if (terminal < 0)
    return -1;
  struct termios mode;
  int slave = -1;
  if (grantpt(terminal) == 0 && unlockpt(terminal) == 0 &&
      ptsname_r(terminal, name, size) == 0)
    slave = open(name, O_RDWR | O_NOCTTY | O_CLOEXEC);
  if (slave < 0 || tcgetattr(slave, &mode) < 0) {
    if (slave >= 0)
      close(slave);
    close(terminal);
    return -1;
  }
  mode.c_oflag &= ~(tcflag_t)(ONLCR | OLCUC | TAB3);
  mode.c_oflag |= OPOST;
  mode.c_lflag &= ~(tcflag_t)ECHO;
  mode.c_lflag |= ISIG | ICANON;
  mode.c_iflag &= ~(tcflag_t)(IUCLC | ISTRIP);
#ifdef IUTF8
  mode.c_iflag |= IUTF8;
#endif
  mode.c_cc[VERASE] = mode.c_cc[VKILL] = _POSIX_VDISABLE;
  tcsetattr(slave, TCSANOW, &mode);
  close(slave);
  return terminal;
}

/* (subprocess-start WORDS DIRECTORY ENVIRONMENT TERMINAL): a number, or a
 * string that says what went wrong.  WORDS are the program and its arguments.
 */
static Lisp start(Lisp words, Lisp directory, Lisp environment, Lisp terminal) {
  int slot = 0;
  while (slot < MOST_PROCESSES && processes[slot].pid)
    slot++;
  if (slot == MOST_PROCESSES || !start_waiting())
    return lisp_string("Too many processes");
  if (!lisp_is_cons(words))
    lisp_wrong_type_arg("subprocess-start", 1, words);

  Subprocess new = {.in = -1, .out = -1, .exit = -1};
  char name[128];
  int child_in = -1, child_out = -1;
  if (lisp_is_true(terminal)) {
    new.out = new.in = open_terminal(name, sizeof(name));
    new.terminal = new.out >= 0;
  }
  if (!new.terminal) {
    int in[2], out[2];
    if (pipe2(in, O_CLOEXEC) < 0)
      return lisp_string(strerror(errno));
    if (pipe2(out, O_CLOEXEC) < 0) {
      close(in[0]);
      close(in[1]);
      return lisp_string(strerror(errno));
    }
    child_in = in[0];
    new.in = in[1];
    new.out = out[0];
    child_out = out[1];
    fcntl(new.in, F_SETFL, O_NONBLOCK);
  }
  fcntl(new.out, F_SETFL, O_NONBLOCK);

  posix_spawn_file_actions_t actions;
  posix_spawnattr_t attributes;
  posix_spawn_file_actions_init(&actions);
  posix_spawnattr_init(&attributes);
  if (new.terminal) { /* Opening it first makes it that of the session. */
    posix_spawn_file_actions_addopen(&actions, STDIN_FILENO, name, O_RDWR, 0);
    posix_spawn_file_actions_adddup2(&actions, STDIN_FILENO, STDOUT_FILENO);
  } else {
    posix_spawn_file_actions_adddup2(&actions, child_in, STDIN_FILENO);
    posix_spawn_file_actions_adddup2(&actions, child_out, STDOUT_FILENO);
  }
  posix_spawn_file_actions_adddup2(&actions, STDOUT_FILENO, STDERR_FILENO);
  if (lisp_is_string(directory))
    posix_spawn_file_actions_addchdir_np(&actions, lisp_c_string(directory));
  sigset_t defaults, none;
  sigfillset(&defaults);
  sigdelset(&defaults, SIGKILL);
  sigdelset(&defaults, SIGSTOP);
  sigemptyset(&none);
  posix_spawnattr_setsigdefault(&attributes, &defaults);
  posix_spawnattr_setsigmask(&attributes, &none);
  posix_spawnattr_setflags(&attributes, POSIX_SPAWN_SETSIGDEF |
                                            POSIX_SPAWN_SETSIGMASK |
                                            POSIX_SPAWN_SETSID);
  char **arguments = strings(words), **variables = strings(environment);
  /* The program is looked for in the PATH of the editor. */
  int failed = posix_spawnp(&new.pid, arguments[0], &actions, &attributes,
                            arguments, *variables ? variables : environ);
  free_strings(arguments);
  free_strings(variables);
  posix_spawn_file_actions_destroy(&actions);
  posix_spawnattr_destroy(&attributes);
  if (child_in >= 0)
    close(child_in);
  if (child_out >= 0)
    close(child_out);
  if (failed) {
    if (new.in != new.out)
      shut(&new.in);
    shut(&new.out);
    return lisp_string(strerror(failed));
  }
  new.exit = (int)syscall(SYS_pidfd_open, new.pid, 0);
  if (new.exit >= 0)
    fcntl(new.exit, F_SETFD, FD_CLOEXEC);
  processes[slot] = new;
  watch(new.out, EPOLLIN);
  watch(new.exit, EPOLLIN);
  return lisp_from_int(slot);
}

static Subprocess *process(const char *who, Lisp number) {
  int64_t slot = lisp_is_int(number) ? lisp_c_int(number) : -1;
  if (slot < 0 || slot >= MOST_PROCESSES || !processes[slot].pid)
    lisp_errorf(who, "No such process");
  return &processes[slot];
}

/// Talking to it

static void send_more(Subprocess *it) {
  size_t sent = 0;
  while (sent < it->unsent_length && it->in >= 0) {
    ssize_t count =
        write(it->in, it->unsent + sent, it->unsent_length - sent);
    if (count > 0)
      sent += (size_t)count;
    else if (errno == EINTR)
      continue;
    else if (errno == EAGAIN)
      break;
    else
      sent = it->unsent_length; /* It does not read. */
  }
  memmove(it->unsent, it->unsent + sent, it->unsent_length - sent);
  it->unsent_length -= sent;
  if (it->unsent_length)
    watch(it->in, it->terminal ? EPOLLIN | EPOLLOUT : EPOLLOUT);
  else if (it->close_after && !it->terminal)
    shut(&it->in);
}

/* (subprocess-send NUMBER STRING): queue STRING, or the end with nil */
static Lisp send_text(Lisp number, Lisp text) {
  Subprocess *it = process("process-send-string", number);
  static const char end[] = {4}; /* What C-d is to a terminal */
  const char *bytes = lisp_is_string(text) ? lisp_c_string(text) : end;
  size_t length = lisp_is_string(text) ? strlen(bytes) : it->terminal;
  if (!lisp_is_string(text))
    it->close_after = true;
  char *grown = realloc(it->unsent, it->unsent_length + length + 1);
  if (!grown)
    abort();
  it->unsent = grown;
  memcpy(it->unsent + it->unsent_length, bytes, length);
  it->unsent_length += show_zeros(it->unsent + it->unsent_length, length);
  void (*old)(int) = signal(SIGPIPE, SIG_IGN);
  send_more(it);
  signal(SIGPIPE, old);
  return lisp_own(LISP_NIL);
}

/* How much of the LENGTH bytes at TEXT are whole characters. */
static size_t whole_characters(const char *text, size_t length) {
  size_t start = length;
  while (start > 0 && length - start < 3 &&
         ((unsigned char)text[start - 1] & 0xC0) == 0x80)
    start--;
  if (start == 0)
    return length;
  unsigned char lead = (unsigned char)text[start - 1];
  size_t wanted = lead >= 0xF0 ? 4 : lead >= 0xE0 ? 3 : lead >= 0xC0 ? 2 : 1;
  return wanted > length - (start - 1) ? start - 1 : length;
}

/* Bytes that are no UTF-8 would break the buffer: they become U+FFFD. */
static Lisp as_text(const char *bytes, size_t length) {
  char *clean = malloc(length * 3 + 1);
  if (!clean)
    abort();
  size_t used = 0;
  for (size_t i = 0; i < length;) {
    unsigned char lead = (unsigned char)bytes[i];
    size_t wanted = lead < 0x80                    ? 1
                    : lead >= 0xC2 && lead < 0xE0 ? 2
                    : lead >= 0xE0 && lead < 0xF0 ? 3
                    : lead >= 0xF0 && lead < 0xF5 ? 4
                                                   : 0;
    bool good = wanted && i + wanted <= length && lead;
    for (size_t k = 1; good && k < wanted; k++)
      good = ((unsigned char)bytes[i + k] & 0xC0) == 0x80;
    if (good) {
      memcpy(clean + used, bytes + i, wanted);
      used += wanted;
      i += wanted;
    } else if (!lead) {
      memcpy(clean + used, "\xC0\x80", 2);
      used += 2;
      i++;
    } else {
      memcpy(clean + used, "\xEF\xBF\xBD", 3);
      used += 3;
      i++;
    }
  }
  Lisp text = lisp_string_n(clean, used);
  free(clean);
  return text;
}

/* (subprocess-read NUMBER): its new output; or, once it ended, its status, or
 * (SIGNAL) if that ended it; or nil.  Never waits. */
static Lisp read_text(Lisp number) {
  Subprocess *it = process("subprocess-read", number);
  static char bytes[MOST_BYTES + 8];
  size_t length = it->rest_length;
  memcpy(bytes, it->rest, length);
  bool open = it->out >= 0;
  while (open && length < MOST_BYTES) {
    ssize_t count = read(it->out, bytes + length, MOST_BYTES - length);
    if (count > 0)
      length += (size_t)count;
    else if (count == 0 || (errno != EINTR && errno != EAGAIN))
      open = false; /* A terminal says EIO once nobody has it open. */
    else if (errno == EAGAIN)
      break;
  }
  if (it->unsent_length)
    send_more(it);
  int status = 0;
  if (!it->ended && waitpid(it->pid, &status, WNOHANG) == it->pid) {
    it->ended = true;
    it->status = status;
  }
  /* What it started may keep its output open; that is of no interest. */
  bool last = it->ended && length < MOST_BYTES;
  size_t whole =
      last || !open ? length : whole_characters(bytes, length);
  it->rest_length = length - whole;
  memcpy(it->rest, bytes + whole, it->rest_length);
  if (whole) {
    atomic_store(&news, true); /* Ask again, for the rest or the status */
    return as_text(bytes, whole);
  }
  if (it->ended) {
    status = it->status;
    if (it->in != it->out)
      shut(&it->in);
    shut(&it->out);
    shut(&it->exit);
    free(it->unsent);
    *it = (Subprocess){0};
    Lisp code = lisp_from_int(WIFSIGNALED(status) ? WTERMSIG(status)
                                                  : WEXITSTATUS(status));
    return WIFSIGNALED(status) ? lisp_list1(code) : code;
  }
  if (!open && it->out >= 0) {
    if (it->in == it->out)
      it->in = -1;
    shut(&it->out);
  }
  watch(it->out, it->terminal && it->unsent_length ? EPOLLIN | EPOLLOUT
                                                   : EPOLLIN);
  if (!it->ended && it->exit >= 0)
    watch(it->exit, EPOLLIN);
  return lisp_own(LISP_NIL);
}

/* (subprocess-signal NUMBER SIGNAL WHOLE): SIGNAL goes to all that it started,
 * or with a terminal to what is in its foreground, if WHOLE is non-nil. */
static Lisp send_signal(Lisp number, Lisp signal_value, Lisp whole) {
  Subprocess *it = process("signal-process", number);
  int signal_number = lisp_to_int(signal_value);
  if (it->ended)
    return lisp_own(LISP_NIL);
  pid_t group = it->pid;
  if (it->terminal && it->out >= 0 && lisp_is_true(whole)) {
    pid_t front = tcgetpgrp(it->out);
    if (front > 0)
      group = front;
  }
  if (lisp_is_true(whole))
    kill(-group, signal_number);
  else
    kill(it->pid, signal_number);
  return lisp_own(LISP_NIL);
}

static Lisp process_id(Lisp number) {
  return lisp_from_int(process("process-id", number)->pid);
}

/* (subprocess-set-size NUMBER ROWS COLUMNS) */
static Lisp set_size(Lisp number, Lisp rows, Lisp columns) {
  Subprocess *it = process("set-process-window-size", number);
  struct winsize size = {.ws_row = (unsigned short)lisp_to_int(rows),
                         .ws_col = (unsigned short)lisp_to_int(columns)};
  return lisp_bool(it->terminal && ioctl(it->out, TIOCSWINSZ, &size) == 0);
}

/// Dispatch

static void run_handler(void *unused) {
  (void)unused;
  lisp_call_named("process--dispatch", 0, NULL);
}

bool subprocess_dispatch(void) {
  if (!atomic_exchange(&news, false))
    return false;
  lisp_run_event(run_handler, NULL);
  return true;
}

static Lisp dispatch(void) { return lisp_bool(subprocess_dispatch()); }

/* (subprocess-wait SECONDS): until any process has news; false if none came */
static Lisp wait_for_any(Lisp seconds) {
  double time = lisp_is_true(seconds) ? lisp_to_double(seconds) : 1;
  struct pollfd ring = {.fd = bell, .events = POLLIN};
  uint64_t rung;
  int count = poll(&ring, 1, (int)(time * 1000));
  if (count > 0)
    (void)!read(bell, &rung, sizeof(rung));
  return lisp_bool(count > 0);
}

void init_subprocess_bindings(void) {
  lisp_c_define_gsubr("subprocess-start", 4, 0, 0, start);
  lisp_c_define_gsubr("subprocess-send", 2, 0, 0, send_text);
  lisp_c_define_gsubr("subprocess-read", 1, 0, 0, read_text);
  lisp_c_define_gsubr("subprocess-signal", 3, 0, 0, send_signal);
  lisp_c_define_gsubr("subprocess-id", 1, 0, 0, process_id);
  lisp_c_define_gsubr("subprocess-set-size", 3, 0, 0, set_size);
  lisp_c_define_gsubr("subprocess-wait", 1, 0, 0, wait_for_any);
  lisp_c_define_gsubr("subprocess-dispatch", 0, 0, 0, dispatch);
}
