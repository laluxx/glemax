#define _GNU_SOURCE
#include "process.h"
#include "lisp.h"
#include "lisp_internal.h"
#include <errno.h>
#include <fcntl.h>
#include <poll.h>
#include <signal.h>
#include <spawn.h>
#include <stdlib.h>
#include <string.h>
#include <sys/wait.h>
#include <unistd.h>

typedef struct {
  char *data;
  size_t length, capacity;
} Text;

/* Append what FD has ready.  False at its end. */
static bool read_some(int fd, Text *text) {
  if (text->capacity - text->length < 4096) {
    text->capacity = text->capacity * 2 + 65536;
    text->data = realloc(text->data, text->capacity);
    if (!text->data)
      abort();
  }
  ssize_t count =
      read(fd, text->data + text->length, text->capacity - text->length);
  if (count > 0)
    text->length += (size_t)count;
  return count > 0 || (count < 0 && (errno == EAGAIN || errno == EINTR));
}

/* The environment, but with a terminal that can do nothing. */
static char **dumb_environment(void) {
  size_t count = 0;
  while (environ[count])
    count++;
  char **copy = malloc((count + 2) * sizeof(*copy));
  if (!copy)
    return NULL;
  size_t used = 0;
  for (size_t i = 0; i < count; i++)
    if (strncmp(environ[i], "TERM=", 5) != 0)
      copy[used++] = environ[i];
  copy[used++] = "TERM=dumb";
  copy[used] = NULL;
  return copy;
}

/* Start COMMAND in a shell.  Its input is INPUT, or empty if NULL; its output
 * and errors come through OUTPUT. */
static pid_t start_shell(const char *command, const char *directory, int *input,
                         int *output) {
  int in[2] = {-1, -1}, out[2];
  if (pipe2(out, O_CLOEXEC) < 0)
    return -1;
  if (input && pipe2(in, O_CLOEXEC) < 0) {
    close(out[0]);
    close(out[1]);
    return -1;
  }
  /* Not `fork', which copies the page tables of the editor: that takes tens of
   * milliseconds once much is loaded. */
  posix_spawn_file_actions_t actions;
  posix_spawnattr_t attributes;
  posix_spawn_file_actions_init(&actions);
  posix_spawnattr_init(&attributes);
  if (input)
    posix_spawn_file_actions_adddup2(&actions, in[0], STDIN_FILENO);
  else
    posix_spawn_file_actions_addopen(&actions, STDIN_FILENO, "/dev/null",
                                     O_RDONLY, 0);
  posix_spawn_file_actions_adddup2(&actions, out[1], STDOUT_FILENO);
  posix_spawn_file_actions_adddup2(&actions, out[1], STDERR_FILENO);
  if (directory)
    posix_spawn_file_actions_addchdir_np(&actions, directory);
  sigset_t defaults;
  sigemptyset(&defaults);
  sigaddset(&defaults, SIGPIPE);
  posix_spawnattr_setsigdefault(&attributes, &defaults);
  posix_spawnattr_setpgroup(&attributes, 0);
  posix_spawnattr_setflags(&attributes,
                           POSIX_SPAWN_SETPGROUP | POSIX_SPAWN_SETSIGDEF);
  char **environment = dumb_environment();
  char *arguments[] = {"sh", "-c", (char *)command, NULL};
  pid_t pid = -1;
  if (!environment || posix_spawn(&pid, "/bin/sh", &actions, &attributes,
                                  arguments, environment) != 0)
    pid = -1;
  free(environment);
  posix_spawnattr_destroy(&attributes);
  posix_spawn_file_actions_destroy(&actions);
  close(out[1]);
  if (input)
    close(in[0]);
  if (pid < 0) {
    close(out[0]);
    if (input)
      close(in[1]);
    return -1;
  }
  *output = out[0];
  fcntl(out[0], F_SETFL, O_NONBLOCK);
  if (input) {
    *input = in[1];
    fcntl(in[1], F_SETFL, O_NONBLOCK);
  }
  return pid;
}

static int exit_status(int status) {
  return WIFEXITED(status) ? WEXITSTATUS(status) : 128 + WTERMSIG(status);
}

static char *optional_string(const char *who, int argument, Lisp value) {
  if (!value || LISP_UNBOUND_P(value) || lisp_nil_p(value))
    return NULL;
  if (!lisp_is_string(value))
    lisp_wrong_type_arg(who, argument, value);
  return strdup(lisp_c_string(value));
}

/* (shell-command--run COMMAND INPUT DIRECTORY): (STATUS . OUTPUT) */
static Lisp run(Lisp command_value, Lisp input_value, Lisp directory_value) {
  char *command = optional_string("shell-command", 1, command_value);
  char *input = optional_string("shell-command", 2, input_value);
  char *directory = optional_string("shell-command", 3, directory_value);
  int to = -1, from = -1;
  pid_t pid =
      start_shell(command ? command : "", directory, input ? &to : NULL, &from);
  free(command);
  free(directory);
  if (pid < 0) {
    free(input);
    lisp_errorf("shell-command", "Cannot start a shell");
  }
  /* A command that doesn't read its input must not kill the editor. */
  void (*previous)(int) = signal(SIGPIPE, SIG_IGN);
  size_t length = input ? strlen(input) : 0, written = 0;
  Text text = {0};
  for (bool open = true; open;) {
    if (to >= 0 && written == length) {
      close(to);
      to = -1;
    }
    struct pollfd fds[2] = {{.fd = from, .events = POLLIN},
                            {.fd = to, .events = POLLOUT}};
    if (poll(fds, to >= 0 ? 2 : 1, -1) < 0 && errno != EINTR)
      break;
    if (to >= 0 && fds[1].revents) {
      ssize_t count = write(to, input + written, length - written);
      if (count > 0)
        written += (size_t)count;
      else if (count < 0 && errno != EAGAIN && errno != EINTR)
        written = length;
    }
    if (fds[0].revents)
      open = read_some(from, &text);
  }
  if (to >= 0)
    close(to);
  close(from);
  signal(SIGPIPE, previous);
  int status = 0;
  while (waitpid(pid, &status, 0) < 0 && errno == EINTR)
    ;
  free(input);
  Lisp code = lisp_from_int(exit_status(status));
  Lisp output = lisp_string_n(text.data ? text.data : "", text.length);
  Lisp result = lisp_cons(code, output);
  lisp_drop(&code);
  lisp_drop(&output);
  free(text.data);
  return result;
}

/// Background

enum { MAX_JOBS = 32 };

static struct Job {
  pid_t pid;
  int output;
} jobs[MAX_JOBS];

/* (shell-command--start COMMAND DIRECTORY): a number for the job */
static Lisp start(Lisp command_value, Lisp directory_value) {
  int slot = 0;
  while (slot < MAX_JOBS && jobs[slot].pid)
    slot++;
  if (slot == MAX_JOBS)
    lisp_errorf("async-shell-command", "Too many background commands");
  char *command = optional_string("async-shell-command", 1, command_value);
  char *directory = optional_string("async-shell-command", 2, directory_value);
  pid_t pid = start_shell(command ? command : "", directory, NULL,
                          &jobs[slot].output);
  free(command);
  free(directory);
  if (pid < 0)
    lisp_errorf("async-shell-command", "Cannot start a shell");
  jobs[slot].pid = pid;
  return lisp_from_int(slot);
}

static struct Job *job(const char *who, Lisp number) {
  int64_t slot = lisp_is_int(number) ? lisp_c_int(number) : -1;
  if (slot < 0 || slot >= MAX_JOBS || !jobs[slot].pid)
    lisp_errorf(who, "No such background command");
  return &jobs[slot];
}

/* (shell-command--read JOB): its new output, or its status once it ended.
 * Never waits. */
static Lisp read_job(Lisp number) {
  struct Job *it = job("shell-command--read", number);
  Text text = {0};
  bool open = true;
  for (size_t before = 1; open && before != text.length && text.length < 1 << 20;) {
    before = text.length;
    open = read_some(it->output, &text);
  }
  if (text.length) {
    Lisp output = lisp_string_n(text.data, text.length);
    free(text.data);
    return output;
  }
  free(text.data);
  int status = 0;
  if (open || waitpid(it->pid, &status, WNOHANG) == 0)
    return LISP_NIL;
  close(it->output);
  it->pid = 0;
  return lisp_from_int(exit_status(status));
}

/* (shell-command--kill JOB) */
static Lisp kill_job(Lisp number) {
  kill(-job("shell-command--kill", number)->pid, SIGTERM);
  return LISP_NIL;
}

void init_process_bindings(void) {
  lisp_c_define_gsubr("shell-command--run", 3, 0, 0, run);
  lisp_c_define_gsubr("shell-command--start", 2, 0, 0, start);
  lisp_c_define_gsubr("shell-command--read", 1, 0, 0, read_job);
  lisp_c_define_gsubr("shell-command--kill", 1, 0, 0, kill_job);
}
