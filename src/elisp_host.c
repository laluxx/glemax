#define _GNU_SOURCE
#include "elisp_host.h"
#include "buffer.h"
#include "elisp.h"
#include "faces.h"
#include "interpret.h"
#include "lisp.h"
#include "lisp_internal.h"
#include "textprop.h"
#include <fcntl.h>
#include <math.h>
#include <spawn.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#include <unistd.h>

extern char **environ;

/// Evaluation

Lisp elisp_evaluate(const char *plain) {
  Lisp value = NULL;
  if (interpret_value(plain, &value))
    return value;
  /* Compiled code only says whether it worked. */
  char *assignment = NULL;
  if (asprintf(&assignment, "(setq elisp--value (progn %s\n))", plain) < 0)
    abort();
  char *error = lisp_eval_string_protected(assignment, NULL);
  free(assignment);
  if (error)
    lisp_throw_with_message("error", lisp_list1(lisp_string(error)), error);
  bool found;
  return lisp_lookup("elisp--value", &found);
}

char *elisp_evaluate_protected(const char *plain, Lisp *value) {
  char *error = NULL;
  LISP_PROTECT(frame, { *value = elisp_evaluate(plain); },
               { error = lisp_take_error(); });
  return error;
}

/* (elisp--expanding-p) */
static Lisp expanding_p(void) { return lisp_from_bool(elisp_expanding()); }

/* The value of FORM, data of Emacs Lisp: (eval FORM &optional LEXICAL) */
static Lisp eval(Lisp form, Lisp lexical) {
  (void)lexical;
  if (!lisp_is_cons(form) && !lisp_is_symbol(form))
    return lisp_own(form);
  char *text = lisp_write_to_string(form);
  char *error = NULL, *plain = elisp_expand(text, &error);
  free(text);
  if (!plain) {
    char message[512];
    snprintf(message, sizeof(message), "%s", error ? error : "invalid form");
    free(error);
    lisp_errorf("eval", "%s", message);
  }
  Lisp value = elisp_evaluate(plain);
  free(plain);
  return value;
}

static Lisp macroexpand(Lisp form, Lisp environment) {
  (void)environment;
  char *text = lisp_write_to_string(form);
  char *error = NULL, *plain = elisp_expand(text, &error);
  free(text);
  if (!plain)
    lisp_throw_with_message("error", lisp_list1(lisp_string(error)), error);
  Lisp result = lisp_string(plain);
  free(plain);
  return result;
}

static Lisp print_out(Lisp text) {
  fputs(lisp_c_string(text), stdout);
  fflush(stdout);
  return lisp_own(LISP_NIL);
}

/// Text

static Lisp face_known_p(Lisp face) {
  return lisp_bool(lisp_is_symbol(face) &&
                   face_id_from_name(lisp_symbol_name(face)) >= 0);
}

/// Numbers

static double number(const char *function, Lisp value) {
  if (!lisp_is_number(value))
    lisp_wrong_type_arg(function, 1, value);
  return lisp_c_double(value);
}
static Lisp logarithm(Lisp value, Lisp base) {
  double of = log(number("log", value));
  return lisp_float(base && lisp_is_number(base) ? of / log(lisp_c_double(base))
                                                 : of);
}
/* What Emacs writes as 1.0e+INF, -1.0e+INF, or 0.0e+NaN: 1, -1, or 0 */
static Lisp infinity(Lisp sign) {
  double of = number("elisp--infinity", sign);
  return lisp_float(of == 0 ? (double)NAN : of * (double)INFINITY);
}
static Lisp exponential(Lisp value) {
  return lisp_float(exp(number("exp", value)));
}
static Lisp sine(Lisp value) { return lisp_float(sin(number("sin", value))); }
static Lisp cosine(Lisp value) { return lisp_float(cos(number("cos", value))); }
static Lisp tangent(Lisp value) { return lisp_float(tan(number("tan", value))); }

/// Processes

/* (start-detached-process (PROGRAM ARGUMENT...)): it outlives the editor. */
static Lisp start_detached_process(Lisp words) {
  char *arguments[64] = {"setsid", "-f"};
  int count = 2;
  for (Lisp at = words; lisp_is_cons(at) && count < 63;
       at = lisp_cdr_borrowed(at))
    if (lisp_is_string(lisp_car_borrowed(at)))
      arguments[count++] = (char *)lisp_c_string(lisp_car_borrowed(at));
  posix_spawn_file_actions_t actions;
  posix_spawn_file_actions_init(&actions);
  posix_spawn_file_actions_addopen(&actions, 0, "/dev/null", O_RDONLY, 0);
  posix_spawn_file_actions_addopen(&actions, 1, "/dev/null", O_WRONLY, 0);
  posix_spawn_file_actions_addopen(&actions, 2, "/dev/null", O_WRONLY, 0);
  pid_t pid;
  int failed =
      posix_spawnp(&pid, "setsid", &actions, NULL, arguments, environ);
  posix_spawn_file_actions_destroy(&actions);
  return lisp_bool(!failed);
}

void init_elisp_host_bindings(void) {
  static const struct {
    const char *name;
    int required, optional;
    void *function;
  } functions[] = {
      {"eval", 1, 1, eval},
      {"elisp--expanding-p", 0, 0, expanding_p},
      {"macroexpand-to-string", 1, 1, macroexpand},
      {"elisp--print-out", 1, 0, print_out},
      {"face-known-p", 1, 0, face_known_p},
      {"log", 1, 1, logarithm},
      {"exp", 1, 0, exponential},
      {"elisp--infinity", 1, 0, infinity},
      {"sin", 1, 0, sine},
      {"cos", 1, 0, cosine},
      {"tan", 1, 0, tangent},
      {"start-detached-process", 1, 0, start_detached_process},
  };
  for (size_t i = 0; i < sizeof(functions) / sizeof(*functions); i++)
    lisp_c_define_gsubr(functions[i].name, functions[i].required,
                        functions[i].optional, 0, functions[i].function);
}
