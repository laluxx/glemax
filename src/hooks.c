#include "hooks.h"
#include "buffer.h"
#include "condition.h"
#include "interpret.h"
#include "lisp_internal.h"
#include "minibuf.h"
#include "monad_image.h"
#include "paren.h"
#include <stdio.h>
#include <stdlib.h>
#include <string.h>

static uint64_t self_insert_skips;

/* The function of a mode calls that of its parent.  Hooks wait for the
 * outermost one to be done. */
static int modes_entered;


void hooks_reset_profile(void) { self_insert_skips = 0; }
uint64_t hooks_self_insert_skips(void) { return self_insert_skips; }

/// Values

/* The owned functions of the hook NAME in the current buffer, nil if there are
 * none.  This runs for every key. */
static Lisp hook_functions(const char *name) {
  if (glemax_monad_image_binding_is_nil(lisp_monad_image(), name))
    return lisp_own(LISP_NIL);
  bool bound = false;
  Lisp value = lisp_lookup(name, &bound);
  if (bound && (lisp_is_cons(value) || lisp_nil_p(value)))
    return value;
  if (!bound) {
    lisp_drop(&value);
    return lisp_own(LISP_NIL);
  }
  Lisp list = lisp_cons(value, LISP_NIL); /* Just one function */
  lisp_drop(&value);
  return list;
}

/* Those shared by all buffers. */
static Lisp shared_functions(Lisp hook) {
  Lisp value = default_value(hook);
  if (lisp_is_cons(value) || lisp_nil_p(value))
    return value;
  Lisp list = lisp_cons(value, LISP_NIL);
  lisp_drop(&value);
  return list;
}

static bool is_shared_mark(Lisp entry) {
  return monad_value_kind(entry) == MONAD_VALUE_BOOL ||
         (lisp_is_symbol(entry) && strcmp(lisp_symbol_name(entry), "t") == 0);
}

static const char *function_name(Lisp function) {
  if (lisp_is_symbol(function))
    return lisp_symbol_name(function);
  const char *name = NULL;
  size_t minimum, maximum;
  monad_error_t error = {0};
  if (!lisp_is_procedure(function) ||
      monad_value_procedure_info(function, &name, &minimum, &maximum, &error) !=
          MONAD_OK)
    return NULL;
  return name && *name && *name != '<' ? name : NULL;
}

static bool same_function(Lisp a, Lisp b) {
  if (is_shared_mark(a) || is_shared_mark(b))
    return is_shared_mark(a) && is_shared_mark(b);
  const char *left = function_name(a), *right = function_name(b);
  return left && right ? strcmp(left, right) == 0 : lisp_eq(a, b);
}

/* LIST without FUNCTION. */
static Lisp without(Lisp function, Lisp list) {
  Lisp reversed = lisp_own(LISP_NIL);
  for (Lisp at = list; lisp_is_cons(at); at = lisp_cdr_borrowed(at)) {
    Lisp entry = lisp_car_borrowed(at);
    if (same_function(function, entry))
      continue;
    Lisp longer = lisp_cons(entry, reversed);
    lisp_drop(&reversed);
    reversed = longer;
  }
  Lisp result = lisp_reverse(reversed);
  lisp_drop(&reversed);
  return result;
}

static bool contains(Lisp function, Lisp list) {
  for (Lisp at = list; lisp_is_cons(at); at = lisp_cdr_borrowed(at))
    if (same_function(function, lisp_car_borrowed(at)))
      return true;
  return false;
}

/// Running

typedef struct Run {
  const char *hook;
  size_t count;
  const Lisp *arguments;
  bool guarded; /* Show errors instead of signalling them */
  enum { ALL, UNTIL_SUCCESS, UNTIL_FAILURE } until;
} Run;

/* Emacs takes these off a hook that would fail again at every key. */
static bool runs_all_the_time(const char *hook) {
  return strcmp(hook, "pre-command-hook") == 0 ||
         strcmp(hook, "post-command-hook") == 0 ||
         strcmp(hook, "before-change-functions") == 0 ||
         strcmp(hook, "after-change-functions") == 0;
}

static void remove_function(Lisp hook, Lisp function, bool local);

static void report(const Run *run, Lisp function) {
  char *message_text = condition_take_host_error();
  const char *name = function_name(function);
  message("Error in %s (%s): %s", run->hook, name ? name : "a function",
          message_text ? message_text : "error");
  free(message_text);
  if (!runs_all_the_time(run->hook))
    return;
  Lisp hook = lisp_symbol(run->hook);
  remove_function(hook, function, false);
  if (current_buffer && local_variable_p(hook, current_buffer))
    remove_function(hook, function, true);
  lisp_drop(&hook);
}

static Lisp call_function(Lisp function, const Run *run) {
  if (lisp_is_procedure(function))
    return lisp_call(function, run->count, run->arguments);
  bool bound = false;
  Lisp value = lisp_is_symbol(function)
                   ? lisp_symbol_value(function, &bound)
                   : NULL;
  if (!bound || !lisp_is_procedure(value)) {
    lisp_drop(&value);
    Lisp data = lisp_cons(function, LISP_NIL);
    char text[256];
    const char *name = function_name(function);
    snprintf(text, sizeof(text), "Symbol’s function definition is void: %s",
             name ? name : "?");
    lisp_throw_with_message("void-function", data, strdup(text));
  }
  Lisp result = lisp_call(value, run->count, run->arguments);
  lisp_drop(&value);
  return result;
}

/* NULL if FUNCTION has signalled an error. */
static Lisp call_guarded(Lisp function, const Run *run) {
  Lisp volatile value = NULL;
  LISP_PROTECT(
      frame, { value = call_function(function, run); },
      { report(run, function); });
  return value;
}

/* Run FUNCTIONS, setting *RESULT to what the last one returned.  False when
 * the rest is not to run. */
static bool run_functions(Lisp functions, const Run *run, Lisp *result) {
  for (Lisp at = functions; lisp_is_cons(at); at = lisp_cdr_borrowed(at)) {
    Lisp function = lisp_car_borrowed(at);
    if (is_shared_mark(function)) {
      Lisp hook = lisp_symbol(run->hook);
      Lisp shared = shared_functions(hook);
      lisp_drop(&hook);
      /* A `t' in there would never end. */
      Lisp rest = without(function, shared);
      lisp_drop(&shared);
      bool more = run_functions(rest, run, result);
      lisp_drop(&rest);
      if (!more)
        return false;
      continue;
    }
    Lisp value = run->guarded ? call_guarded(function, run)
                              : call_function(function, run);
    if (!value)
      continue; /* It failed */
    lisp_drop(result);
    *result = value;
    if (run->until != ALL &&
        lisp_is_true(*result) == (run->until == UNTIL_SUCCESS))
      return false;
  }
  return true;
}

static Lisp run_all(const Run *run) {
  Lisp functions = hook_functions(run->hook);
  Lisp result = lisp_own(run->until == UNTIL_FAILURE ? LISP_T : LISP_NIL);
  if (lisp_is_cons(functions))
    run_functions(functions, run, &result);
  lisp_drop(&functions);
  return result;
}

void run_hook(const char *name) {
  if (strcmp(name, "post-command-hook") == 0) {
    modes_entered = 0; /* Even if one has failed */
    /* The native highlighter works as if it was on this hook. */
    if (show_paren_native_enabled())
      update_show_paren_native();
    else
      clear_show_paren_native();
  } else if (strcmp(name, "post-self-insert-hook") == 0 &&
             glemax_monad_image_binding_is_nil(lisp_monad_image(), name)) {
    self_insert_skips++;
    return;
  }
  Lisp result = run_all(&(Run){.hook = name, .guarded = true});
  lisp_drop(&result);
}

void run_hook1(const char *name, Lisp argument) {
  Lisp result = run_all(&(Run){
      .hook = name, .count = 1, .arguments = &argument, .guarded = true});
  lisp_drop(&result);
}

void run_hook2(const char *name, Lisp first, Lisp second) {
  Lisp arguments[] = {first, second};
  Lisp result = run_all(&(Run){
      .hook = name, .count = 2, .arguments = arguments, .guarded = true});
  lisp_drop(&result);
}

void run_hook3(const char *name, Lisp first, Lisp second, Lisp third) {
  Lisp arguments[] = {first, second, third};
  Lisp result = run_all(&(Run){
      .hook = name, .count = 3, .arguments = arguments, .guarded = true});
  lisp_drop(&result);
}

bool run_hook_until_failure(const char *name) {
  Lisp result =
      run_all(&(Run){.hook = name, .guarded = true, .until = UNTIL_FAILURE});
  bool success = lisp_is_true(result);
  lisp_drop(&result);
  return success;
}

/// Major modes

static void run_hooks_of_mode(Lisp mode) {
  Lisp property = lisp_symbol("derived-mode-parent");
  Lisp parent = lisp_object_property(mode, property);
  lisp_drop(&property);
  if (lisp_is_symbol(parent) && !lisp_nil_p(parent) && !lisp_eq(parent, mode))
    run_hooks_of_mode(parent);
  lisp_drop(&parent);
  char hook[256];
  snprintf(hook, sizeof(hook), "%s-hook", lisp_symbol_name(mode));
  run_hook(hook);
}

static Lisp mode_begin(void) {
  if (modes_entered++ == 0)
    run_hook("change-major-mode-hook");
  return lisp_own(LISP_NIL);
}

static Lisp mode_end(Lisp mode) {
  if (--modes_entered > 0)
    return lisp_own(LISP_NIL);
  modes_entered = 0;
  run_hooks_of_mode(mode);
  run_hook("after-change-major-mode-hook");
  return lisp_own(LISP_NIL);
}

/// Lisp

static void require_hook(const char *who, Lisp hook) {
  if (!lisp_is_symbol(hook))
    lisp_wrong_type_arg(who, 1, hook);
}

static Lisp run_hooks(Lisp hooks) {
  if (lisp_is_symbol(hooks) && !lisp_nil_p(hooks))
    return run_all(&(Run){.hook = lisp_symbol_name(hooks)});
  for (; lisp_is_cons(hooks); hooks = lisp_cdr_borrowed(hooks)) {
    Lisp hook = lisp_car_borrowed(hooks);
    require_hook("run-hooks", hook);
    Lisp result = run_all(&(Run){.hook = lisp_symbol_name(hook)});
    lisp_drop(&result);
  }
  return lisp_own(LISP_NIL);
}

static Lisp run_with(const char *who, int until, Lisp hook, Lisp rest) {
  enum { MAX_ARGUMENTS = 16 };
  require_hook(who, hook);
  Lisp arguments[MAX_ARGUMENTS];
  size_t count = 0;
  for (; lisp_is_cons(rest) && count < MAX_ARGUMENTS;
       rest = lisp_cdr_borrowed(rest))
    arguments[count++] = lisp_car_borrowed(rest);
  return run_all(&(Run){.hook = lisp_symbol_name(hook),
                        .count = count,
                        .arguments = arguments,
                        .until = until});
}
static Lisp run_hook_with_args(Lisp hook, Lisp rest) {
  Lisp result = run_with("run-hook-with-args", ALL, hook, rest);
  lisp_drop(&result);
  return lisp_own(LISP_NIL);
}
static Lisp run_until_success(Lisp hook, Lisp rest) {
  return run_with("run-hook-with-args-until-success", UNTIL_SUCCESS, hook,
                  rest);
}
static Lisp run_until_failure(Lisp hook, Lisp rest) {
  return run_with("run-hook-with-args-until-failure", UNTIL_FAILURE, hook,
                  rest);
}

/* As in Emacs, adding to a hook that nobody has defined yet defines it. */
static void define_hook(const char *name) {
  bool bound = false;
  Lisp value = lisp_lookup(name, &bound);
  lisp_drop(&value);
  if (bound || glemax_monad_image_binding_exists(lisp_monad_image(), name))
    return;
  if (interpret_define_variable(name, LISP_NIL))
    return;
  char form[256];
  if (snprintf(form, sizeof(form), "(define %s nil)", name) < (int)sizeof(form))
    lisp_monad_eval_quiet(form);
}

static Lisp own_functions(Lisp hook, bool local) {
  if (!local)
    return shared_functions(hook);
  if (!local_variable_p(hook, current_buffer)) {
    Lisp mark = lisp_symbol("t");
    Lisp list = lisp_cons(mark, LISP_NIL);
    lisp_drop(&mark);
    return list;
  }
  return hook_functions(lisp_symbol_name(hook));
}

static void set_functions(Lisp hook, Lisp functions, bool local) {
  if (local)
    buffer_set(hook, functions, current_buffer);
  else
    set_default(hook, functions);
}

static bool wanted(Lisp argument) {
  return argument && !LISP_UNBOUND_P(argument) && lisp_is_true(argument);
}

static Lisp add_hook(Lisp hook, Lisp function, Lisp depth, Lisp local) {
  require_hook("add-hook", hook);
  define_hook(lisp_symbol_name(hook));
  Lisp functions = own_functions(hook, wanted(local));
  if (!contains(function, functions)) {
    bool last = wanted(depth) &&
                !(lisp_is_number(depth) && lisp_to_double(depth) <= 0);
    Lisp longer;
    if (last) {
      Lisp reversed = lisp_reverse(functions);
      Lisp with = lisp_cons(function, reversed);
      longer = lisp_reverse(with);
      lisp_drop(&reversed);
      lisp_drop(&with);
    } else {
      longer = lisp_cons(function, functions);
    }
    set_functions(hook, longer, wanted(local));
    lisp_drop(&longer);
  }
  lisp_drop(&functions);
  return lisp_own(LISP_NIL);
}

static void remove_function(Lisp hook, Lisp function, bool local) {
  Lisp functions = own_functions(hook, local);
  if (contains(function, functions)) {
    Lisp shorter = without(function, functions);
    set_functions(hook, shorter, local);
    lisp_drop(&shorter);
  }
  lisp_drop(&functions);
}

static Lisp remove_hook(Lisp hook, Lisp function, Lisp local) {
  require_hook("remove-hook", hook);
  bool own = wanted(local);
  bool bound = false;
  Lisp value = lisp_lookup(lisp_symbol_name(hook), &bound);
  lisp_drop(&value);
  if (bound && (!own || local_variable_p(hook, current_buffer)))
    remove_function(hook, function, own);
  return lisp_own(LISP_NIL);
}

void init_hook_bindings(void) {
  lisp_c_define_gsubr("derived-mode--begin", 0, 0, 0, mode_begin);
  lisp_c_define_gsubr("derived-mode--end", 1, 0, 0, mode_end);
  lisp_c_define_gsubr("run-hooks", 0, 0, 1, run_hooks);
  lisp_c_define_gsubr("run-hook-with-args", 1, 0, 1, run_hook_with_args);
  lisp_c_define_gsubr("run-hook-with-args-until-success", 1, 0, 1,
                      run_until_success);
  lisp_c_define_gsubr("run-hook-with-args-until-failure", 1, 0, 1,
                      run_until_failure);
  lisp_c_define_gsubr("add-hook", 2, 2, 0, add_hook);
  lisp_c_define_gsubr("remove-hook", 2, 1, 0, remove_hook);
}
