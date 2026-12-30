#define _GNU_SOURCE
#include "elisp_internal.h"
#include <stdio.h>
#include <stdlib.h>
#include <string.h>

/* The macros of Emacs, cl-lib and pcase, as functions from forms to forms. */

/// Macros that only rearrange their arguments

/* $1 is the first argument and $@2 all from the second on. */
static const struct {
  const char *name;
  int arguments; /* At least */
  const char *expansion;
} templates[] = {
    {"prog2", 2, "(progn $1 (prog1 $2 $@3))"},
    {"push", 2, "(setf $2 (cons $1 $2))"},
    {"cl-pushnew", 2,
     "(let ((new# $1)) (unless (member new# $2) (setf $2 (cons new# $2))) $2)"},
    {"pop", 1, "(prog1 (car $1) (setf $1 (cdr $1)))"},
    {"cl-callf", 2, "(setf $2 (funcall $1 $2 $@3))"},
    {"cl-callf2", 3, "(setf $3 (funcall $1 $2 $3 $@4))"},
    {"with-current-buffer-window", 3,
     "(let ((buffer# (elisp--temp-buffer $1))) (dlet ((standard-output "
     "buffer#)) (prog1 (with-current-buffer buffer# $@4) "
     "(elisp--show-temp-buffer buffer# $2))))"},
    {"add-to-list", 2, "(elisp--add-to-list $1 $2 $@3)"},
    {"defsubst", 2, "(defun $1 $2 $@3)"},
    {"define-inline", 2, "(defun $1 $2 $@3)"},
    {"defvar-local", 2,
     "(progn (defvar $1 $2 $@3) (make-variable-buffer-local '$1))"},
    {"bound-and-true-p", 1, "(and (boundp '$1) (symbol-value '$1))"},
    {"with-no-warnings", 0, "(progn $@1)"},
    {"with-suppressed-warnings", 1, "(progn $@2)"},
    {"while-no-input", 0, "(progn $@1)"},
    {"with-syntax-table", 1,
     "(let ((old# (syntax-table))) (unwind-protect (progn (set-syntax-table $1)"
     " $@2) (set-syntax-table old#)))"},
    {"with-silent-modifications", 0,
     "(let ((old# (buffer-modified-p)) (undo# buffer-undo-list) "
     "(inhibit-read-only t)) (setq buffer-undo-list t) (unwind-protect "
     "(progn $@1) (setq buffer-undo-list undo#) "
     "(unless old# (restore-buffer-modified-p nil))))"},
    {"save-current-buffer", 0, "(with-current-buffer (current-buffer) $@1)"},
    {"save-selected-window", 0,
     "(let ((old# (selected-window))) (unwind-protect (progn $@1) "
     "(when (window-live-p old#) (select-window old#))))"},
    {"with-selected-window", 1,
     "(save-selected-window (select-window $1) $@2)"},
    {"with-demoted-errors", 1,
     "(condition-case error# (progn $@2) (error (message $1 error#) nil))"},
    {"ignore-error", 1, "(condition-case nil (progn $@2) ($1 nil))"},
    {"with-output-to-temp-buffer", 1,
     "(let ((buffer# (elisp--temp-buffer $1))) (dlet ((standard-output "
     "buffer#)) (prog1 (progn $@2) (elisp--show-temp-buffer buffer#))))"},
    {"with-help-window", 1, 
     "(with-output-to-temp-buffer $1 "
     "(with-current-buffer standard-output $@2))"},
    {"with-output-to-string", 0,
     "(let ((buffer# (generate-new-buffer \" *string-output*\" t))) "
     "(unwind-protect (progn (dlet ((standard-output buffer#)) $@1) "
     "(with-current-buffer buffer# (buffer-string))) (kill-buffer buffer#)))"},
    {"with-eval-after-load", 1, "(elisp--after-load $1 (lambda () $@2))"},
    {"combine-after-change-calls", 0, "(progn $@1)"},
    {"combine-change-calls", 2, "(progn $@3)"},
    {"with-local-quit", 0, "(progn $@1)"},
    {"cl-progv", 2,
     "(let* ((names# $1) (values# $2) (old# (mapcar (lambda (name#) "
     "(cons name# (and (boundp name#) (symbol-value name#)))) names#))) "
     "(unwind-protect (progn (while names# (set (car names#) (car values#)) "
     "(setq names# (cdr names#)) (setq values# (cdr values#))) $@3) "
     "(dolist (each# old#) (set (car each#) (cdr each#)))))"},
    {"atomic-change-group", 0,
     "(let ((group# (prepare-change-group)) (done# nil)) (unwind-protect "
     "(progn (activate-change-group group#) (prog1 (progn $@1) "
     "(setq done# t))) (if done# (accept-change-group group#) "
     "(cancel-change-group group#))))"},
    {"with-memoization", 1, "(or $1 (setf $1 (progn $@2)))"},
    {"cl-assert", 1,
     "(unless $1 (signal 'cl-assertion-failed (list '$1)))"},
    {"cl-check-type", 2, "nil"},
    {"cl-return", 0, "(throw 'cl-block-nil (progn $@1))"},
    {"cl-function", 1, "$1"},
    {"cl-destructuring-bind", 2,
     "(let ((list# $2)) (elisp-bind-list $1 list# $@3))"},
    {"cl-incf", 1, "(incf $1 $@2)"},
    {"cl-decf", 1, "(decf $1 $@2)"},
    {"cl-ecase", 1, "(cl-case $1 $@2 (t (error \"No clause for %S\" $1)))"},
    {"cl-letf*", 1, "(cl-letf $1 $@2)"},
    {"cl-dolist", 1, "(catch 'cl-block-nil (dolist $1 $@2))"},
    {"cl-dotimes", 1, "(catch 'cl-block-nil (dotimes $1 $@2))"},
    {"pcase-exhaustive", 1, "(pcase $1 $@2 (_ (error \"No clause for %S\" $1)))"},
    {"pcase-let", 1, "(pcase-let* $1 $@2)"},
    {"pcase-setq", 2, "(elisp-pcase-assign $1 $2)"},
    {"pcase-dolist", 1, "(elisp-pcase-dolist $1 $@2)"},
    {"when-let", 1, "(when-let* $1 $@2)"},
    {"if-let", 2, "(if-let* $1 $2 $@3)"},
    {"when-let*", 1, "(if-let* $1 (progn $@2))"},
    {"and-let*", 1, "(if-let* $1 (progn t $@2))"},
    {"while-let", 1,
     "(let ((go# t)) (while go# (if-let* $1 (progn $@2) (setq go# nil))))"},
    {"named-let", 2, "(elisp-named-let $1 $2 $@3)"},
    {"define-obsolete-function-alias", 2, "(defalias $1 $2)"},
    {"define-obsolete-variable-alias", 2, "(defvaralias $1 $2)"},
    {"make-obsolete", 1, "nil"},
    {"make-obsolete-variable", 1, "nil"},
    {"define-icon", 1, "(elisp--define-icon '$1 '$3)"},
    {"defvar-keymap", 1, "(elisp-keymap $1 $@2)"},
    {"setq-default", 2, "(set-default '$1 $2)"},
    {"easy-menu-define", 1, "nil"},
    {"oref", 2, "(slot-value $1 '$2)"},
    {"oset", 3, "(set-slot-value $1 '$2 $3)"},
    {"condition-case-unless-debug", 2, "(condition-case $1 $2 $@3)"},
    {"minibuffer-with-setup-hook", 1,
     "(elisp--with-setup-hook $1 (lambda () $@2))"},
    {"setopt", 2, "(customize-set-variable '$1 $2)"},
    {"with-connection-local-variables", 0, "(progn $@1)"},
    {"with-connection-local-variables-1", 0, "(progn $@1)"},
    {"add-function", 3, "(elisp--add-function $1 (elisp-function-place $2) $3)"},
    {"remove-function", 2,
     "(elisp--remove-function (elisp-function-place $1) $2)"},
    {"cl-with-gensyms", 1, "(elisp-with-symbols $1 $@2)"},
    {"with-undo-amalgamate", 0,
     "(let ((group# (prepare-change-group))) (unwind-protect (progn "
     "(activate-change-group group#) $@1) (accept-change-group group#) "
     "(undo-amalgamate-change-group group#)))"},
    {"without-restriction", 0, "(save-restriction (widen) $@1)"},
    {"with-restriction", 2, "(save-restriction (narrow-to-region $1 $2) $@3)"},
};

/// Small ones

static Node *setq_local(Node *form) {
  Node *result = node_nil();
  for (int i = 1; i + 1 < form->count; i += 2)
    result = node_append(
        result, TEMPLATE("(progn (make-local-variable '$1) (setq $1 $2))",
                         form->items[i], form->items[i + 1]));
  return node_progn(result);
}

/* What `add-function' may change: (local VARIABLE), (var VARIABLE), VARIABLE */
static Node *function_place(Node *form) {
  Node *place = form->items[1];
  if (node_is_call(place, "local"))
    return TEMPLATE("(list $1 t)", place->items[1]);
  if (node_is_call(place, "var"))
    return TEMPLATE("(list '$1 nil)", place->items[1]);
  if (node_is_call(place, "symbol-function"))
    return TEMPLATE("(list $1 'function)", place->items[1]);
  if (place->kind == NODE_LIST)
    return TEMPLATE("(list (lambda () $1) (lambda (value#) (setf $1 value#)))",
                    place);
  return TEMPLATE("(list '$1 nil)", place);
}

static Node *with_symbols(Node *form) {
  Node *bindings = node_nil();
  for (int i = 0; i < form->items[1]->count; i++)
    bindings = node_append(bindings, TEMPLATE("($1 (gensym '$1))",
                                              form->items[1]->items[i]));
  return TEMPLATE("(let $1 $@2)", bindings, node_rest(form, 2));
}

static Node *step(Node *form, const char *operator) {
  Node *by = form->count > 2 ? form->items[2] : node_number(1);
  return TEMPLATE("(setf $1 ($2 $1 $3))", form->items[1],
                  node_symbol(operator), by);
}
static Node *incf(Node *form) { return step(form, "+"); }
static Node *decf(Node *form) { return step(form, "-"); }

/* (if-let* ((VARIABLE VALUE) | (VALUE) | VARIABLE...) THEN ELSE...) */
static Node *if_let(Node *form) {
  Node *bindings = form->items[1];
  if (bindings->kind == NODE_LIST && bindings->items[0]->kind == NODE_SYMBOL &&
      bindings->count == 2 && bindings->items[1]->kind == NODE_LIST)
    bindings = node_list(1, &bindings); /* The old (VARIABLE VALUE) */
  Node *names = node_nil(), *tests = node_list(1, (Node *[]){
                                                      node_symbol("and")});
  for (int i = 0; i < bindings->count; i++) {
    Node *binding = bindings->items[i];
    if (binding->kind != NODE_LIST || binding->count == 1) {
      node_append(tests,
                  binding->kind == NODE_LIST ? binding->items[0] : binding);
    } else if (node_is(binding->items[0], "_")) {
      node_append(tests, binding->items[1]);
    } else {
      names = node_append(names, binding->items[0]);
      node_append(tests, TEMPLATE("(setq $1 $2)", binding->items[0],
                                  binding->items[1]));
    }
  }
  return TEMPLATE("(let $1 (if $2 $3 $@4))", names, tests, form->items[2],
                  node_rest(form, 3));
}

static Node *cl_case(Node *form) {
  Node *result = node_list(1, (Node *[]){node_symbol("cond")});
  Node *value = node_unique("value");
  for (int i = 2; i < form->count; i++) {
    Node *clause = form->items[i], *key = clause->items[0];
    Node *body = clause->count > 1 ? node_rest(clause, 1)
                                   : node_list(1, (Node *[]){node_nil()});
    Node *test = node_is(key, "t") || node_is(key, "otherwise")
                     ? node_symbol("t")
                 : key->kind == NODE_LIST
                     ? TEMPLATE("(memql $1 '$2)", value, key)
                     : TEMPLATE("(eql $1 '$2)", value, key);
    node_append(result, TEMPLATE("($1 $@2)", test, body));
  }
  return TEMPLATE("(let (($1 $2)) $3)", value, form->items[1], result);
}

static Node *named_let(Node *form) {
  Node *names = node_nil(), *values = node_nil();
  for (int i = 0; i < form->items[2]->count; i++) {
    Node *binding = form->items[2]->items[i];
    names = node_append(names, binding->items[0]);
    values = node_append(values, binding->items[1]);
  }
  return TEMPLATE("(cl-labels (($1 $2 $@3)) ($1 $@4))", form->items[1], names,
                  node_rest(form, 3), values);
}

static Node *cl_letf(Node *form) {
  Node *outer = node_nil(), *set = node_nil(), *restore = node_nil();
  for (int i = 0; i < form->items[1]->count; i++) {
    Node *binding = form->items[1]->items[i], *place = binding->items[0];
    Node *old = node_unique("old");
    outer = node_append(outer, TEMPLATE("($1 $2)", old, place));
    if (binding->count > 1)
      set = node_append(set,
                        TEMPLATE("(setf $1 $2)", place, binding->items[1]));
    restore = node_append(restore, TEMPLATE("(setf $1 $2)", place, old));
  }
  return TEMPLATE("(let $1 (unwind-protect (progn $@2 $@3) $@4))", outer, set,
                  node_rest(form, 2), restore);
}

/* (defface NAME SPEC DOC [KEYWORD VALUE]...) */
static Node *defface(Node *form) {
  return TEMPLATE("(elisp--defface '$1 $2 $3)", form->items[1],
                  form->items[2],
                  form->count > 3 ? form->items[3] : node_nil());
}

/* (defvar-keymap NAME [:doc DOC | :parent MAP ...] KEY DEFINITION...) */
static Node *defvar_keymap(Node *form) {
  Node *doc = node_nil(), *arguments = node_nil();
  for (int i = 2; i + 1 < form->count; i += 2) {
    if (node_is(form->items[i], ":doc")) {
      doc = form->items[i + 1];
    } else if (!node_is(form->items[i], ":repeat")) {
      arguments = node_append(arguments, form->items[i]);
      arguments = node_append(arguments, form->items[i + 1]);
    }
  }
  if (node_is_nil(doc))
    return TEMPLATE("(defvar $1 (define-keymap $@2))", form->items[1],
                    arguments);
  return TEMPLATE("(defvar $1 (define-keymap $@2) $3)", form->items[1],
                  arguments, doc);
}

/* Take PARAMETERS, a list with sublists, from the list VALUE. */
static Node *bind_list(Node *parameters, Node *value, Node *bindings) {
  Node *rest = node_unique("rest");
  bindings = node_append(bindings, TEMPLATE("($1 $2)", rest, value));
  bool keys = false;
  for (int i = 0; i < parameters->count; i++) {
    Node *parameter = parameters->items[i];
    if (node_is(parameter, "&optional") || node_is(parameter, "&aux")) {
      continue;
    } else if (node_is(parameter, "&key")) {
      keys = true;
    } else if (node_is(parameter, "&allow-other-keys")) {
      continue;
    } else if (node_is(parameter, "&rest") || node_is(parameter, "&body")) {
      bindings = node_append(
          bindings, TEMPLATE("($1 $2)", parameters->items[++i], rest));
    } else {
      Node *name = parameter, *standard = NULL;
      bool optional = false;
      for (int j = 0; j < i; j++)
        optional |= node_is(parameters->items[j], "&optional");
      if (parameter->kind == NODE_LIST && (keys || optional)) {
        name = parameter->items[0];
        standard = parameter->count > 1 ? parameter->items[1] : NULL;
      }
      Node *key = NULL;
      if (keys) {
        if (name->kind == NODE_LIST) { /* ((:key variable) standard) */
          key = name->items[0];
          name = name->items[1];
        } else {
          key = node_format(":%s", name->text);
        }
      }
      Node *found = keys ? TEMPLATE("(plist-get $1 $2)", rest, key)
                         : TEMPLATE("(car $1)", rest);
      if (standard)
        found = keys ? TEMPLATE("(if (plist-member $1 $2) $3 $4)", rest, key,
                                found, standard)
                     : TEMPLATE("(if $1 $2 $3)", rest, found, standard);
      if (name->kind == NODE_LIST)
        bindings = bind_list(name, found, bindings);
      else
        bindings = node_append(bindings, TEMPLATE("($1 $2)", name, found));
      if (!keys)
        bindings = node_append(bindings,
                               TEMPLATE("($1 (cdr $1))", rest));
    }
  }
  if (parameters->tail)
    bindings =
        node_append(bindings, TEMPLATE("($1 $2)", parameters->tail, rest));
  return bindings;
}

/* (elisp-bind-list PARAMETERS VALUE BODY...) */
static Node *bind_list_form(Node *form) {
  return TEMPLATE("(let* $1 $@2)",
                  bind_list(form->items[1], form->items[2], node_nil()),
                  node_rest(form, 3));
}

/* (cl-defun NAME PARAMETERS BODY...): with &key and default values. */
static Node *cl_defun(Node *form) {
  Node *plain = node_nil(), *parameters = form->items[2];
  int from = parameters->count;
  bool optional = false, special = false;
  for (int i = 0; i < parameters->count; i++) {
    Node *parameter = parameters->items[i];
    if (node_is(parameter, "&key") || node_is(parameter, "&aux")) {
      from = i;
      special = true;
      break;
    }
    optional |= node_is(parameter, "&optional");
    if (parameter->kind == NODE_LIST && from == parameters->count)
      special = true;
  }
  Node *bindings = node_nil();
  for (int i = 0; i < from; i++) {
    Node *parameter = parameters->items[i];
    if (parameter->kind != NODE_LIST) {
      plain = node_append(plain, parameter);
    } else if (optional) {
      plain = node_append(plain, parameter->items[0]);
      if (parameter->count > 1)
        bindings = node_append(
            bindings, TEMPLATE("($1 (or $1 $2))", parameter->items[0],
                               parameter->items[1]));
    } else {
      Node *argument = node_unique("argument");
      plain = node_append(plain, argument);
      bindings = bind_list(parameter, argument, bindings);
    }
  }
  if (from < parameters->count && node_is(parameters->items[from], "&key")) {
    Node *rest = node_unique("keys");
    plain = node_append(plain, node_symbol("&rest"));
    plain = node_append(plain, rest);
    bindings = bind_list(node_rest(parameters, from), rest, bindings);
  }
  Node *head = node_nil();
  int at = 3;
  if (form->count > 4 && form->items[at]->kind == NODE_STRING)
    head = node_append(head, form->items[at++]);
  for (; at < form->count && (node_is_call(form->items[at], "declare") ||
                              node_is_call(form->items[at], "interactive"));
       at++)
    head = node_append(head, form->items[at]);
  Node *body = node_rest(form, at);
  if (node_mentions(body, "cl-return-from"))
    body = TEMPLATE("((cl-block $1 $@2))", form->items[1], body);
  if (!special)
    return TEMPLATE("(defun $1 $2 $@3 $@4)", form->items[1], plain, head,
                    body);
  return TEMPLATE("(defun $1 $2 $@3 (let* $4 $@5))", form->items[1], plain,
                  head, bindings, body);
}

static Node *cl_block(Node *form) {
  return TEMPLATE("(catch '$1 $@2)",
                  node_format("cl-block-%s", form->items[1]->text),
                  node_rest(form, 2));
}
static Node *cl_return_from(Node *form) {
  return TEMPLATE("(throw '$1 $2)",
                  node_format("cl-block-%s", form->items[1]->text),
                  node_progn(node_rest(form, 2)));
}

/* (cl-function (lambda PARAMETERS BODY...)) */
static Node *cl_function(Node *form) {
  Node *lambda = form->items[1];
  if (!node_is_call(lambda, "lambda"))
    return TEMPLATE("(function $1)", lambda);
  for (int i = 0; i < lambda->items[1]->count; i++)
    if (node_is(lambda->items[1]->items[i], "&key") ||
        lambda->items[1]->items[i]->kind == NODE_LIST)
      return TEMPLATE("(lambda (&rest all#) (elisp-bind-list $1 all# $@2))",
                      lambda->items[1], node_rest(lambda, 2));
  return lambda;
}

/// Places

Node *elisp_place_set(Node *place, Node *value) {
  if (place->kind == NODE_SYMBOL)
    return TEMPLATE("(setq $1 $2)", place, value);
  if (place->kind != NODE_LIST)
    elisp_fail("Not a place for `setf'");
  static const struct {
    const char *reader, *writer;
  } writers[] = {
      {"car", "(let ((new# $3)) (setf $1 (cons new# (cdr $1))) new#)"},
      {"cdr", "(let ((new# $3)) (setf $1 (cons (car $1) new#)) new#)"},
      {"cadr", "(setf (car (cdr $1)) $3)"},
      {"cddr", "(setf (cdr (cdr $1)) $3)"},
      {"cdar", "(setf (cdr (car $1)) $3)"},
      {"caar", "(setf (car (car $1)) $3)"},
      {"nth", "(setf $2 (elisp--replace-nth $1 $2 $3))"},
      {"nthcdr", "(setf $2 (append (take $1 $2) $3))"},
      {"aref", "(aset $1 $2 $3)"},
      {"elt", "(setf $1 (elisp--replace-elt $1 $2 $3))"},
      {"gethash", "(puthash $1 $3 $2)"},
      {"get", "(put $1 $2 $3)"},
      {"symbol-value", "(set $1 $3)"},
      {"symbol-function", "(fset $1 $3)"},
      {"default-value", "(set-default $1 $3)"},
      {"buffer-local-value", "(with-current-buffer $2 (set $1 $3))"},
      {"alist-get", "(progn (setf $2 (elisp--alist-put $1 $2 $3)) $3)"},
      {"plist-get", "(progn (setf $1 (plist-put $1 $2 $3)) $3)"},
      {"point", "(goto-char $3)"},
      {"window-buffer", "(set-window-buffer $1 $3)"},
      {"window-point", "(set-window-point $1 $3)"},
      {"window-start", "(set-window-start $1 $3)"},
      {"current-buffer", "(set-buffer $3)"},
      {"buffer-string", "(progn (erase-buffer) (insert $3))"},
      {"overlay-get", "(overlay-put $1 $2 $3)"},
      {"keymap-parent", "(set-keymap-parent $1 $3)"},
  };
  const char *reader = place->items[0]->text;
  Node *first = place->count > 1 ? place->items[1] : node_nil();
  Node *second = place->count > 2 ? place->items[2] : node_nil();
  for (size_t i = 0; i < sizeof(writers) / sizeof(*writers); i++)
    if (strcmp(writers[i].reader, reader) == 0)
      return TEMPLATE(writers[i].writer, first, second, value);
  if (strcmp(reader, "if") == 0)
    return TEMPLATE("(if $1 $2 $3)", first, elisp_place_set(second, value),
                    elisp_place_set(place->items[3], value));
  /* A slot of a `cl-defstruct', or what `gv-define-setter' has declared */
  return TEMPLATE("($1 $@2 $3)", node_format("%s--set", reader),
                  node_rest(place, 1), value);
}

static Node *setf(Node *form) {
  Node *result = node_nil();
  for (int i = 1; i + 1 < form->count; i += 2)
    result = node_append(result,
                         elisp_place_set(form->items[i], form->items[i + 1]));
  return node_progn(result);
}

/* Pairs cannot be changed, only the places they are in. */
static Node *setcar(Node *form) {
  return TEMPLATE("(setf (car $1) $2)", form->items[1], form->items[2]);
}
static Node *setcdr(Node *form) {
  return TEMPLATE("(setf (cdr $1) $2)", form->items[1], form->items[2]);
}

static Node *define_setter(Node *form) { /* NAME (VALUE ARGUMENT...) BODY */
  Node *parameters = form->items[2];
  return TEMPLATE("(defun $1 ($@2 $3) (eval (progn $@4)))",
                  node_format("%s--set", form->items[1]->text),
                  node_rest(parameters, 1), parameters->items[0],
                  node_rest(form, 3));
}

/// Structures

static Node *structure_option(Node *options, const char *name) {
  for (int i = 1; i < options->count; i++)
    if (node_is(options->items[i], name) ||
        node_is_call(options->items[i], name))
      return options->items[i];
  return NULL;
}

static Node *cl_defstruct(Node *form) {
  Node *options = form->items[1];
  Node *name = options->kind == NODE_LIST ? options->items[0] : options;
  Node *type = structure_option(options, ":type");
  bool list = type && node_is(type->items[1], "list");
  bool tagged = !type || structure_option(options, ":named");
  int at = 2;
  if (at < form->count && form->items[at]->kind == NODE_STRING)
    at++;
  Node *slots = node_nil();
  Node *include = structure_option(options, ":include");
  if (include) {
    slots = elisp_structure_slots(include->items[1]->text);
    for (int i = 2; i < include->count; i++) { /* Another default */
      Node *slot = include->items[i];
      for (int j = 0; j < slots->count; j++)
        if (node_is(slot->kind == NODE_LIST ? slot->items[0] : slot,
                    (slots->items[j]->kind == NODE_LIST
                         ? slots->items[j]->items[0]
                         : slots->items[j])
                        ->text))
          slots->items[j] = slot;
    }
  }
  for (; at < form->count; at++)
    slots = node_append(slots, form->items[at]);
  char prefix[256];
  Node *conc = structure_option(options, ":conc-name");
  snprintf(prefix, sizeof(prefix), "%s-", name->text);
  if (conc)
    snprintf(prefix, sizeof(prefix), "%s",
             conc->count > 1 && conc->items[1]->kind != NODE_LIST &&
                     !node_is_nil(conc->items[1])
                 ? conc->items[1]->text
                 : "");

  elisp_note_structure(name->text, slots);
  Node *result = TEMPLATE("((elisp--define-structure '$1 '$2 '$3))", name,
                          include ? include->items[1] : node_nil(), slots);
  Node *names = node_nil(), *keys = node_nil();
  int index = tagged;
  for (int i = 0; i < slots->count; i++, index++) {
    Node *slot = slots->items[i];
    Node *slot_name = slot->kind == NODE_LIST ? slot->items[0] : slot;
    names = node_append(names, slot_name);
    keys = node_append(keys, slot->kind == NODE_LIST && slot->count > 1
                                 ? node_list(2, slot->items)
                                 : slot_name);
    char accessor[512];
    snprintf(accessor, sizeof(accessor), "%s%s", prefix, slot_name->text);
    result = node_append(
        result, TEMPLATE(list ? "(defun $1 (structure) (nth $2 structure))"
                              : "(defun $1 (structure) (aref structure $2))",
                         node_symbol(accessor), node_number(index)));
    if (!list)
      result = node_append(
          result, TEMPLATE("(defun $1 (structure value) "
                           "(aset structure $2 value))",
                           node_format("%s--set", accessor),
                           node_number(index)));
  }
  Node *values = tagged ? TEMPLATE("('$1 $@2)", name, names) : names;
  Node *make = TEMPLATE("($1 $@2)", node_symbol(list ? "list" : tagged ? "record" : "vector"),
                        values);
  bool standard = true;
  for (int i = 1; i < options->count; i++) {
    Node *option = options->items[i];
    if (!node_is_call(option, ":constructor") || option->count < 2)
      continue;
    if (option->count == 2) { /* Its name, or nil for none */
      standard = false;
      if (!node_is_nil(option->items[1]))
        result = node_append(
            result, TEMPLATE("(cl-defun $1 (&key $@2) $3)", option->items[1],
                             keys, make));
      continue;
    }
    Node *unset = node_nil(); /* Slots that are no parameters */
    for (int j = 0; j < slots->count; j++)
      if (!node_mentions(option->items[2], names->items[j]->text))
        unset = node_append(
            unset, keys->items[j]->kind == NODE_LIST
                       ? keys->items[j]
                       : TEMPLATE("($1 nil)", keys->items[j]));
    result = node_append(result,
                         TEMPLATE("(cl-defun $1 $2 (let* $3 $4))",
                                  option->items[1], option->items[2], unset,
                                  make));
  }
  if (standard)
    result = node_append(
        result, TEMPLATE("(cl-defun $1 (&key $@2) $3)",
                         node_format("make-%s", name->text), keys, make));
  if (tagged && !list) {
    Node *predicate = structure_option(options, ":predicate");
    result = node_append(
        result,
        TEMPLATE("(defun $1 (object) (elisp--structure-p object '$2))",
                 predicate && predicate->count > 1
                     ? predicate->items[1]
                     : node_format("%s-p", name->text),
                 name));
  }
  Node *copier = structure_option(options, ":copier");
  if (!copier || (copier->count > 1 && !node_is_nil(copier->items[1])))
    result = node_append(
        result, TEMPLATE("(defun $1 (structure) (copy-sequence structure))",
                         copier ? copier->items[1]
                                : node_format("copy-%s", name->text)));
  return node_progn(result);
}

/// Generic functions

/* What a method or generic function is called: of (setf NAME), whose first
 * parameter is the value, that is last here. */
static Node *generic_name(Node *name) {
  return node_is_call(name, "setf")
             ? node_format("%s--set", name->items[1]->text)
             : name;
}

static Node *value_last(Node *name, Node *parameters) {
  if (!node_is_call(name, "setf"))
    return parameters;
  return node_append(node_rest(parameters, 1), parameters->items[0]);
}

/* (cl-defmethod NAME [:extra TEXT] [QUALIFIER] PARAMETERS BODY...) */
static Node *cl_defmethod(Node *form) {
  Node *name = generic_name(form->items[1]);
  Node *qualifier = node_nil(), *extra = node_nil();
  int at = 2;
  for (; at < form->count && form->items[at]->kind != NODE_LIST &&
         !node_is_nil(form->items[at]);
       at++)
    if (node_is(form->items[at], ":extra"))
      extra = form->items[++at];
    else
      qualifier = form->items[at];
  if (at >= form->count)
    elisp_fail("Invalid method: %s", name->text);
  Node *given = value_last(form->items[1], form->items[at++]);
  Node *parameters = node_nil(), *types = node_nil(), *context = node_nil();
  bool required = true;
  for (int i = 0; i < given->count; i++) {
    Node *parameter = given->items[i];
    if (node_is(parameter, "&context")) {
      for (; i + 1 < given->count && given->items[i + 1]->kind == NODE_LIST; i++)
        context = node_append(context,
                              TEMPLATE("(cons $1 '$2)",
                                       given->items[i + 1]->items[0],
                                       given->items[i + 1]->items[1]));
      continue;
    }
    if (parameter->kind == NODE_SYMBOL && parameter->text[0] == '&')
      required = false;
    if (!required || parameter->kind != NODE_LIST) {
      parameters = node_append(parameters, parameter);
      if (required)
        types = node_append(types, node_symbol("t"));
      continue;
    }
    parameters = node_append(parameters, parameter->items[0]);
    types = node_append(types, parameter->count > 1 ? parameter->items[1]
                                                    : node_symbol("t"));
  }
  Node *doc = node_nil();
  if (at + 1 < form->count && form->items[at]->kind == NODE_STRING)
    doc = form->items[at++];
  Node *body = node_rest(form, at);
  Node *function;
  if (node_mentions(body, "cl-call-next-method") ||
      node_mentions(body, "cl-next-method-p"))
    function = TEMPLATE(
        "(cl-function (lambda (next# $@1) (cl-flet "
        "((cl-call-next-method (&rest given) (apply next# given)) "
        "(cl-next-method-p () (funcall next# 'elisp--next-method-p))) $@2)))",
        parameters, body);
  else
    function = TEMPLATE("(cl-function (lambda (_next $@1) $@2))", parameters,
                        body);
  return TEMPLATE("(progn $8 "
                  "(elisp--add-method '$1 '($2 $3) $4 $5 $6 $7))",
                  name, qualifier, types,
                  context->count
                      ? TEMPLATE("(lambda () (list $@1))", context)
                      : node_nil(),
                  function, doc, extra,
                  elisp_has_generic(name->text)
                      ? node_nil()
                      : TEMPLATE("(defun $1 (&rest arguments) "
                                 "(elisp--call-generic '$1 arguments))",
                                 name));
}

/* (cl-defgeneric NAME PARAMETERS [DOC] [(declare ...)] [(:method ...)]...
 *   DEFAULT-BODY...) */
static Node *cl_defgeneric(Node *form) {
  Node *name = generic_name(form->items[1]);
  Node *doc = node_nil(), *methods = node_nil(), *body = node_nil();
  int at = 3;
  if (at < form->count && form->items[at]->kind == NODE_STRING)
    doc = form->items[at++];
  for (; at < form->count; at++) {
    Node *item = form->items[at];
    if (node_is_call(item, ":method"))
      methods = node_append(methods, TEMPLATE("(cl-defmethod $1 $@2)",
                                              form->items[1],
                                              node_rest(item, 1)));
    else if (node_is_call(item, ":documentation"))
      doc = item->items[1];
    else if (node_is_call(item, "declare") ||
             node_is_call(item, ":argument-precedence-order"))
      continue;
    else if (item->kind == NODE_SYMBOL && item->text[0] == ':')
      at++;
    else
      body = node_append(body, item);
  }
  if (body->count)
    methods = node_append(methods, TEMPLATE("(cl-defmethod $1 $2 $@3)",
                                            form->items[1], form->items[2],
                                            body));
  elisp_note_generic(name->text);
  return TEMPLATE("(progn (defun $1 (&rest arguments) $2 "
                  "(elisp--call-generic '$1 arguments)) $@3)",
                  name, doc, methods);
}

/// Classes

/* (defclass NAME (PARENT...) ((SLOT :initarg KEY :initform FORM ...)...)
 *   [DOC] [OPTION VALUE]...): kept as a structure with accessors by hand */
static Node *defclass(Node *form) {
  Node *slots = node_nil(), *more = node_nil();
  Node *name = form->items[1];
  for (int i = 0; form->count > 3 && i < form->items[3]->count; i++) {
    Node *slot = form->items[3]->items[i];
    if (slot->kind != NODE_LIST)
      slot = node_list(1, &slot);
    Node *key = node_nil(), *value = node_nil();
    for (int j = 1; j + 1 < slot->count; j += 2) {
      Node *option = slot->items[j], *with = slot->items[j + 1];
      if (node_is(option, ":initarg"))
        key = with;
      else if (node_is(option, ":initform"))
        value = with;
      else if (node_is(option, ":accessor") || node_is(option, ":reader"))
        more = node_append(
            more, TEMPLATE("(cl-defmethod $1 ((object $2)) "
                           "(slot-value object '$3))",
                           with, name, slot->items[0]));
      if (node_is(option, ":accessor") || node_is(option, ":writer"))
        more = node_append(
            more, TEMPLATE("(cl-defmethod $1 ((object $2) value) "
                           "(set-slot-value object '$3 value))",
                           node_format("%s--set", with->text), name,
                           slot->items[0]));
    }
    slots = node_append(slots, TEMPLATE("(list '$1 '$2 (lambda () $3))",
                                        slot->items[0], key, value));
  }
  return TEMPLATE("(progn (elisp--define-class '$1 '$2 (list $@3)) "
                  "(defun $4 (object) (elisp--structure-p object '$1)) "
                  "(defun $1 (&rest slots) "
                  "(apply #'make-instance '$1 slots)) $@5)",
                  name, form->items[2], slots, node_format("%s-p", name->text),
                  more);
}

/* (cl-deftype NAME PARAMETERS BODY...) */
static Node *cl_deftype(Node *form) {
  return TEMPLATE("(put '$1 'cl-deftype-handler "
                  "(cl-function (lambda $2 $@3)))",
                  form->items[1], form->items[2], node_rest(form, 3));
}

/* (with-slots (SLOT | (VARIABLE SLOT)...) OBJECT BODY...) */
static Node *with_slots(Node *form) {
  Node *object = node_unique("object"), *places = node_nil();
  for (int i = 0; i < form->items[1]->count; i++) {
    Node *slot = form->items[1]->items[i];
    bool renamed = slot->kind == NODE_LIST;
    places = node_append(
        places, TEMPLATE("($1 (slot-value $2 '$3))",
                         renamed ? slot->items[0] : slot, object,
                         renamed ? slot->items[1] : slot));
  }
  return TEMPLATE("(let (($1 $2)) (cl-symbol-macrolet $3 $@4))", object,
                  form->items[2], places, node_rest(form, 3));
}

/* (cl-symbol-macrolet ((NAME PLACE)...) BODY...) */
static Node *replace_places(Node *in, Node *places) {
  if (in->kind == NODE_SYMBOL) {
    for (int i = 0; i < places->count; i++)
      if (node_is(in, places->items[i]->items[0]->text))
        return places->items[i]->items[1];
    return in;
  }
  if (in->kind != NODE_LIST || node_is_call(in, "quote"))
    return in;
  Node *result = node_list(in->count, in->items);
  result->tail = in->tail;
  result->line = in->line;
  for (int i = 1; i < in->count; i++)
    result->items[i] = replace_places(in->items[i], places);
  if (in->items[0]->kind == NODE_LIST) /* A binding or clause */
    result->items[0] = replace_places(in->items[0], places);
  if (node_is_call(in, "setq"))
    result->items[0] = node_symbol("setf");
  return result;
}
static Node *symbol_macrolet(Node *form) {
  Node *body = node_nil();
  for (int i = 2; i < form->count; i++)
    body = node_append(body, replace_places(form->items[i], form->items[1]));
  return node_progn(body);
}

/// Patterns

/* The tests, in order, that PATTERN matches VALUE, a variable or constant;
 * the variables it binds are added to NAMES and set by the tests. */
static void match(Node *pattern, Node *value, Node **tests, Node **names);

static void add_name(Node **names, Node *name) {
  for (int i = 0; i < (*names)->count; i++)
    if (node_is((*names)->items[i], name->text))
      return;
  *names = node_append(*names, name);
}

static void set_name(Node *name, Node *value, Node **tests, Node **names) {
  add_name(names, name);
  *tests = node_append(*tests, TEMPLATE("(progn (setq $1 $2) t)", name, value));
}

/* Match PATTERN with what FORM computes. */
static void match_part(Node *pattern, Node *form, bool quoted, Node **tests,
                       Node **names) {
  if (!quoted && node_is(pattern, "_"))
    return;
  if (quoted && node_is_call(pattern, ",")) {
    match_part(pattern->items[1], form, false, tests, names);
    return;
  }
  if (!quoted && node_is_symbol(pattern)) {
    set_name(pattern, form, tests, names);
    return;
  }
  Node *part = node_unique("part");
  set_name(part, form, tests, names);
  match(quoted ? TEMPLATE("(\\` $1)", pattern) : pattern, part, tests, names);
}

static void match_backquoted(Node *data, Node *value, Node **tests,
                             Node **names) {
  if (node_is_call(data, ",")) {
    match(data->items[1], value, tests, names);
    return;
  }
  if (data->kind == NODE_VECTOR) {
    *tests = node_append(
        *tests,
        TEMPLATE("(and (vectorp $1) (= (length $1) $2))", value,
                 node_number(data->count)));
    for (int i = 0; i < data->count; i++)
      match_part(data->items[i], TEMPLATE("(aref $1 $2)", value,
                                          node_number(i)),
                 true, tests, names);
    return;
  }
  if (data->kind != NODE_LIST) {
    *tests = node_append(*tests, TEMPLATE("(equal $1 '$2)", value, data));
    return;
  }
  for (int i = 0; i < data->count; i++) {
    if (i && node_is(data->items[i], ",") && i + 2 == data->count) {
      match_part(data->items[i + 1], value, false, tests, names);
      return;
    }
    *tests = node_append(*tests, TEMPLATE("(consp $1)", value));
    match_part(data->items[i], TEMPLATE("(car $1)", value), true, tests,
               names);
    Node *rest = node_unique("rest");
    set_name(rest, TEMPLATE("(cdr $1)", value), tests, names);
    value = rest;
  }
  if (data->tail)
    match_part(data->tail, value, true, tests, names);
  else
    *tests = node_append(*tests, TEMPLATE("(null $1)", value));
}

/* (FUNCTION VALUE), where FUNCTION may be (NAME ARGUMENT...). */
static Node *apply_to(Node *function, Node *value) {
  if (function->kind == NODE_SYMBOL)
    return TEMPLATE("($1 $2)", function, value);
  if (node_is_call(function, "lambda") || node_is_call(function, "function") ||
      node_is_call(function, "quote"))
    return TEMPLATE("(funcall $1 $2)", function, value);
  if (node_is_call(function, "not"))
    return TEMPLATE("(not $1)", apply_to(function->items[1], value));
  return TEMPLATE("($@1 $2)", function, value);
}

static void match(Node *pattern, Node *value, Node **tests, Node **names) {
  if (node_is(pattern, "_"))
    return;
  if (node_is_symbol(pattern)) {
    set_name(pattern, value, tests, names);
    return;
  }
  if (pattern->kind != NODE_LIST) {
    *tests = node_append(*tests, TEMPLATE("(equal $1 $2)", value, pattern));
    return;
  }
  const char *head = pattern->items[0]->text ? pattern->items[0]->text : "";
  Node *argument = pattern->count > 1 ? pattern->items[1] : node_nil();
  if (strcmp(head, "quote") == 0) {
    *tests = node_append(*tests, TEMPLATE("(equal $1 $2)", value, pattern));
  } else if (strcmp(head, "`") == 0) {
    match_backquoted(argument, value, tests, names);
  } else if (strcmp(head, "pred") == 0) {
    *tests = node_append(*tests, apply_to(argument, value));
  } else if (strcmp(head, "guard") == 0) {
    *tests = node_append(*tests, argument);
  } else if (strcmp(head, "and") == 0) {
    for (int i = 1; i < pattern->count; i++)
      match(pattern->items[i], value, tests, names);
  } else if (strcmp(head, "or") == 0) {
    Node *any = node_list(1, (Node *[]){node_symbol("or")});
    for (int i = 1; i < pattern->count; i++) {
      Node *all = node_list(1, (Node *[]){node_symbol("and")});
      match(pattern->items[i], value, &all, names);
      node_append(any, all);
    }
    *tests = node_append(*tests, any);
  } else if (strcmp(head, "app") == 0) {
    match_part(pattern->items[2], apply_to(argument, value), false, tests,
               names);
  } else if (strcmp(head, "let") == 0) {
    match_part(argument, pattern->items[2], false, tests, names);
  } else if (strcmp(head, "cl-type") == 0) {
    *tests = node_append(*tests, TEMPLATE("(cl-typep $1 '$2)", value,
                                          argument));
  } else if (strcmp(head, "cl-struct") == 0) {
    *tests = node_append(*tests, TEMPLATE("(cl-typep $1 '$2)", value,
                                          argument));
    for (int i = 2; i < pattern->count; i++) {
      Node *field = pattern->items[i];
      bool named = field->kind == NODE_LIST;
      match_part(named && field->count > 1 ? field->items[1]
                 : named                   ? field->items[0]
                                           : field,
                 TEMPLATE("(cl-struct-slot-value '$1 '$2 $3)", argument,
                          named ? field->items[0] : field, value),
                 false, tests, names);
    }
  } else if (strcmp(head, "map") == 0) {
    for (int i = 1; i < pattern->count; i++) {
      Node *entry = pattern->items[i];
      bool pair = entry->kind == NODE_LIST;
      Node *key = pair ? entry->items[0] : entry;
      match_part(pair && entry->count > 1 ? entry->items[1] : key,
                 key->text && key->text[0] == ':'
                     ? TEMPLATE("(map-elt $1 $2)", value, key)
                 : pair ? TEMPLATE("(map-elt $1 $2)", value, key)
                        : TEMPLATE("(map-elt $1 '$2)", value, key),
                 false, tests, names);
    }
  } else if (strcmp(head, "seq") == 0) {
    for (int i = 1; i < pattern->count; i++)
      match_part(pattern->items[i],
                 TEMPLATE("(elt $1 $2)", value, node_number(i - 1)), false,
                 tests, names);
  } else {
    elisp_fail("Unknown pattern in `pcase': %s", head);
  }
}

static Node *all_of(Node *tests) {
  return tests->count ? TEMPLATE("(and $@1)", tests) : node_symbol("t");
}

static Node *pcase(Node *form) {
  Node *names = node_nil(), *value = node_unique("value");
  Node *result = node_list(1, (Node *[]){node_symbol("cond")});
  for (int i = 2; i < form->count; i++) {
    Node *clause = form->items[i], *tests = node_nil();
    match(clause->items[0], value, &tests, &names);
    node_append(result,
                TEMPLATE("($1 $@2)", all_of(tests),
                         clause->count > 1
                             ? node_rest(clause, 1)
                             : node_list(1, (Node *[]){node_nil()})));
  }
  return TEMPLATE("(let (($1 $2) $@3) $4)", value, form->items[1], names,
                  result);
}

static Node *pcase_let(Node *form) {
  Node *body = node_rest(form, 2);
  for (int i = form->items[1]->count; i-- > 0;) {
    Node *binding = form->items[1]->items[i];
    Node *names = node_nil(), *tests = node_nil();
    if (node_is_symbol(binding->items[0])) {
      body = TEMPLATE("((let ($1) $@2))", binding, body);
      continue;
    }
    Node *value = node_unique("value");
    match(binding->items[0], value, &tests, &names);
    body = TEMPLATE("((let (($1 $2) $@3) $4 $@5))", value, binding->items[1],
                    names, all_of(tests), body);
  }
  return node_progn(body);
}

static Node *pcase_assign(Node *form) {
  Node *names = node_nil(), *tests = node_nil(), *inner = node_nil();
  Node *value = node_unique("value");
  match(form->items[1], value, &tests, &names);
  for (int i = 0; i < names->count; i++) /* Only the parts are new */
    if (strstr(names->items[i]->text, "--"))
      inner = node_append(inner, names->items[i]);
  return TEMPLATE("(let (($1 $2) $@3) $4 nil)", value, form->items[2], inner,
                  all_of(tests));
}

static Node *pcase_dolist(Node *form) {
  return TEMPLATE("(dolist (item# $1) (pcase-let* (($2 item#)) $@3))",
                  form->items[1]->items[1], form->items[1]->items[0],
                  node_rest(form, 2));
}

/* (pcase-lambda (PATTERN...) BODY...) */
static Node *pcase_lambda(Node *form) {
  Node *parameters = node_nil(), *bindings = node_nil();
  for (int i = 0; i < form->items[1]->count; i++) {
    Node *pattern = form->items[1]->items[i];
    if (pattern->kind == NODE_SYMBOL) {
      parameters = node_append(parameters, pattern);
      continue;
    }
    Node *argument = node_unique("argument");
    parameters = node_append(parameters, argument);
    bindings = node_append(bindings, TEMPLATE("($1 $2)", pattern, argument));
  }
  return TEMPLATE("(lambda $1 (pcase-let* $2 $@3))", parameters, bindings,
                  node_rest(form, 2));
}

/// cl-loop

typedef struct Loop {
  Node *form;
  int at;
  Node *variables; /* Around the loop: (NAME VALUE) */
  Node *before;    /* Tests, in order, that an iteration can start */
  Node *after;     /* What steps to the next one */
  Node *finally;
  Node *result; /* What was collected */
  Node *value;  /* Of `finally return' */
  Node *running;
  Node *it;
  bool reversed;
  bool leaves; /* With a `throw' */
} Loop;

static Node *next(Loop *loop) {
  if (loop->at >= loop->form->count)
    elisp_fail("`cl-loop' ends too early");
  return loop->form->items[loop->at++];
}

static bool word(Loop *loop, const char *words) {
  if (loop->at >= loop->form->count ||
      loop->form->items[loop->at]->kind != NODE_SYMBOL)
    return false;
  const char *text = loop->form->items[loop->at]->text;
  size_t length = strlen(text);
  for (const char *at = words; at; at = strchr(at, ' ')) {
    at += *at == ' ';
    if (strncmp(at, text, length) == 0 && (at[length] == ' ' || !at[length])) {
      loop->at++;
      return true;
    }
  }
  return false;
}

static Node *variable(Loop *loop, const char *name, Node *value) {
  Node *symbol = node_unique(name);
  loop->variables =
      node_append(loop->variables, TEMPLATE("($1 $2)", symbol, value));
  return symbol;
}

/* Set VARIABLE, which may be a list of them, to VALUE in each iteration. */
static Node *loop_assign(Loop *loop, Node *name, Node *value) {
  if (name->kind == NODE_SYMBOL) {
    if (!node_is_nil(name) && !node_is(name, "_"))
      loop->variables =
          node_append(loop->variables, TEMPLATE("($1 nil)", name));
    return node_is_symbol(name) ? TEMPLATE("(setq $1 $2)", name, value)
                                : value;
  }
  Node *part = variable(loop, "part", node_nil());
  Node *all = TEMPLATE("(progn (setq $1 $2))", part, value);
  Node *rest = part;
  for (int i = 0; i < name->count; i++) {
    all = node_append(all, loop_assign(loop, name->items[i],
                                       TEMPLATE("(car $1)", rest)));
    all = node_append(all, TEMPLATE("(setq $1 (cdr $1))", rest));
  }
  if (name->tail)
    all = node_append(all, loop_assign(loop, name->tail, rest));
  return all;
}

static void loop_test(Loop *loop, Node *test) {
  loop->before = node_append(loop->before, test);
}
static void loop_do_before(Loop *loop, Node *form) {
  loop_test(loop, TEMPLATE("(progn $1 t)", form));
}

static void loop_for(Loop *loop) {
  Node *name = next(loop);
  if (word(loop, "in in-ref on")) {
    bool on = node_is(loop->form->items[loop->at - 1], "on");
    Node *list = variable(loop, "list", next(loop));
    Node *by = word(loop, "by") ? next(loop) : NULL;
    loop_test(loop, TEMPLATE("(consp $1)", list));
    loop_do_before(loop,
                   loop_assign(loop, name,
                               on ? list : TEMPLATE("(car $1)", list)));
    loop->after = node_append(
        loop->after,
        by ? TEMPLATE("(setq $1 (funcall $2 $1))", list, by)
           : TEMPLATE("(setq $1 (cdr $1))", list));
  } else if (word(loop, "across across-ref")) {
    Node *array = variable(loop, "array", next(loop));
    Node *index = variable(loop, "index", node_number(0));
    loop_test(loop, TEMPLATE("(< $1 (length $2))", index, array));
    loop_do_before(loop, loop_assign(loop, name,
                                     TEMPLATE("(aref $1 $2)", array, index)));
    loop->after = node_append(loop->after,
                              TEMPLATE("(setq $1 (1+ $1))", index));
  } else if (word(loop, "=")) {
    Node *first = next(loop);
    Node *then = word(loop, "then") ? next(loop) : NULL;
    if (then) {
      Node *started = variable(loop, "started", node_nil());
      loop_do_before(
          loop, loop_assign(loop, name,
                            TEMPLATE("(if $1 $2 (setq $1 t) $3)", started,
                                     then, first)));
    } else {
      loop_do_before(loop, loop_assign(loop, name, first));
    }
  } else if (word(loop, "being")) {
    word(loop, "the each");
    if (word(loop, "elements element")) {
      word(loop, "of");
      loop->form->items[--loop->at] = node_symbol("in");
      loop->form->items[loop->at + 1] =
          TEMPLATE("(append $1 nil)", loop->form->items[loop->at + 1]);
      loop->at--;
      loop->form->items[loop->at] = name;
      loop_for(loop);
      return;
    }
    bool values = word(loop, "hash-values hash-value");
    if (!values && !word(loop, "hash-keys hash-key"))
      elisp_fail("Unknown `being' in `cl-loop'");
    word(loop, "of in");
    Node *table = next(loop), *other = NULL;
    if (word(loop, "using"))
      other = next(loop)->items[1];
    Node *list = variable(loop, "list",
                          TEMPLATE("(hash-table-to-alist $1)", table));
    loop_test(loop, TEMPLATE("(consp $1)", list));
    Node *key = TEMPLATE("(car (car $1))", list);
    Node *value = TEMPLATE("(cdr (car $1))", list);
    loop_do_before(loop, loop_assign(loop, name, values ? value : key));
    if (other)
      loop_do_before(loop, loop_assign(loop, other, values ? key : value));
    loop->after = node_append(loop->after,
                              TEMPLATE("(setq $1 (cdr $1))", list));
  } else { /* Numbers */
    Node *from = NULL, *to = NULL, *by = NULL;
    bool down = false, below = false;
    for (;;) {
      if (word(loop, "from upfrom")) {
        from = next(loop);
      } else if (word(loop, "downfrom")) {
        from = next(loop);
        down = true;
      } else if (word(loop, "to upto")) {
        to = next(loop);
      } else if (word(loop, "downto")) {
        to = next(loop);
        down = true;
      } else if (word(loop, "below")) {
        to = next(loop);
        below = true;
      } else if (word(loop, "above")) {
        to = next(loop);
        below = down = true;
      } else if (word(loop, "by")) {
        by = next(loop);
      } else {
        break;
      }
    }
    if (!from && !to)
      elisp_fail("Unknown `for' in `cl-loop'");
    loop->variables = node_append(
        loop->variables,
        TEMPLATE("($1 $2)", name, from ? from : node_number(0)));
    if (to) {
      Node *end = variable(loop, "end", to);
      loop_test(loop, TEMPLATE("($1 $2 $3)",
                               node_symbol(down ? below ? ">" : ">="
                                                : below ? "<" : "<="),
                               name, end));
    }
    loop->after = node_append(
        loop->after,
        TEMPLATE("(setq $1 ($2 $1 $3))", name, node_symbol(down ? "-" : "+"),
                 by ? by : node_number(1)));
  }
}

/* The variable that a clause accumulates in. */
static Node *accumulator(Loop *loop, Node *start, bool reversed) {
  if (word(loop, "into")) {
    Node *name = next(loop);
    for (int i = 0; i < loop->variables->count; i++)
      if (node_is(loop->variables->items[i]->items[0], name->text))
        return name;
    loop->variables =
        node_append(loop->variables, TEMPLATE("($1 $2)", name, start));
    return name;
  }
  if (!loop->result) {
    loop->result = variable(loop, "result", start);
    loop->reversed = reversed;
  }
  return loop->result;
}

static Node *loop_body(Loop *loop);

/* One clause that does something, or NULL. */
static Node *loop_action(Loop *loop) {
  if (word(loop, "do doing")) {
    Node *forms = node_nil();
    while (loop->at < loop->form->count &&
           loop->form->items[loop->at]->kind == NODE_LIST)
      forms = node_append(forms, next(loop));
    return node_progn(forms);
  }
  if (word(loop, "if when unless")) {
    bool unless = node_is(loop->form->items[loop->at - 1], "unless");
    Node *test = next(loop), *then = node_nil(), *otherwise = node_nil();
    if (node_mentions(node_rest(loop->form, loop->at), "it")) {
      if (!loop->it) {
        loop->it = node_symbol("it");
        loop->variables = node_append(loop->variables,
                                      TEMPLATE("(it nil)", NULL));
      }
      test = TEMPLATE("(setq it $1)", test);
    }
    do
      then = node_append(then, loop_action(loop));
    while (word(loop, "and"));
    if (word(loop, "else"))
      do
        otherwise = node_append(otherwise, loop_action(loop));
      while (word(loop, "and"));
    word(loop, "end");
    return TEMPLATE(unless ? "(if $1 (progn $@3) $@2)"
                           : "(if $1 (progn $@2) $@3)",
                    test, then, otherwise);
  }
  if (word(loop, "return")) {
    loop->leaves = true;
    return TEMPLATE("(cl-return $1)", next(loop));
  }
  if (word(loop, "collect collecting")) {
    Node *value = next(loop);
    bool named = loop->at < loop->form->count &&
                 node_is(loop->form->items[loop->at], "into");
    Node *into = accumulator(loop, node_nil(), true);
    return named || !loop->reversed
               ? TEMPLATE("(setq $1 (append $1 (list $2)))", into, value)
               : TEMPLATE("(setq $1 (cons $2 $1))", into, value);
  }
  static const struct {
    const char *words, *start, *add;
  } kinds[] = {
      {"append appending nconc nconcing", "nil", "(setq $1 (append $1 $2))"},
      {"concat", "\"\"", "(setq $1 (concat $1 $2))"},
      {"vconcat", "nil", "(setq $1 (vconcat $1 $2))"},
      {"count counting", "0", "(when $2 (setq $1 (1+ $1)))"},
      {"sum summing", "0", "(setq $1 (+ $1 $2))"},
      {"maximize maximizing", "nil",
       "(let ((new# $2)) (setq $1 (if $1 (max $1 new#) new#)))"},
      {"minimize minimizing", "nil",
       "(let ((new# $2)) (setq $1 (if $1 (min $1 new#) new#)))"},
  };
  for (size_t i = 0; i < sizeof(kinds) / sizeof(*kinds); i++)
    if (word(loop, kinds[i].words)) {
      Node *value = next(loop);
      Node *into = accumulator(loop, TEMPLATE(kinds[i].start, NULL), false);
      return TEMPLATE(kinds[i].add, into, value);
    }
  if (loop->form->items[loop->at]->kind == NODE_LIST)
    return next(loop);
  elisp_fail("Unknown word in `cl-loop': %s",
             loop->form->items[loop->at]->text);
}

/* What the clauses from here on do in an iteration.  Those after a `while' are
 * inside its test. */
static Node *loop_body(Loop *loop) {
  Node *body = node_nil();
  while (loop->at < loop->form->count) {
    if (word(loop, "while until")) {
      bool until = node_is(loop->form->items[loop->at - 1], "until");
      Node *test = next(loop);
      Node *rest = loop_body(loop);
      return node_progn(node_append(
          body, TEMPLATE(until ? "(if $1 (setq $2 nil) $3)"
                               : "(if $1 $3 (setq $2 nil))",
                         test, loop->running, rest)));
    } else if (word(loop, "always never thereis")) {
      const char *kind = loop->form->items[loop->at - 1]->text;
      loop->leaves = true;
      if (strcmp(kind, "thereis") == 0) {
        body = node_append(body, TEMPLATE("(let ((found# $1)) (when found# "
                                          "(cl-return found#)))",
                                          next(loop)));
      } else {
        loop->value = node_symbol("t");
        body = node_append(body, TEMPLATE(kind[0] == 'a'
                                              ? "(unless $1 (cl-return nil))"
                                              : "(when $1 (cl-return nil))",
                                          next(loop)));
      }
    } else if (word(loop, "finally")) {
      if (word(loop, "return")) {
        loop->value = next(loop);
      } else {
        word(loop, "do");
        while (loop->at < loop->form->count &&
               loop->form->items[loop->at]->kind == NODE_LIST)
          loop->finally = node_append(loop->finally, next(loop));
      }
    } else {
      body = node_append(body, loop_action(loop));
    }
  }
  return node_progn(body);
}

/* Collect the symbols in FORM that start with a dot. */
static void dotted_names(Node *form, Node **names) {
  if (form->kind == NODE_LIST || form->kind == NODE_VECTOR) {
    for (int i = 0; i < form->count; i++)
      dotted_names(form->items[i], names);
  } else if (node_is_symbol(form) && form->text[0] == '.' && form->text[1]) {
    for (int i = 0; i < (*names)->count; i++)
      if (strcmp((*names)->items[i]->text, form->text) == 0)
        return;
    *names = node_append(*names, node_symbol(form->text));
  }
}

static Node *let_alist(Node *form) {
  Node *names = node_nil(), *bindings = node_nil();
  Node *alist = node_unique("alist");
  dotted_names(node_rest(form, 2), &names);
  for (int i = 0; i < names->count; i++)
    bindings = node_append(
        bindings, TEMPLATE("($1 (cdr (assq '$2 $3)))", names->items[i],
                           node_symbol(names->items[i]->text + 1), alist));
  return TEMPLATE("(let* (($1 $2) $@3) $@4)", alist, form->items[1], bindings,
                  node_rest(form, 2));
}

static Node *cl_loop(Node *form) {
  form = node_list(form->count, form->items);
  Loop loop = {.form = form,
               .at = 1,
               .variables = node_nil(),
               .before = node_nil(),
               .after = node_nil(),
               .finally = node_nil(),
               .running = node_unique("running"),
               .leaves = node_mentions(form, "cl-return")};
  if (form->count < 2 || form->items[1]->kind == NODE_LIST) /* Only forms */
    return TEMPLATE("(catch 'cl-block-nil (while t $@1))", node_rest(form, 1));
  const char *block = "nil";
  Node *first = node_nil();
  for (;;) {
    if (word(&loop, "named")) {
      block = next(&loop)->text;
    } else if (word(&loop, "with")) {
      do {
        Node *name = next(&loop);
        Node *value = word(&loop, "=") ? next(&loop) : node_nil();
        if (name->kind == NODE_LIST) {
          loop.variables = bind_list(name, value, loop.variables);
        } else {
          loop.variables =
              node_append(loop.variables, TEMPLATE("($1 $2)", name, value));
        }
      } while (word(&loop, "and"));
    } else if (word(&loop, "for as")) {
      do
        loop_for(&loop);
      while (word(&loop, "and"));
    } else if (word(&loop, "repeat")) {
      Node *count = variable(&loop, "count", next(&loop));
      loop_test(&loop, TEMPLATE("(> $1 0)", count));
      loop.after = node_append(loop.after, TEMPLATE("(setq $1 (1- $1))",
                                                    count));
    } else if (word(&loop, "initially")) {
      word(&loop, "do");
      while (loop.at < form->count && form->items[loop.at]->kind == NODE_LIST)
        first = node_append(first, next(&loop));
    } else {
      break;
    }
  }
  Node *body = loop_body(&loop);
  Node *value = loop.value;
  if (!value)
    value = !loop.result    ? node_nil()
            : loop.reversed ? TEMPLATE("(reverse $1)", loop.result)
                            : loop.result;
  Node *result = TEMPLATE(
      "(let* (($1 t) $@2) $@3 (while (and $1 $@4) $5 (when $1 $@6)) $@7 $8)",
      loop.running, loop.variables, first, loop.before, body, loop.after,
      loop.finally, value);
  return loop.leaves || strcmp(block, "nil")
             ? TEMPLATE("(catch '$1 $2)", node_format("cl-block-%s", block),
                        result)
             : result;
}

/// Finding them

static const struct {
  const char *name;
  int arguments;
  Macro expand;
} macros[] = {
    {"setf", 2, setf},
    {"setcar", 2, setcar},
    {"setcdr", 2, setcdr},
    {"setq-local", 2, setq_local},
    {"incf", 1, incf},
    {"decf", 1, decf},
    {"if-let*", 2, if_let},
    {"cl-case", 1, cl_case},
    {"cl-block", 1, cl_block},
    {"cl-return-from", 1, cl_return_from},
    {"cl-letf", 1, cl_letf},
    {"cl-function", 1, cl_function},
    {"cl-defun", 2, cl_defun},
    {"cl-defstruct", 1, cl_defstruct},
    {"cl-loop", 1, cl_loop},
    {"let-alist", 1, let_alist},
    {"elisp-bind-list", 2, bind_list_form},
    {"elisp-named-let", 2, named_let},
    {"elisp-keymap", 1, defvar_keymap},
    {"defface", 2, defface},
    {"gv-define-setter", 3, define_setter},
    {"pcase", 1, pcase},
    {"pcase-let*", 1, pcase_let},
    {"pcase-lambda", 1, pcase_lambda},
    {"elisp-pcase-assign", 2, pcase_assign},
    {"elisp-pcase-dolist", 1, pcase_dolist},
    {"elisp-function-place", 1, function_place},
    {"elisp-with-symbols", 1, with_symbols},
    {"cl-defgeneric", 2, cl_defgeneric},
    {"cl-defmethod", 2, cl_defmethod},
    {"defclass", 2, defclass},
    {"with-slots", 2, with_slots},
    {"cl-deftype", 2, cl_deftype},
    {"cl-symbol-macrolet", 1, symbol_macrolet},
};

static const char *current_template;

static Node *expand_template(Node *form) {
  /* $N is the argument N, and $@N all from there on. */
  enum { MOST = 5 };
  const char *text = current_template;
  Node *arguments[MOST + 1] = {0};
  bool rest[MOST + 1] = {0};
  for (const char *at = text; (at = strstr(at, "$@")); at += 2)
    rest[atoi(at + 2)] = true;
  for (int i = 1; i <= MOST; i++)
    arguments[i - 1] = rest[i]           ? node_rest(form, i)
                       : i < form->count ? form->items[i]
                                         : node_nil();
  return node_template(text, arguments);
}

static void need_arguments(const Node *form, int arguments) {
  if (form && form->count - 1 < arguments)
    elisp_fail("Wrong number of arguments: %s", form->items[0]->text);
}

Macro elisp_macro(const char *name, const Node *form) {
  for (size_t i = 0; i < sizeof(macros) / sizeof(*macros); i++)
    if (strcmp(macros[i].name, name) == 0) {
      need_arguments(form, macros[i].arguments);
      return macros[i].expand;
    }
  for (size_t i = 0; i < sizeof(templates) / sizeof(*templates); i++)
    if (strcmp(templates[i].name, name) == 0) {
      need_arguments(form, templates[i].arguments);
      current_template = templates[i].expansion;
      return expand_template;
    }
  return NULL;
}
