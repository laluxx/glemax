#ifndef PREFIX_ARG_H
#define PREFIX_ARG_H

#include "lisp.h"
#include "obsidian.h"
#include <stdbool.h>

/* A prefix argument as the user gave it. */
typedef struct {
  enum {
    PREFIX_NONE,
    PREFIX_REPEAT, /* C-u alone, or several of them: 4, 16, ... */
    PREFIX_MINUS,  /* Just a minus sign */
    PREFIX_NUMBER,
  } kind;
  int value;
} PrefixArg;

/* That of the running command, `current-prefix-arg' in Lisp. */
PrefixArg prefix_arg(void);
/* The argument typed for the next command. */
PrefixArg prefix_arg_prepared(void);
void prefix_arg_prepare(PrefixArg argument);
void prefix_arg_set(PrefixArg argument);
int get_prefix_arg(void); /* As a number: 1 for none */
void set_prefix_arg(int value);
void clear_prefix_arg(void);
bool prefix_arg_is_set(void);
bool prefix_arg_is_number(void);

Lisp prefix_arg_to_lisp(PrefixArg argument);
bool prefix_arg_from_lisp(Lisp value, PrefixArg *argument);

/* A command starts with the argument that the ones before it built up. */
void prefix_arg_begin_command(const char *command);
void prefix_arg_end_command(void);
/* Lisp gave SYMBOL the value VALUE. */
void prefix_arg_variable_changed(Lisp symbol, Lisp value);

bool bind_command_in_map(KeyChordMap *map, const char *notation,
                         const char *command);

/* Commands; NOTATION is the key that ran them. */
void universal_argument(void);
void negative_argument(void);
void digit_argument(const char *notation);

#endif
