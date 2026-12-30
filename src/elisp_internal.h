#pragma once
#include "elisp.h"
#include <stddef.h>

/// Source as data

typedef enum NodeKind {
  NODE_SYMBOL,
  NODE_STRING,
  NODE_NUMBER,
  NODE_LIST, /* Not empty: that is the symbol nil */
  NODE_VECTOR,
} NodeKind;

typedef struct Node {
  NodeKind kind;
  int line; /* 0 if it is not from the source */
  int count;
  const char *text;
  struct Node **items;
  struct Node *tail; /* What follows the dot in a list */
} Node;

/* What a name means where a form is. */
typedef struct Scope {
  const char *name, *as;
  bool function; /* AS holds a function to call, from `cl-flet' */
  const struct Scope *outer;
} Scope;

void *elisp_allocate(size_t size);
_Noreturn void elisp_fail(const char *format, ...)
    __attribute__((format(printf, 1, 2)));

Node *node_symbol(const char *name);
Node *node_number(long number);
Node *node_list(int count, Node *const *items); /* Copies ITEMS */
Node *node_nil(void);
Node *node_quote(Node *node);
Node *node_rest(const Node *list, int from); /* A list, or nil */
Node *node_append(Node *list, Node *item);   /* LIST is changed */
Node *node_unique(const char *name);         /* A symbol nobody uses */
Node *node_progn(Node *forms);               /* FORMS as one form */
Node *node_format(const char *format, ...) __attribute__((format(printf, 1, 2)));
bool node_is(const Node *node, const char *symbol);
bool node_is_nil(const Node *node);
bool node_is_symbol(const Node *node); /* One that can be a variable */
bool node_is_list(const Node *node);
bool node_is_call(const Node *node, const char *function);
bool node_mentions(const Node *node, const char *symbol);

/* TEXT as a form, where $1 is the first of NODES, and $@1 its elements.  A name
 * that ends in # is one nobody uses. */
Node *node_template(const char *text, Node *const *nodes);
#define TEMPLATE(text, ...) node_template(text, (Node *[]){__VA_ARGS__, NULL})

/// Expansion

/* A macro: FORM as another form, which is still to be expanded. */
typedef Node *(*Macro)(Node *form);
/* The macro NAME, or NULL.  FORM, the call or NULL, must have its arguments. */
Macro elisp_macro(const char *name, const Node *form);

/* Generic functions of this file, and those that exist already */
void elisp_note_generic(const char *name);
bool elisp_has_generic(const char *name);

/* The slots of a structure, for those that include it */
void elisp_note_structure(const char *name, const Node *slots);
Node *elisp_structure_slots(const char *name);

Node *elisp_place_set(Node *place, Node *value); /* (setf PLACE VALUE) */

/* The function NAME takes MINIMUM to MAXIMUM arguments, -1 for any number, of
 * which NAMED are not in its &rest parameter. */
void elisp_note_function(const char *name, int minimum, int maximum,
                         int named);
void elisp_note_variable(const char *name);
