#pragma once

#include "lisp.h"
#include "textprop.h"
#include <stdbool.h>
#include <stddef.h>
#include <stdint.h>
#include <sys/types.h>
#include <time.h>

typedef struct Buffer Buffer;
typedef struct UndoState UndoState;
typedef struct UndoRecordPool UndoRecordPool;

/* The elements of `buffer-undo-list', by what they are in Lisp */
typedef enum {
  UNDO_INSERT,    /* (START . END) */
  UNDO_DELETE,    /* (TEXT . POSITION), negative if point was after TEXT */
  UNDO_BOUNDARY,  /* nil */
  UNDO_POSITION,  /* POSITION */
  UNDO_MODTIME,   /* (t . TIME): the buffer was not modified until then */
  UNDO_PROPERTY,  /* (nil PROPERTY VALUE START . END) */
  UNDO_APPLY,     /* (apply FUNCTION . ARGUMENTS) */
  UNDO_APPLY_SEL, /* (apply DELTA START END FUNCTION . ARGUMENTS) */
  UNDO_MARKER,    /* (MARKER . ADJUSTMENT), after the deletion it is for */
} UndoType;

typedef struct UndoRecord UndoRecord;

/* What `undo-equiv-table' of Emacs has for a list, or `pending-undo-list'. */
typedef struct {
  enum {
    UNDO_NO_LIST,
    UNDO_LIST,      /* The changes from RECORD on */
    UNDO_ALL,       /* t: nothing is left to undo */
    UNDO_EMPTY,     /* The undo command changed nothing. */
    UNDO_IN_REGION, /* It was one in a region. */
  } kind;
  UndoRecord *record;
} UndoMark;

struct UndoRecord {
  UndoRecord *next; /* The change before this one */
  UndoType type;
  bool selected; /* Made for an undo in the region */
  UndoMark redone; /* If an undo made this list: what is left after that */
  Lisp list;       /* This record and those before it as Lisp sees them */
  size_t published; /* How many those are, if the image has them as they are */
  union {
    struct {
      size_t beg, end;
    } insert;
    struct {
      char *text;
      size_t length, characters;
      size_t position;
      bool point_after;
      TextPropSnapshot properties;
    } del;
    size_t position;
    struct timespec modtime;
    struct {
      Lisp property, value;
      size_t beg, end;
    } property;
    struct {
      Lisp function, arguments;
      ssize_t delta;
      size_t beg, end;
    } apply;
    struct {
      Lisp marker;
      ssize_t adjustment;
    } marker;
  };
};

typedef enum {
  UNDO_CAUSE_NONE,
  UNDO_CAUSE_EXPLICIT,
  UNDO_CAUSE_COMMAND,
  UNDO_CAUSE_TIMER,
  UNDO_CAUSE_AMALGAMATE,
} UndoCause;

struct UndoState {
  UndoRecord *list; /* The newest first */
  bool enabled;     /* Else `buffer-undo-list' is t. */
  uint64_t serial;  /* Differs once the list does */
  size_t new_bytes; /* Since the list was last checked for its size */
  bool changed;     /* Since the last boundary was looked at */
  UndoCause cause;  /* Of the last boundary */
  int amalgamated;  /* So many commands went into the last unit */
  bool amalgamating; /* This buffer was among those they changed. */
  UndoRecord *free_records;
  UndoRecordPool *record_pools;
};

void undo_init(Buffer *buffer);
void undo_cleanup(UndoState *state);
void undo_clear(Buffer *buffer);
void undo_disable(Buffer *buffer);
void undo_enable(Buffer *buffer);
bool undo_enabled(const Buffer *buffer);
void undo_reset_hotpath_profile(void);
uint64_t undo_record_pool_allocations(void);

/* Make `buffer-undo-list' in the image that of BUFFER. */
void undo_list_publish(const Buffer *buffer);

/// Changes, before they are made

void undo_record_insert(Buffer *buffer, size_t beg, size_t end);
/* Takes over TEXT. */
void undo_record_delete(Buffer *buffer, char *text, size_t length,
                        size_t characters, size_t position);
void undo_record_property(Buffer *buffer, size_t beg, size_t end,
                          Lisp property);

/// Commands

void undo_boundary(Buffer *buffer);
/* DEPTH counts the command loops around that of the command. */
void undo_before_command(const char *name, size_t depth);
void undo_after_command(size_t depth);
void undo_timer_tick(void);
/* The command is one of those of which up to 20 are undone together. */
void undo_amalgamate(void);

/* The value of `buffer-undo-list' */
Lisp undo_list_value(const Buffer *buffer);
void undo_list_set(Buffer *buffer, Lisp value);

/* Call FUNCTION, whose changes are not recorded. */
Lisp undo_silently(Lisp function, size_t count, const Lisp *arguments);

void init_undo_bindings(void);
