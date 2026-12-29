#pragma once
#include "buffer.h"

/* Set the mark at POSITION, and keep the old one in the mark ring. */
void push_mark(size_t position, bool quiet, bool activate);
void push_mark_if_inactive(void); /* Before a command that moves far away */
void pop_mark(void);
void set_mark_command(bool popping);
void marks_forget(Buffer *buffer);

void init_marks_bindings(void);
