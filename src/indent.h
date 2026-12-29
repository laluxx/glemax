#pragma once
#include <stdbool.h>
#include <stddef.h>
#include <stdint.h>

/* Indent the line of point as its mode does. */
void indent_line_for_mode(void);

/* As electric-indent-mode does after a newline, and after typing C. */
void indent_after_newline(void);
void indent_after_typing(uint32_t c);

void init_indent_bindings(void);
