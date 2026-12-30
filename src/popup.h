#pragma once
#include "lisp.h"
#include "wm.h"
#include <stdbool.h>
#include <stddef.h>

/* Cards of text over the windows, such as the completions at point.  Lisp says
 * what is in one with (popup--show NAME ROWS OPTIONS); see popup.c. */

/* Where in WINDOW drawing has to report the place of a character, or SIZE_MAX. */
size_t popup_anchor_in(const Window *window);
void popup_note_anchor(float x);
/* The cursor of the selected window. */
void popup_note_cursor(float x, float y, float height);

/* After the windows. */
void popup_draw(void);

/* Whether there is a popup at X and Y, which is told of the EVENT: `click',
 * `up' or `down'. */
bool popup_mouse(float x, float y, const char *event);

void init_popup_bindings(void);
void init_unicode_data(void); // In unicode_data.c
