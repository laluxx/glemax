#pragma once
#include "buffer.h"
#include "wm.h"

/* Text that a `:propertize' form says something about.  START and END are byte
 * offsets, and LEFT and RIGHT the horizontal extent it was drawn at. */
typedef struct ModeLineSpan {
  size_t start, end;
  int face_id; // -1 for the mode line's own
  int mouse_face_id;
  Lisp help_echo; // Owned, or NULL
  Lisp map;       // Alist from mouse buttons to commands; owned, or NULL
  float left, right;
} ModeLineSpan;

typedef struct ModeLineText {
  char *text;
  size_t length;
  ModeLineSpan *spans;
  size_t span_count;
  size_t align_right_at; // Where text aligned to the right edge begins
  bool aligns_right;
  bool shows_fps;
  bool visible;
  bool from_text; // Starts where the text of the window does
} ModeLineText;

ModeLineText format_mode_line(Window *win);
/* The text of FORMAT, which is like `mode-line-format'.  Free it. */
char *mode_line_string(Window *window, Lisp format);
bool modeline_format_visible(Buffer *buffer);
bool header_line_format_visible(Buffer *buffer);
void free_mode_line_text(ModeLineText *line);

/* The window's current mode line, kept until the next call for it. */
ModeLineText *window_mode_line(Window *window);
ModeLineText *window_header_line(Window *window);
/* Have every mode line expanded again. */
void force_mode_line_update(void);

/* The span drawn at X in WINDOW's mode line, or NULL. */
ModeLineSpan *mode_line_span_at(Window *window, float x);
/* The command SPAN binds to BUTTON, such as "mouse-1", or NULL. */
const char *mode_line_span_command(const ModeLineSpan *span,
                                   const char *button);

void init_modeline_bindings(void);
void modeline_note_frame(double seconds);
float modeline_fps_value(void);
