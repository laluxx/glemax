#pragma once
#include "buffer.h"
#include "wm.h"

typedef struct {
  size_t start;
  size_t end;
  int face_id;
} ModeLineSpan;

typedef struct {
  char *text;
  ModeLineSpan *spans;
  size_t span_count;
  bool visible;
} ModeLineText;

ModeLineText format_mode_line(Window *win);
bool modeline_format_visible(Buffer *buffer);
void free_mode_line_text(ModeLineText *line);

void modeline_frame_tick(void);
float modeline_fps_value(void);
