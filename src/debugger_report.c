#include "debugger_report.h"

#include <stdarg.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>

typedef struct ReportBuilder {
  char *text;
  size_t length;
  size_t capacity;
} ReportBuilder;

static int report_reserve(ReportBuilder *builder, size_t additional) {
  if (additional > SIZE_MAX - builder->length - 1)
    return 0;
  size_t needed = builder->length + additional + 1;
  if (needed <= builder->capacity)
    return 1;
  size_t capacity = builder->capacity ? builder->capacity : 1024;
  while (capacity < needed) {
    if (capacity > SIZE_MAX / 2) {
      capacity = needed;
      break;
    }
    capacity *= 2;
  }
  char *grown = realloc(builder->text, capacity);
  if (!grown)
    return 0;
  builder->text = grown;
  builder->capacity = capacity;
  return 1;
}

static int report_appendf(ReportBuilder *builder, const char *format, ...) {
  va_list args;
  va_start(args, format);
  va_list copy;
  va_copy(copy, args);
  int required = vsnprintf(NULL, 0, format, copy);
  va_end(copy);
  if (required < 0 || !report_reserve(builder, (size_t)required)) {
    va_end(args);
    return 0;
  }
  (void)vsnprintf(builder->text + builder->length,
                  builder->capacity - builder->length, format, args);
  va_end(args);
  builder->length += (size_t)required;
  return 1;
}

static int report_append_lines(ReportBuilder *builder, const char *text,
                               size_t length) {
  size_t offset = 0;
  while (offset < length) {
    size_t end = offset;
    while (end < length && text[end] != '\n')
      end++;
    size_t next = end + (end < length && text[end] == '\n');
    while (end > offset && text[end - 1] == '\r')
      end--;
    if (!report_appendf(builder, "    %.*s\n", (int)(end - offset),
                        text + offset))
      return 0;
    offset = next;
  }
  return 1;
}

static int report_append_callback_frames(ReportBuilder *builder,
                                         const LispDebuggerDiagnostic *d,
                                         const char *chain) {
  static const char marker[] = "Callback chain (outermost first):";
  const char *line = strchr(chain, '\n');
  const char *scan = line ? line + 1 : chain + sizeof(marker) - 1;
  unsigned bridge_limit = 0;
  (void)sscanf(d->detail,
               "callback recursion exceeded %u Monad/C bridge crossings",
               &bridge_limit);
  size_t frame_count = 0;
  while (*scan) {
    while (*scan == '\n' || *scan == '\r' || *scan == ' ' || *scan == '\t')
      scan++;
    if (!*scan)
      break;
    char *end = NULL;
    unsigned long frame_number = strtoul(scan, &end, 10);
    if (end == scan || frame_number > UINT32_MAX)
      break;
    while (*end == ' ' || *end == '\t')
      end++;
    const char *frame_end = strchr(end, '\n');
    if (!frame_end)
      frame_end = end + strlen(end);
    while (frame_end > end && (frame_end[-1] == '\r' || frame_end[-1] == ' '))
      frame_end--;
    if (!report_appendf(builder, "  %02lu  %.*s [bridge]\n", frame_number,
                        (int)(frame_end - end), end))
      return 0;
    frame_count++;
    scan = *frame_end ? frame_end + 1 : frame_end;
  }
  if (bridge_limit)
    return report_appendf(builder, "Bridge crossings: %zu / %u\n", frame_count,
                          bridge_limit);
  return report_appendf(builder, "Bridge frames captured: %zu\n", frame_count);
}

char *lisp_render_debugger_report(const LispDebuggerDiagnostic *diagnostic) {
  if (!diagnostic)
    return NULL;
  const char *condition = diagnostic->condition && *diagnostic->condition
                              ? diagnostic->condition
                              : "unknown-condition";
  const char *command = diagnostic->command && *diagnostic->command
                            ? diagnostic->command
                            : "<anonymous>";
  const char *phase = diagnostic->phase && *diagnostic->phase
                          ? diagnostic->phase
                          : "unknown host boundary";
  const char *detail = diagnostic->detail && *diagnostic->detail
                           ? diagnostic->detail
                           : "no diagnostic message was supplied";
  const char *chain = strstr(detail, "Callback chain (outermost first):");
  const char *summary_end = strchr(detail, '\n');
  if (!summary_end || (chain && chain < summary_end))
    summary_end = chain ? chain : detail + strlen(detail);
  size_t summary_length = (size_t)(summary_end - detail);
  size_t runtime_detail_length =
      chain ? (size_t)(chain - detail) : strlen(detail);
  while (runtime_detail_length && (detail[runtime_detail_length - 1] == '\n' ||
                                   detail[runtime_detail_length - 1] == '\r'))
    runtime_detail_length--;

  ReportBuilder builder = {0};
  int ok = report_appendf(&builder,
                          "Debugger entered--Monad error: (%s)\n"
                          "  %.*s\n"
                          "Diagnostic #%llu  ·  %s\n",
                          condition, (int)summary_length, detail,
                          (unsigned long long)diagnostic->id, phase);
  if (ok && diagnostic->has_arity) {
    if (diagnostic->maximum_arity == SIZE_MAX)
      ok = report_appendf(&builder, "Arity: expected %zu..∞; received %zu\n",
                          diagnostic->minimum_arity, diagnostic->actual_arity);
    else
      ok = report_appendf(&builder, "Arity: expected %zu..%zu; received %zu\n",
                          diagnostic->minimum_arity, diagnostic->maximum_arity,
                          diagnostic->actual_arity);
  }
  /* Preserve additional evidence once, without repeating the summary. */
  const char *extra = summary_end;
  while (*extra == '\n' || *extra == '\r')
    extra++;
  if (ok && !diagnostic->has_arity && extra < detail + runtime_detail_length)
    ok = report_append_lines(&builder, extra,
                             (size_t)(detail + runtime_detail_length - extra));
  if (ok && chain) {
    ok = report_append_callback_frames(&builder, diagnostic, chain);
  } else if (ok) {
    ok = report_appendf(&builder,
                        "  00  %s [host boundary]\n"
                        "    no Monad evaluator frame snapshot is available\n",
                        command);
  }
  if (ok && (strstr(detail, "disabled the repeating callback") ||
             strstr(detail, "disabled repeating procedure"))) {
    ok = report_appendf(
        &builder, "Repeating callback quarantined; future calls return nil.\n");
  }
  if (!ok) {
    free(builder.text);
    return NULL;
  }
  return builder.text;
}

static size_t report_characters(const char *start, const char *end) {
  size_t count = 0;
  for (; start < end; start++)
    count += ((unsigned char)*start & 0xc0) != 0x80;
  return count;
}

static int has_suffix(const char *text, size_t length, const char *suffix) {
  size_t suffix_length = strlen(suffix);
  return length >= suffix_length &&
         memcmp(text + length - suffix_length, suffix, suffix_length) == 0;
}

static int is_host_boundary_source(const char *name, size_t name_length,
                                   const char *line_end, const char *name_end) {
  static const char marker[] = " [host boundary]";
  size_t marker_length = sizeof(marker) - 1;
  if ((size_t)(line_end - name_end) != marker_length ||
      memcmp(name_end, marker, marker_length) != 0 ||
      !memchr(name, '/', name_length))
    return 0;
  return has_suffix(name, name_length, ".mon") ||
         has_suffix(name, name_length, ".el") ||
         has_suffix(name, name_length, ".scm");
}

void lisp_debugger_report_spans(const char *report,
                                LispDebuggerSpanVisitor visitor, void *data) {
  if (!report || !visitor)
    return;
  size_t position = 0;
  for (const char *line = report; *line;) {
    const char *end = strchr(line, '\n');
    if (!end)
      end = line + strlen(line);
    size_t length = report_characters(line, end);
    LispDebuggerSpanKind kind = DEBUGGER_SPAN_CONTEXT;
    if (line == report)
      kind = DEBUGGER_SPAN_ERROR;
    char *number_end = NULL;
    unsigned long index = strtoul(line, &number_end, 10);
    if (line[0] == ' ' && line[1] == ' ' && line[2] >= '0' && line[2] <= '9' &&
        number_end && number_end[0] == ' ' && number_end[1] == ' ') {
      const char *name = number_end + 2;
      const char *name_end = end;
      const char *suffix = strstr(name, " [");
      if (suffix && suffix < end)
        name_end = suffix;
      size_t name_length = (size_t)(name_end - name);
      visitor(data, DEBUGGER_SPAN_FRAME, position, position + length, index,
              name, name_length);
      if (is_host_boundary_source(name, name_length, end, name_end)) {
        size_t source_start = position + report_characters(line, name);
        size_t source_end = source_start + report_characters(name, name_end);
        visitor(data, DEBUGGER_SPAN_SOURCE, source_start, source_end, index,
                name, name_length);
      } else {
        visitor(data, DEBUGGER_SPAN_FUNCTION,
                position + report_characters(line, name),
                position + report_characters(line, name_end), index, name,
                name_length);
      }
    } else {
      visitor(data, kind, position, position + length, 0, line,
              (size_t)(end - line));
    }
    position += length + (*end == '\n');
    line = *end ? end + 1 : end;
  }
}
