#ifndef GLEMAX_DEBUGGER_REPORT_H
#define GLEMAX_DEBUGGER_REPORT_H

#include <stddef.h>
#include <stdint.h>

typedef struct LispDebuggerDiagnostic {
  uint64_t id;
  const char *condition;
  const char *command;
  const char *phase;
  const char *detail;
  int has_arity;
  size_t actual_arity;
  size_t minimum_arity;
  size_t maximum_arity;
} LispDebuggerDiagnostic;

/* Return a newly allocated, human-readable report. The renderer is pure with
 * respect to editor and Monad state so its formatting contract is testable
 * without entering the failing evaluator recursively. */
char *lisp_render_debugger_report(const LispDebuggerDiagnostic *diagnostic);

/* Spans use character positions, as Emacs text properties do, never UTF-8
 * byte offsets.  The callback borrows TEXT only for the duration of the call.
 */
typedef enum {
  DEBUGGER_SPAN_ERROR,
  DEBUGGER_SPAN_CONTEXT,
  DEBUGGER_SPAN_FRAME,
  DEBUGGER_SPAN_FUNCTION,
  DEBUGGER_SPAN_SOURCE
} LispDebuggerSpanKind;
typedef void (*LispDebuggerSpanVisitor)(void *data, LispDebuggerSpanKind kind,
                                        size_t start, size_t end,
                                        size_t frame_index, const char *text,
                                        size_t bytes);
void lisp_debugger_report_spans(const char *report,
                                LispDebuggerSpanVisitor visitor, void *data);

#endif
