#include "debugger_report.h"

#include <assert.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>

static void expect_contains(const char *text, const char *needle) {
  if (strstr(text, needle))
    return;
  fprintf(stderr, "debugger report missing %s:\n%s\n", needle, text);
  abort();
}

static void unicode_span(void *data, LispDebuggerSpanKind kind, size_t start,
                         size_t end, size_t index, const char *text,
                         size_t bytes) {
  (void)index;
  if (kind != DEBUGGER_SPAN_FUNCTION)
    return;
  size_t *count = data;
  assert(bytes == strlen("λ→Ω"));
  assert(memcmp(text, "λ→Ω", bytes) == 0);
  assert(end - start == 3);
  /* Header's Greek character and context's middle dot consume one each. */
  assert(start > 0);
  (*count)++;
}

typedef struct {
  size_t sources;
  size_t functions;
} HostBoundarySpans;

static void host_boundary_span(void *data, LispDebuggerSpanKind kind,
                               size_t start, size_t end, size_t index,
                               const char *text, size_t bytes) {
  (void)start;
  (void)end;
  (void)index;
  HostBoundarySpans *spans = data;
  if (kind == DEBUGGER_SPAN_SOURCE) {
    assert(bytes == strlen("./lisp/rainbow-mode.mon"));
    assert(memcmp(text, "./lisp/rainbow-mode.mon", bytes) == 0);
    spans->sources++;
  } else if (kind == DEBUGGER_SPAN_FUNCTION) {
    spans->functions++;
  }
}

int main(void) {
  const LispDebuggerDiagnostic recursion = {
      .id = 7,
      .condition = "callback-recursion",
      .command = "Monad closure callback",
      .phase = "Monad/C runtime callback",
      .detail = "callback recursion exceeded 32 Monad/C bridge crossings; "
                "disabled the repeating callback to preserve the editor.\n"
                "Callback chain (outermost first):\n"
                "  0  timer-event-handler\n"
                "  1  show-paren-function",
  };
  char *report = lisp_render_debugger_report(&recursion);
  assert(report);
  expect_contains(report, "Diagnostic #7");
  expect_contains(report, "callback-recursion");
  expect_contains(report, "  00  timer-event-handler [bridge]");
  expect_contains(report, "  01  show-paren-function [bridge]");
  expect_contains(report, "Bridge crossings: 2 / 32");
  expect_contains(report,
                  "Repeating callback quarantined; future calls return nil.");
  free(report);

  const LispDebuggerDiagnostic arity = {
      .id = 8,
      .condition = "wrong-number-of-args",
      .command = "describe-function",
      .phase = "interactive dispatch",
      .detail = "wrong-number-of-args: expected one argument",
      .has_arity = 1,
      .actual_arity = 0,
      .minimum_arity = 1,
      .maximum_arity = 1,
  };
  report = lisp_render_debugger_report(&arity);
  assert(report);
  expect_contains(report, "Arity: expected 1..1; received 0");
  assert(!strstr(report, "╭"));
  assert(!strstr(report, "RUNTIME DETAIL"));
  size_t lines = 0;
  for (const char *p = report; *p; p++)
    lines += *p == '\n';
  assert(lines <= 12);
  expect_contains(report, "no Monad evaluator frame snapshot is available");
  free(report);
  const LispDebuggerDiagnostic unicode = {.id = 9,
                                          .condition = "error",
                                          .command = "λ→Ω",
                                          .phase = "interactive dispatch",
                                          .detail = "error: α\r\nβ\r\nγ"};
  report = lisp_render_debugger_report(&unicode);
  assert(report);
  expect_contains(report, "β");
  expect_contains(report, "γ");
  size_t spans = 0;
  lisp_debugger_report_spans(report, unicode_span, &spans);
  assert(spans == 1);
  free(report);

  const LispDebuggerDiagnostic host_boundary = {
      .id = 10,
      .condition = "callback-recursion",
      .command = "./lisp/rainbow-mode.mon",
      .phase = "Monad/C runtime callback",
      .detail = "callback recursion exceeded 32 crossings",
  };
  report = lisp_render_debugger_report(&host_boundary);
  assert(report);
  HostBoundarySpans host_spans = {0};
  lisp_debugger_report_spans(report, host_boundary_span, &host_spans);
  assert(host_spans.sources == 1);
  assert(host_spans.functions == 0);
  free(report);
  return 0;
}
