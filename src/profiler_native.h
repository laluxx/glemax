#pragma once

#include "lisp.h"

#include <stdbool.h>
#include <stdint.h>
#include <stdio.h>

void profiler_native_init(void);
void profiler_keep_call_stack(bool keep); // Even while no profiler runs
bool profiler_native_cpu_start(uint64_t interval_ns);
void profiler_native_cpu_stop(void);
bool profiler_native_memory_start(void);
void profiler_native_memory_stop(void);
void profiler_native_reset(void);
void profiler_native_append(FILE *out);
