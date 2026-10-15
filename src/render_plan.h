#pragma once

#include <stdbool.h>
#include <stddef.h>
#include <stdint.h>

typedef struct {
  size_t start;
  int face_id;
} RenderFaceRun;

typedef struct {
  const void *buffer_identity;
  uint64_t edit_serial;
  uint64_t property_generation;
  uint64_t face_generation;
  const void *face_remapping_identity;
  int text_scale;
  size_t start;
  size_t end;
} RenderPlanKey;

typedef int (*RenderFaceQuery)(void *context, size_t pos, size_t limit,
                               size_t *next_change);

typedef struct RenderPlan {
  RenderPlanKey key;
  RenderFaceRun *runs;
  size_t count;
  size_t capacity;
  bool valid;
  uint64_t cache_hits;
  uint64_t rebuilds;
  uint64_t extensions;
} RenderPlan;

/* Zero-initialization is a valid empty plan. */
void render_plan_dispose(RenderPlan *plan);
void render_plan_invalidate(RenderPlan *plan);

/* Prepare immutable face-run topology for [key.start,key.end).  A plan is
 * reusable while semantic generations match and its cached range contains the
 * requested range.  This makes idle redisplay allocation/query free while
 * remaining conservative across edits, property changes, theme changes, zoom,
 * and viewport movement. */
bool render_plan_prepare(RenderPlan *plan, const RenderPlanKey *key,
                         RenderFaceQuery query, void *context);

/* Locate the run containing POS. HINT is a caller-owned monotonic cursor; the
 * helper also recovers from wraps/backtracking with a binary search. */
const RenderFaceRun *render_plan_run_at(const RenderPlan *plan, size_t pos,
                                        size_t *hint);
size_t render_plan_run_end(const RenderPlan *plan, const RenderFaceRun *run);
