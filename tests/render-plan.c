#include "render_plan.h"

#include <assert.h>
#include <stdio.h>

typedef struct {
  unsigned calls;
} QueryState;

static int fake_query(void *ctx, size_t pos, size_t limit, size_t *next) {
  QueryState *state = ctx;
  state->calls++;
  if (pos < 4) {
    *next = limit < 4 ? limit : 4;
    return 10;
  }
  if (pos < 9) {
    *next = limit < 9 ? limit : 9;
    return 20;
  }
  *next = limit;
  return 30;
}

int main(void) {
  assert(sizeof(RenderFaceRun) <= 16);
  RenderPlan plan = {0};
  QueryState state = {0};
  RenderPlanKey key = {
      .buffer_identity = &state,
      .edit_serial = 7,
      .property_generation = 11,
      .face_generation = 13,
      .text_scale = 0,
      .start = 0,
      .end = 12,
  };
  assert(render_plan_prepare(&plan, &key, fake_query, &state));
  assert(plan.count == 3 && state.calls == 3 && plan.rebuilds == 1);

  size_t hint = 0;
  const RenderFaceRun *r = render_plan_run_at(&plan, 5, &hint);
  assert(r && r->face_id == 20 && r->start == 4 &&
         render_plan_run_end(&plan, r) == 9);
  r = render_plan_run_at(&plan, 10, &hint);
  assert(r && r->face_id == 30);
  r = render_plan_run_at(&plan, 1, &hint); /* backtracking recovers */
  assert(r && r->face_id == 10);

  RenderPlanKey subset = key;
  subset.start = 2;
  subset.end = 8;
  assert(render_plan_prepare(&plan, &subset, fake_query, &state));
  assert(state.calls == 3 && plan.cache_hits == 1 && plan.rebuilds == 1);

  RenderPlanKey extended = key;
  extended.start = 2;
  extended.end = 15;
  assert(render_plan_prepare(&plan, &extended, fake_query, &state));
  assert(plan.extensions == 1 && plan.key.end == 15);

  RenderPlanKey changed = subset;
  changed.property_generation++;
  assert(render_plan_prepare(&plan, &changed, fake_query, &state));
  assert(plan.rebuilds == 2 && state.calls > 3);

  int remapping = 0;
  size_t calls_before_remap = state.calls;
  RenderPlanKey remapped = key;
  remapped.face_remapping_identity = &remapping;
  assert(render_plan_prepare(&plan, &remapped, fake_query, &state));
  assert(plan.rebuilds == 3 && state.calls > calls_before_remap);

  render_plan_dispose(&plan);
  puts("ok: redisplay plan caches immutable face-run topology");
  return 0;
}
