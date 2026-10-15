#include "render_plan.h"

#include <stdlib.h>
#include <string.h>

static bool same_semantics(const RenderPlanKey *a, const RenderPlanKey *b) {
  return a->buffer_identity == b->buffer_identity &&
         a->edit_serial == b->edit_serial &&
         a->property_generation == b->property_generation &&
         a->face_generation == b->face_generation &&
         a->face_remapping_identity == b->face_remapping_identity &&
         a->text_scale == b->text_scale;
}

static bool contains_range(const RenderPlanKey *cached,
                           const RenderPlanKey *wanted) {
  return cached->start <= wanted->start && cached->end >= wanted->end;
}

static bool ensure_capacity(RenderPlan *plan, size_t need) {
  if (need <= plan->capacity)
    return true;
  size_t capacity = plan->capacity ? plan->capacity : 64;
  while (capacity < need) {
    if (capacity > SIZE_MAX / 2)
      return false;
    capacity *= 2;
  }
  RenderFaceRun *grown = realloc(plan->runs, capacity * sizeof(*grown));
  if (!grown)
    return false;
  plan->runs = grown;
  plan->capacity = capacity;
  return true;
}

void render_plan_dispose(RenderPlan *plan) {
  if (!plan)
    return;
  free(plan->runs);
  memset(plan, 0, sizeof(*plan));
}

void render_plan_invalidate(RenderPlan *plan) {
  if (!plan)
    return;
  plan->valid = false;
  plan->count = 0;
}

bool render_plan_prepare(RenderPlan *plan, const RenderPlanKey *key,
                         RenderFaceQuery query, void *context) {
  if (!plan || !key || !query || key->end < key->start)
    return false;

  if (plan->valid && same_semantics(&plan->key, key) &&
      contains_range(&plan->key, key)) {
    plan->cache_hits++;
    return true;
  }

  /* Sequential scrolling normally advances the viewport by only a line or
   * two.  Preserve already prepared runs and append the newly exposed tail
   * instead of rebuilding the whole visible topology.  Bound retention so a
   * long browsing session does not turn the window cache into a second copy
   * of the buffer's property store. */
  if (plan->valid && same_semantics(&plan->key, key) &&
      key->start >= plan->key.start && key->start <= plan->key.end &&
      key->end > plan->key.end) {
    size_t wanted_span = key->end - key->start;
    size_t retained_span = key->end - plan->key.start;
    bool bounded = wanted_span == 0 || wanted_span > SIZE_MAX / 4 ||
                   retained_span <= wanted_span * 4;
    if (bounded) {
      size_t pos = plan->key.end;
      while (pos < key->end) {
        size_t next = key->end;
        int face_id = query(context, pos, key->end, &next);
        if (next <= pos || next > key->end)
          next = key->end;
        if (!plan->count || plan->runs[plan->count - 1].face_id != face_id) {
          if (!ensure_capacity(plan, plan->count + 1))
            return false;
          plan->runs[plan->count++] = (RenderFaceRun){
              .start = pos,
              .face_id = face_id,
          };
        }
        pos = next;
      }
      plan->key.end = key->end;
      plan->extensions++;
      return true;
    }
  }

  plan->count = 0;
  plan->valid = false;

  size_t pos = key->start;
  while (pos < key->end) {
    size_t next = key->end;
    int face_id = query(context, pos, key->end, &next);
    if (next <= pos || next > key->end)
      next = key->end;
    if (!ensure_capacity(plan, plan->count + 1))
      return false;
    plan->runs[plan->count++] = (RenderFaceRun){
        .start = pos,
        .face_id = face_id,
    };
    pos = next;
  }

  plan->key = *key;
  plan->valid = true;
  plan->rebuilds++;
  return true;
}

const RenderFaceRun *render_plan_run_at(const RenderPlan *plan, size_t pos,
                                        size_t *hint) {
  if (!plan || !plan->valid || !plan->count || pos < plan->key.start ||
      pos >= plan->key.end)
    return NULL;

  size_t i = hint && *hint < plan->count ? *hint : 0;
  if (pos >= plan->runs[i].start &&
      pos < render_plan_run_end(plan, &plan->runs[i])) {
    if (hint)
      *hint = i;
    return &plan->runs[i];
  }

  if (pos >= plan->runs[i].start) {
    while (++i < plan->count) {
      if (pos < plan->runs[i].start)
        break;
      if (pos < render_plan_run_end(plan, &plan->runs[i])) {
        if (hint)
          *hint = i;
        return &plan->runs[i];
      }
    }
  }

  size_t lo = 0, hi = plan->count;
  while (lo < hi) {
    size_t mid = lo + (hi - lo) / 2;
    if (plan->runs[mid].start <= pos)
      lo = mid + 1;
    else
      hi = mid;
  }
  if (lo > 0) {
    size_t found = lo - 1;
    if (pos < render_plan_run_end(plan, &plan->runs[found])) {
      if (hint)
        *hint = found;
      return &plan->runs[found];
    }
  }
  return NULL;
}

size_t render_plan_run_end(const RenderPlan *plan, const RenderFaceRun *run) {
  if (!plan || !plan->valid || !run || !plan->count)
    return 0;
  size_t index = (size_t)(run - plan->runs);
  if (index >= plan->count)
    return plan->key.end;
  return index + 1 < plan->count ? plan->runs[index + 1].start : plan->key.end;
}
