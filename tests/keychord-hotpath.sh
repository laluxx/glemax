#!/bin/sh
set -eu

root=$(CDPATH= cd -- "$(dirname -- "$0")/.." && pwd)

# Run the actual physical-key lifecycle (before hook, native command, after
# hook) in headless mode.  This is deliberately a structural regression test:
# image reflection may be paid once to seed a scalar cache, but it must not
# enumerate the complete Monad binding table for every key.
output=$(GLEMAX_PROFILE_KEY_HOTPATH=1 "$root/glemax" --batch \
  --eval '(begin (define (bench n) (if (= n 0) 0 (begin (keychord-process-key "a") (bench (- n 1))))) (bench 100))' \
  2>&1)

profile=$(printf '%s\n' "$output" | grep 'key-hotpath count=')
count=$(printf '%s\n' "$profile" | sed -n 's/.*count=\([0-9][0-9]*\).*/\1/p')
enumerations=$(printf '%s\n' "$output" | \
  sed -n 's/.*image_binding_enumerations=\([0-9][0-9]*\).*/\1/p')
scroll_fast_hits=$(printf '%s\n' "$output" | \
  sed -n 's/.*scroll_cache_fast_hits=\([0-9][0-9]*\).*/\1/p')
scroll_visibility_fast_hits=$(printf '%s\n' "$output" | \
  sed -n 's/.*scroll_visibility_fast_hits=\([0-9][0-9]*\).*/\1/p')
paren_fast_skips=$(printf '%s\n' "$output" | \
  sed -n 's/.*show_paren_fast_skips=\([0-9][0-9]*\).*/\1/p')
goal_fast_updates=$(printf '%s\n' "$output" | \
  sed -n 's/.*goal_cache_fast_updates=\([0-9][0-9]*\).*/\1/p')
prefix_fast_reads=$(printf '%s\n' "$output" | \
  sed -n 's/.*prefix_cache_fast_reads=\([0-9][0-9]*\).*/\1/p')
newline_fast_updates=$(printf '%s\n' "$output" | \
  sed -n 's/.*newline_cache_fast_updates=\([0-9][0-9]*\).*/\1/p')
post_self_insert_fast_skips=$(printf '%s\n' "$output" | \
  sed -n 's/.*post_self_insert_fast_skips=\([0-9][0-9]*\).*/\1/p')
shader_event_reuses=$(printf '%s\n' "$output" | \
  sed -n 's/.*shader_insert_event_reuses=\([0-9][0-9]*\).*/\1/p')
undo_pool_allocations=$(printf '%s\n' "$output" | \
  sed -n 's/.*undo_record_pool_allocations=\([0-9][0-9]*\).*/\1/p')
lookup_cache_hits=$(printf '%s\n' "$output" | \
  sed -n 's/.*keychord_lookup_cache_hits=\([0-9][0-9]*\).*/\1/p')
command_ns=$(printf '%s\n' "$profile" | \
  sed -n 's/.*command_ns=\([0-9][0-9]*\).*/\1/p')

if [ "$count" != 100 ]; then
    printf '%s\n' "$output" >&2
    printf '%s\n' 'key lifecycle did not process all benchmark events' >&2
    exit 1
fi

if [ -z "$enumerations" ] || [ "$enumerations" -gt 3 ]; then
    printf '%s\n' "$output" >&2
    printf '%s\n' 'Monad image binding enumeration regressed into the key loop' >&2
    exit 1
fi

if [ -z "$scroll_fast_hits" ] || [ -z "$scroll_visibility_fast_hits" ] || \
   [ $((scroll_fast_hits + scroll_visibility_fast_hits)) -lt 90 ]; then
    printf '%s\n' "$output" >&2
    printf '%s\n' 'window scroll rescanned cursor geometry during ordinary typing' >&2
    exit 1
fi

if [ -z "$scroll_visibility_fast_hits" ] || [ "$scroll_visibility_fast_hits" -lt 90 ]; then
    printf '%s\n' "$output" >&2
    printf '%s\n' 'window scroll repeated fixed font/display lookups inside the viewport' >&2
    exit 1
fi

if [ -z "$paren_fast_skips" ] || [ "$paren_fast_skips" -lt 90 ]; then
    printf '%s\n' "$output" >&2
    printf '%s\n' 'show-paren rescanned or mutated text properties during ordinary typing' >&2
    exit 1
fi

if [ -z "$goal_fast_updates" ] || [ "$goal_fast_updates" -lt 90 ]; then
    printf '%s\n' "$output" >&2
    printf '%s\n' 'goal-column bookkeeping rebuilt the buffer-local image state during typing' >&2
    exit 1
fi

if [ -z "$prefix_fast_reads" ] || [ "$prefix_fast_reads" -lt 90 ]; then
    printf '%s\n' "$output" >&2
    printf '%s\n' 'prefix argument reads crossed the dynamic binding layer during typing' >&2
    exit 1
fi

if [ -z "$command_ns" ] || [ "$command_ns" -le 0 ]; then
    printf '%s\n' "$output" >&2
    printf '%s\n' 'key lifecycle did not report native command-body time' >&2
    exit 1
fi

if [ -z "$newline_fast_updates" ] || [ "$newline_fast_updates" -lt 90 ]; then
    printf '%s\n' "$output" >&2
    printf '%s\n' 'ordinary insertion rebuilt the complete newline cache' >&2
    exit 1
fi

if [ -z "$post_self_insert_fast_skips" ] || [ "$post_self_insert_fast_skips" -lt 90 ]; then
    printf '%s\n' "$output" >&2
    printf '%s\n' 'empty post-self-insert-hook crossed the hook lookup path' >&2
    exit 1
fi

if [ -z "$shader_event_reuses" ] || [ "$shader_event_reuses" -lt 90 ]; then
    printf '%s\n' "$output" >&2
    printf '%s\n' 'ordinary insertion allocated a new shader event for every character' >&2
    exit 1
fi

if [ -z "$undo_pool_allocations" ] || [ "$undo_pool_allocations" -gt 8 ]; then
    printf '%s\n' "$output" >&2
    printf '%s\n' 'ordinary insertion allocated undo records individually' >&2
    exit 1
fi

if [ -z "$lookup_cache_hits" ] || [ "$lookup_cache_hits" -lt 90 ]; then
    printf '%s\n' "$output" >&2
    printf '%s\n' 'physical key dispatch linearly scanned the keymap' >&2
    exit 1
fi

printf '%s\n' "ok: physical key lifecycle keeps image enumeration outside the hot loop"
