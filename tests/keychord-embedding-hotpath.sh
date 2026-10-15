#!/bin/sh
set -eu

root=$(CDPATH= cd -- "$(dirname -- "$0")/.." && pwd)

# Dynamic Monad procedures must remain callable through the retained keymap
# identity, and the command-loop state binding must become a stable cached
# host write after the first dispatch.  This is deliberately separate from
# keychord-hotpath.sh: ordinary self-insert uses the native lane and should
# not cross the dynamic evaluator at all.
output=$(GLEMAX_PROFILE_KEY_HOTPATH=1 "$root/glemax" --batch \
  --eval '(begin
             (keymap-global-set "C-c z" (lambda () 42))
             (garbage-collect)
             (define (bench n)
               (if (= n 0) 0
                   (begin (keychord-process-key "C-c z")
                          (bench (- n 1)))))
             (bench 100))' 2>&1)

profile=$(printf '%s\n' "$output" | grep 'key-hotpath count=')
count=$(printf '%s\n' "$profile" | sed -n 's/.*count=\([0-9][0-9]*\).*/\1/p')
fast_writes=$(printf '%s\n' "$output" | \
  sed -n 's/.*interactive_proc_fast_writes=\([0-9][0-9]*\).*/\1/p')
name_cache_hits=$(printf '%s\n' "$output" | \
  sed -n 's/.*interactive_command_name_cache_hits=\([0-9][0-9]*\).*/\1/p')
dispatch_name_cache_hits=$(printf '%s\n' "$output" | \
  sed -n 's/.*interactive_dispatch_name_cache_hits=\([0-9][0-9]*\).*/\1/p')

if [ "$count" != 100 ]; then
    printf '%s\n' "$output" >&2
    printf '%s\n' 'dynamic Monad command lifecycle did not process all events' >&2
    exit 1
fi

# The first call seeds the cache; every later command writes the live
# current-interactive-proc value and its reset through the cached binding.
if [ -z "$fast_writes" ] || [ "$fast_writes" -lt 190 ]; then
    printf '%s\n' "$output" >&2
    printf '%s\n' 'dynamic command state still crossed the generic binding lookup path' >&2
    exit 1
fi

if [ -z "$name_cache_hits" ] || [ "$name_cache_hits" -lt 90 ]; then
    printf '%s\n' "$output" >&2
    printf '%s\n' 'dynamic command names were not read from the binding cache on each event' >&2
    exit 1
fi

if [ -z "$dispatch_name_cache_hits" ] || \
   [ "$dispatch_name_cache_hits" -lt 90 ]; then
    printf '%s\n' "$output" >&2
    printf '%s\n' 'dynamic command canonicalization still rediscovered procedure metadata' >&2
    exit 1
fi

printf '%s\n' 'ok: dynamic Monad command dispatch keeps a stable cached command-state binding'
