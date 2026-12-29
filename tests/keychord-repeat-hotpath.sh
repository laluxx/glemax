#!/bin/sh
set -eu

root=$(CDPATH= cd -- "$(dirname -- "$0")/.." && pwd)

# GLFW_REPEAT is the event generated while a key remains held.  Keep this
# separate from the PRESS benchmark: repeat must use the same native command
# lane and hook contract without silently falling through to editor defaults.
output=$(GLEMAX_PROFILE_KEY_HOTPATH=1 "$root/glemax" --batch \
  --eval '(begin
             (keychord-process-key-action "a" 1)
             (define (bench n)
               (if (= n 0) 0
                   (begin (keychord-process-key-action "a" 2)
                          (bench (- n 1)))))
             (bench 100))' 2>&1)

profile=$(printf '%s\n' "$output" | grep 'key-hotpath count=')
count=$(printf '%s\n' "$profile" | sed -n 's/.*count=\([0-9][0-9]*\).*/\1/p')
repeat_fast_hits=$(printf '%s\n' "$output" | \
  sed -n 's/.*keychord_repeat_fast_hits=\([0-9][0-9]*\).*/\1/p')
command_ns=$(printf '%s\n' "$profile" | \
  sed -n 's/.*command_ns=\([0-9][0-9]*\).*/\1/p')

if [ "$count" != 101 ]; then
    printf '%s\n' "$output" >&2
    printf '%s\n' 'GLFW_REPEAT events did not complete the native command lifecycle' >&2
    exit 1
fi

# Obsidian counts these only if it is built with OBS_KEYCHORD_PROFILE; its own
# tests/native/keymap_image.c does that.
if ! nm "$root/glemax" 2>/dev/null | grep -q keychord_repeat_fast_hit_count; then
    echo "not counted by this build: repeat_fast_hits"
elif [ -z "$repeat_fast_hits" ] || [ "$repeat_fast_hits" -lt 90 ]; then
    printf '%s\n' "$output" >&2
    printf '%s\n' 'held-key repeats did not use the generation-validated repeat binding cache' >&2
    exit 1
fi

if [ -z "$command_ns" ] || [ "$command_ns" -le 0 ]; then
    printf '%s\n' "$output" >&2
    printf '%s\n' 'repeat events did not execute a measured command body' >&2
    exit 1
fi

printf '%s\n' 'ok: held-key repeat events stay on the cached native lifecycle'
