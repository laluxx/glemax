#!/bin/sh
set -eu

root=$(CDPATH= cd -- "$(dirname -- "$0")/.." && pwd)
log=$(mktemp "${TMPDIR:-/tmp}/glemax-frame-config.XXXXXX")
trap 'rm -f "$log"' EXIT

# The headless probe executes the exact frame configuration refresh used by
# glemax_render_frames_once(), repeatedly after startup has warmed the image.
# A frame must not re-enter Monad reflection for immutable-shape global scalar
# reads.  One cold read is acceptable; the steady-state loop must be zero.
GLEMAX_PROFILE_FRAME_CONFIG=1 "$root/glemax" --batch --eval '(kill-emacs)' \
    >"$log" 2>&1

line=$(grep '^frame-config-hotpath ' "$log")
steady=$(printf '%s\n' "$line" | sed -n 's/.* steady_reflections=\([0-9][0-9]*\).*/\1/p')
[ -n "$steady" ]
steady_ns=$(printf '%s\n' "$line" | sed -n 's/.* steady_ns=\([0-9][0-9]*\).*/\1/p')
[ -n "$steady_ns" ]

if [ "$steady" -ne 0 ]; then
    echo "FAIL: frame scalar refresh still reflects steady-state globals"
    cat "$log"
    exit 1
fi

# 1,000 refreshes should remain a sub-frame-scale operation on this host.
# This catches accidental reintroduction of boxed evaluator calls while
# leaving ample room for scheduler and CI variance.
if [ "$steady_ns" -gt 25000000 ]; then
    echo "FAIL: frame scalar refresh is too slow (${steady_ns}ns/1000)"
    cat "$log"
    exit 1
fi

echo "ok: frame scalar refresh has no steady-state Monad reflection"
