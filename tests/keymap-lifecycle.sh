#!/bin/sh
set -eu

root=$(CDPATH= cd -- "$(dirname -- "$0")/.." && pwd)

# A local map is Scheme-owned but borrowed by Buffer.  Killing the buffer and
# then letting Guile finalize the map must not double-free it.
"$root/glemax" --batch \
  --eval "(define keymap-lifecycle-test (make-sparse-keymap))" \
  --eval "(use-local-map keymap-lifecycle-test)" \
  --eval "(kill-current-buffer)"

echo "ok: keymap lifecycle"
