#!/usr/bin/env bash
set -euo pipefail

root=$(cd -- "$(dirname -- "${BASH_SOURCE[0]}")/.." && pwd)
bin=${GLEMAX_BIN:-$root/glemax}

if [[ ! -x $bin ]]; then
    echo "no-guile-runtime: binary not found at $bin (run make first)" >&2
    exit 2
fi

deps=$(ldd "$bin" 2>/dev/null || true)
if grep -q 'libguile' <<<"$deps"; then
    echo "no-guile-runtime: glemax still links libguile" >&2
    exit 1
fi
if ! grep -q 'libmonad' <<<"$deps"; then
    echo "no-guile-runtime: glemax does not link a Monad runtime" >&2
    exit 1
fi

if rg -n -i 'guile|libguile|SCM|scm_' \
       "$root" --glob '*.{c,h}' --glob '!tests/**' >/dev/null; then
    echo "no-guile-runtime: Guile symbols remain in the editor sources" >&2
    exit 1
fi

echo "Monad is the only embedded language runtime"
