#!/usr/bin/env bash
set -euo pipefail

root=$(cd -- "$(dirname -- "${BASH_SOURCE[0]}")/.." && pwd)
bin=${GLEMAX_BIN:-$root/glemax}

if [[ ! -x $bin ]]; then
    echo "runtime-purity: binary not found at $bin (run make first)" >&2
    exit 2
fi

deps=$(ldd "$bin" 2>/dev/null || true)
if grep -Eiq 'libguile|libguile' <<<"$deps"; then
    echo "runtime-purity: removed runtime is still linked" >&2
    exit 1
fi
if ! grep -q 'libmonad' <<<"$deps"; then
    echo "runtime-purity: Monad runtime is not linked" >&2
    exit 1
fi

echo "runtime-purity: Monad is linked and Guile is absent"
