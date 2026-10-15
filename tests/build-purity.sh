#!/usr/bin/env bash
set -euo pipefail

root=$(cd -- "$(dirname -- "${BASH_SOURCE[0]}")/.." && pwd)

production_build_config=$(sed '/^# Differential test suite:/,$d' "$root/Makefile")
if grep -Eiq 'guile|libguile' <<<"$production_build_config"; then
    echo "build-purity: production Makefile names the removed runtime" >&2
    exit 1
fi

echo "production build configuration uses Monad only"
