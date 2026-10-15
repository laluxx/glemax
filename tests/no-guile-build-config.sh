#!/usr/bin/env bash
set -euo pipefail

root=$(cd -- "$(dirname -- "${BASH_SOURCE[0]}")/.." && pwd)

production_build_config=$(sed '/^# Differential test suite:/,$d' "$root/Makefile")
if grep -Eiq 'guile|libguile' <<<"$production_build_config"; then
    echo "no-guile-build-config: production Makefile still names Guile" >&2
    exit 1
fi

echo "production build configuration has no Guile dependency"
