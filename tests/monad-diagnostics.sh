#!/usr/bin/env bash
set -euo pipefail

root=$(cd "$(dirname "${BASH_SOURCE[0]}")/.." && pwd)
bin=${GLEMAX_BIN:-$root/glemax}

set +e
output=$(
  cd "$root"
  "$bin" --batch --eval='(load "tests/fixtures/diagnostic-missing.mon")' 2>&1
)
status=$?
set -e

if [[ $status -ne 0 ]]; then
  echo "diagnostic regression: failed module terminated startup (status $status)" >&2
  exit 1
fi
if grep -qE 'JIT session error|ORC lookup failed|Failed to materialize symbols' <<<"$output"; then
  echo "diagnostic regression: raw LLVM/ORC output escaped:" >&2
  echo "$output" >&2
  exit 1
fi
if grep -qE 'glemax: fatal|core dumped|Monad file form failed:' <<<"$output"; then
  echo "diagnostic regression: legacy fatal/raw form output escaped:" >&2
  echo "$output" >&2
  exit 1
fi
if ! grep -q 'Monad diagnostic' <<<"$output"; then
  echo "diagnostic regression: missing Monad diagnostic heading:" >&2
  echo "$output" >&2
  exit 1
fi
if ! grep -q 'missing host binding' <<<"$output"; then
  echo "diagnostic regression: missing host-binding summary:" >&2
  echo "$output" >&2
  exit 1
fi
if ! grep -q 'tests/fixtures/diagnostic-missing.mon' <<<"$output"; then
  echo "diagnostic regression: source module path was not preserved:" >&2
  echo "$output" >&2
  exit 1
fi
if ! grep -q 'continuing startup' <<<"$output"; then
  echo "diagnostic regression: missing graceful continuation message:" >&2
  echo "$output" >&2
  exit 1
fi
if grep -q '<input>' <<<"$output"; then
  echo "diagnostic regression: file-loaded form fell back to <input>:" >&2
  echo "$output" >&2
  exit 1
fi

echo "Monad diagnostics passed"
