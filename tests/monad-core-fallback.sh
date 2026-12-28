#!/bin/sh
set -eu

root=$(CDPATH= cd -- "$(dirname -- "$0")/.." && pwd)
output=$(cd "$root" &&
  env GLEMAX_DISABLE_MONAD_CORE=1 "$root/glemax" --batch \
    --eval '(display "native-fallback-started\n")' 2>&1) || {
  printf '%s\n' "$output" >&2
  echo "Monad core fallback did not start Glemax" >&2
  exit 1
}

case "$output" in
  *"native-fallback-started"*) ;;
  *)
    printf '%s\n' "$output" >&2
    echo "Monad core fallback did not evaluate a batch form" >&2
    exit 1
    ;;
esac

case "$output" in
  *"Monad core disabled; skipped shipped Monad libraries and user init"*) ;;
  *)
    printf '%s\n' "$output" >&2
    echo "Monad core fallback did not report the skipped modules" >&2
    exit 1
    ;;
esac

if import_output=$(cd "$root" &&
  env GLEMAX_DISABLE_MONAD_CORE=1 "$root/glemax" --batch \
    --eval '(import Data.Bool)' 2>&1); then
  printf '%s\n' "$import_output" >&2
  echo "Monad core fallback unexpectedly loaded a core module" >&2
  exit 1
fi

case "$import_output" in
  *"Monad import 'Data.Bool' skipped because core loading is disabled"*) ;;
  *)
    printf '%s\n' "$import_output" >&2
    echo "Monad core fallback did not reject a core import cleanly" >&2
    exit 1
    ;;
esac

invalid_core="$root/.cache/glemax/no-such-core"
invalid_output=$(cd "$root" &&
  env MONAD_CORE="$invalid_core" \
    MONAD_REPL_CACHE_DIR="$root/.cache/glemax" \
    MONAD_CORE_CACHE="$root/.cache/glemax/core" "$root/glemax" --batch \
    --eval '(display "invalid-core-fallback-started\n")' 2>&1) || {
  printf '%s\n' "$invalid_output" >&2
  echo "Glemax did not fall back when MONAD_CORE was unavailable" >&2
  exit 1
}

case "$invalid_output" in
  *"invalid-core-fallback-started"*) ;;
  *)
    printf '%s\n' "$invalid_output" >&2
    echo "Glemax did not evaluate a batch form with an unavailable core" >&2
    exit 1
    ;;
esac

case "$invalid_output" in
  *"Monad core disabled; skipped shipped Monad libraries and user init"*) ;;
  *)
    printf '%s\n' "$invalid_output" >&2
    echo "Glemax did not use native-only fallback for an unavailable core" >&2
    exit 1
    ;;
esac

echo "ok: Glemax starts and evaluates batch forms without loading Monad core"
