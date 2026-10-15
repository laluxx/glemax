#!/usr/bin/env bash
set -euo pipefail
cd "$(dirname "$0")/.."

bad=$(grep -RIl --include='*.c' --include='*.h' \
  -E '#include "(live_eval|runtime|qtt/|typecheck|parser|dep\.h)' src \
  | grep -v '^src/monad_image.c$' || true)
if [[ -n "$bad" ]]; then
  echo "MonadC private headers escaped the monad_image bridge:" >&2
  echo "$bad" >&2
  exit 1
fi

if grep -n '^CFLAGS.*-iquote.*MONADC_ROOT' Makefile >/dev/null; then
  echo "MonadC private include paths leaked into global CFLAGS" >&2
  exit 1
fi

grep -Fq '$(OBJ_DIR)/monad_image.o: CFLAGS += $(MONADC_PRIVATE_CFLAGS)' Makefile

echo "ok: MonadC private headers are isolated to the image bridge"
