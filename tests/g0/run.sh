#!/usr/bin/env bash
set -euo pipefail

script_dir="$(cd -- "$(dirname -- "${BASH_SOURCE[0]}")" && pwd)"
repo_root="$(cd -- "$script_dir/../.." && pwd)"
glemax_bin="${GLEMAX_BIN:-$repo_root/glemax}"
monad_core="${MONAD_CORE:-}"
fixture="${1:-point}"

if (( $# > 1 )); then
  echo "usage: $0 [point|undo-properties|markers|api-arity|keychord|words|scroll|startup]" >&2
  exit 2
fi
case "$fixture" in
  point)
    fixture_file="$script_dir/point.mon"
    completion_marker='ok: G0 point, line, edit, mark, and boundary behavior matches captured C data'
    ;;
  undo-properties)
    fixture_file="$script_dir/undo-properties.mon"
    completion_marker='ok: G0 undo and text-property behavior matches captured C data'
    ;;
  markers)
    fixture_file="$script_dir/markers.mon"
    completion_marker='ok: G0 marker affinity and deletion behavior matches captured C data'
    ;;
  api-arity)
    fixture_file="$script_dir/api-arity.mon"
    completion_marker='ok: G0 editor primitive arities match captured C data'
    ;;
  keychord)
    fixture_file="$script_dir/keychord.mon"
    completion_marker='ok: G0 keychord dispatch and self-insert match captured C data'
    ;;
  words)
    fixture_file="$script_dir/words.mon"
    completion_marker='ok: G0 word motion matches captured C data'
    ;;
  scroll)
    fixture_file="$repo_root/tests/scroll-context-lines.mon"
    completion_marker='ok: G0 scroll positions match captured C data'
    ;;
  startup)
    fixture_file="$script_dir/startup.mon"
    completion_marker='ok: G0 startup state matches captured C data'
    ;;
  *)
    echo "unknown G0 fixture: $fixture (choose point, undo-properties, markers, api-arity, keychord, words, scroll, or startup)" >&2
    exit 2
    ;;
esac

if [[ -z "$monad_core" ]]; then
  echo "MONAD_CORE must name the MonadC core directory" >&2
  exit 2
fi
if [[ ! -x "$glemax_bin" ]]; then
  echo "GLEMAX_BIN is not executable: $glemax_bin" >&2
  exit 2
fi
if [[ ! -d "$monad_core" ]]; then
  echo "MONAD_CORE is not a directory: $monad_core" >&2
  exit 2
fi

cache_dir="$(mktemp -d "${TMPDIR:-/tmp}/glemax-g0-cache.XXXXXX")"
output_file="$(mktemp "${TMPDIR:-/tmp}/glemax-g0-output.XXXXXX")"
cleanup() {
  rm -rf -- "$cache_dir"
  rm -f -- "$output_file"
}
trap cleanup EXIT

if MONAD_CORE="$monad_core" MONAD_CORE_CACHE="$cache_dir" "$glemax_bin" \
  --batch \
  --eval "(load \"$repo_root/tests/prelude.mon\")" \
  --eval "(load \"$fixture_file\")" >"$output_file" 2>&1; then
  status=0
else
  status=$?
fi
cat "$output_file"
if (( status != 0 )); then
  echo "G0 $fixture fixture exited with status $status" >&2
  exit "$status"
fi
if ! grep -Fqx "$completion_marker" "$output_file"; then
  echo "G0 $fixture fixture completion marker was not produced" >&2
  exit 1
fi
