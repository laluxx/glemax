#!/bin/sh
set -eu

root=$(CDPATH= cd -- "$(dirname -- "$0")/.." && pwd)
monad=${MONAD_BIN:-$root/../monadc/build/bin/monad}
if [ ! -x "$monad" ]; then
    printf 'monad-jit-cache: Monad executable not found: %s\n' "$monad" >&2
    exit 1
fi

temporary_directory=$(mktemp -d)
trap 'rm -rf "$temporary_directory"' EXIT HUP INT TERM
mkdir -p "$temporary_directory/repl" "$temporary_directory/core"

run_eval() {
    MONAD_REPL_CACHE_DIR="$temporary_directory/repl" \
    MONAD_CORE_CACHE="$temporary_directory/core" \
    MONAD_JIT_CACHE_TRACE=1 \
        "$monad" --eval "$1" >"$2" 2>&1
}

run_history() {
    printf '%s\n' "$1" '(+ 40 2)' |
        MONAD_REPL_CACHE_DIR="$temporary_directory/repl" \
        MONAD_CORE_CACHE="$temporary_directory/core" \
        MONAD_JIT_CACHE_TRACE=1 \
            "$monad" --repl >"$2" 2>&1
}

count_trace() {
    count=$(grep -F -c "$2" "$1" || true)
    printf '%s' "${count:-0}"
}

run_eval '(define jit-cache-probe 41)' "$temporary_directory/cold.log"
run_eval '(define jit-cache-probe 41)' "$temporary_directory/warm.log"
run_eval '(define jit-cache-probe 42)' "$temporary_directory/changed.log"
run_history '(define jit-cache-history 1)' \
    "$temporary_directory/history-cold.log"
run_history '(define jit-cache-history 1)' \
    "$temporary_directory/history-warm.log"
run_history '(define jit-cache-history 2)' \
    "$temporary_directory/history-changed.log"

cold_stores=$(count_trace "$temporary_directory/cold.log" \
    '[monad-jit-cache] store ')
warm_stores=$(count_trace "$temporary_directory/warm.log" \
    '[monad-jit-cache] store ')
warm_hits=$(count_trace "$temporary_directory/warm.log" \
    '[monad-jit-cache] hit ')
changed_stores=$(count_trace "$temporary_directory/changed.log" \
    '[monad-jit-cache] store ')
history_warm_stores=$(count_trace "$temporary_directory/history-warm.log" \
    '[monad-jit-cache] store ')
history_warm_hits=$(count_trace "$temporary_directory/history-warm.log" \
    '[monad-jit-cache] hit ')
history_changed_stores=$(count_trace "$temporary_directory/history-changed.log" \
    '[monad-jit-cache] store ')

if [ "$cold_stores" -eq 0 ] || [ "$warm_stores" -ne 0 ] ||
   [ "$warm_hits" -eq 0 ] || [ "$changed_stores" -eq 0 ] ||
   [ "$history_warm_stores" -ne 0 ] || [ "$history_warm_hits" -eq 0 ] ||
   [ "$history_changed_stores" -eq 0 ]; then
    cat "$temporary_directory/cold.log" >&2
    cat "$temporary_directory/warm.log" >&2
    cat "$temporary_directory/changed.log" >&2
    cat "$temporary_directory/history-cold.log" >&2
    cat "$temporary_directory/history-warm.log" >&2
    cat "$temporary_directory/history-changed.log" >&2
    printf 'monad-jit-cache: cold/warm/source-invalidation contract failed\n' >&2
    exit 1
fi

printf 'ok: Monad JIT cache reuses matching objects and invalidates changed source history\n'
