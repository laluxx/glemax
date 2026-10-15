#!/usr/bin/env bash
# Memory-safety harness: runs every case in tests/mem/cases under
# glemax_asan (ASan + UBSan + LSan) and reports two kinds of problem.
#
#   tests/memcheck.sh              # all cases
#   tests/memcheck.sh insert undo  # named cases only
#
# 1. Sanitizer diagnostics.  tests/run.sh sends stderr to /dev/null, so the
#    differential suite structurally *cannot* see a heap-buffer-overflow, a
#    use-after-free or a UBSan report -- only the marker lines on stdout are
#    compared.  This script reads stderr, so it is the only thing in the tree
#    that can catch them.
#
# 2. Leak growth.  Glemax has a fixed init-time leak (keymaps, faces, frames
#    and the Vulkan objects are never torn down), so "LSan reports leaks" is
#    true from the first run and means nothing on its own.  What matters for a
#    long-lived editor is whether the total *grows with work*.  So each case
#    is run at two iteration counts and the totals compared: equal totals mean
#    the operation is leak-free, a rising total means it leaks per call.
#
# A case file defines (work n) and may assume `rep' from _base.mon, which is
# loaded first.  rep swallows errors, so probing an operation glemax does not
# implement yet does not abort the rest of the case.
set -uo pipefail
root=$(cd -- "$(dirname -- "${BASH_SOURCE[0]}")/.." && pwd)
cd "$root"

bin=${GLEMAX_ASAN_BIN:-$root/glemax_asan}
cases_dir=$root/tests/mem/cases
base=$cases_dir/_base.mon

if [[ ! -x $bin ]]; then
  echo "memcheck: $bin not found; run 'make asan' first" >&2
  exit 2
fi

export ASAN_OPTIONS=${ASAN_OPTIONS:-detect_leaks=1:abort_on_error=0:exitcode=99}
export UBSAN_OPTIONS=${UBSAN_OPTIONS:-print_stacktrace=1:halt_on_error=0}

diag_re='ERROR: AddressSanitizer|runtime error:|SEGV on unknown|Sanitizer: (heap|stack|global)-'

pass=0; fail=0; bad=()

# run N <casefile> -- stdout+stderr of glemax
run() {
  "$bin" --batch \
      --eval "(load \"$base\")" \
      --eval "(load \"$1\")" \
      --eval "(work $2)" </dev/null 2>&1
}

leak_allocs() { # leak_allocs N <casefile> -> allocation count
  run "$2" "$1" | grep -oE 'leaked in [0-9]+ alloc' | grep -oE '[0-9]+' | head -1
}

for f in "$cases_dir"/*.mon; do
  [[ -e $f ]] || continue
  case $(basename "$f") in _*) continue ;; esac
  name=$(basename "$f" .mon)
  if (($#)) && [[ " $* " != *" $name "* ]]; then continue; fi

  small=2; big=150
  na=$(leak_allocs "$small" "$f"); na=${na:-0}
  nb=$(leak_allocs "$big"   "$f"); nb=${nb:-0}

  d=$(run "$f" "$big" | grep -E "$diag_re" | sort -u)

  if [[ -n $d ]]; then
    printf 'DIAG %s\n' "$name"
    sed 's/^/      /' <<<"$d"
    fail=$((fail + 1)); bad+=("$name")
  elif (( nb > na )); then
    # A total that ticks up by a handful of allocations and then stays flat is
    # one-time interpreter warmup (e.g. Guile's exception machinery behind
    # `catch'), not a per-call leak.  The criterion above is "does the total
    # grow with work", so settle borderline cases with a third, larger run
    # before failing them.
    huge=$(( big * 4 ))
    nc=$(leak_allocs "$huge" "$f"); nc=${nc:-0}
    if (( nc > nb )); then
      per=$(( (nc - nb + (huge - big) / 2) / (huge - big) ))
      printf 'LEAK %-22s %d @n=%s -> %d @n=%s -> %d @n=%s  (+%s per call)\n' \
        "$name" "$na" "$small" "$nb" "$big" "$nc" "$huge" "$per"
      fail=$((fail + 1)); bad+=("$name")
    else
      printf 'ok   %-22s %d allocs, stable (+%d one-time warmup)\n' \
        "$name" "$nc" $(( nb - na ))
      pass=$((pass + 1))
    fi
  else
    printf 'ok   %-22s %d allocs, stable\n' "$name" "$nb"
    pass=$((pass + 1))
  fi
done

echo
echo "memcheck: $pass ok  $fail problematic"
if ((fail)); then
  printf 'failing: %s\n' "${bad[*]}"
  exit 1
fi
