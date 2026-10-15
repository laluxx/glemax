#!/usr/bin/env bash
# Differential test runner: glemax (Scheme) vs GNU Emacs (Elisp).
#
# Each test case exists as a pair:
#   tests/cases/<name>.mon   run by glemax
#   tests/cases/<name>.el    run by emacs
#
# Both print lines of the form  "case-name => value"  between the
# markers >>>BEGIN<<< and >>>END<<<.  A case passes when the two
# implementations produce byte-identical output.
#
# Usage: tests/run.sh [case-name ...]
set -uo pipefail
shopt -s globstar nullglob

root=$(cd -- "$(dirname -- "${BASH_SOURCE[0]}")/.." && pwd)
cases_dir="$root/tests/cases"
glemax_bin=${GLEMAX_BIN:-$root/glemax}
emacs_bin=${EMACS_BIN:-emacs}

if [[ ! -x $glemax_bin ]]; then
  echo "glemax binary not found at $glemax_bin (run make first)" >&2
  exit 2
fi

# Keep only what the scripts emitted between the markers.  glemax --batch is
# hermetic (no GPU, no display, no init file), so its stdout is already just
# the script's output; the markers still guard against anything a future
# subsystem prints, and they keep the emacs side symmetric.
extract() { sed -n '/^>>>BEGIN<<</,/^>>>END<<</p' | sed '/^>>>/d'; }

run_glemax() {
  # stdin from /dev/null: commands that fall through to read-from-minibuffer
  # (e.g. goto-char with no argument) hit EOF and signal end-of-file, exactly
  # like Emacs --batch, instead of blocking on a tty.  stderr is kept visible:
  # in batch it only carries messages and real errors.
  "$glemax_bin" --batch \
      --eval "(load \"$root/tests/prelude.mon\")" \
      --eval "(load \"$1\")" </dev/null | extract
}

run_emacs() {
  "$emacs_bin" --batch -Q \
    --eval "(load \"$root/tests/prelude.el\")" \
    --eval "(load \"$1\")" 2>/dev/null | extract
}

if (($#)); then
  names=()
  for selector in "$@"; do
    if [[ -d "$cases_dir/$selector" ]]; then
      for f in "$cases_dir/$selector"/**/*.mon; do
        names+=("${f#"$cases_dir/"}")
      done
    else
      [[ $selector == *.mon ]] || selector="$selector.mon"
      names+=("$selector")
    fi
  done
else
  names=()
  for f in "$cases_dir"/**/*.mon; do
    names+=("${f#"$cases_dir/"}")
  done
fi

pass=0
fail=0
xpass=0
failed_cases=()

# Surveys report a known difference; they are printed but do not fail the
# run.  See tests/report-only.txt.  Strip comments and blanks first, or
# every word of the commentary would become a "survey" name.
report_only=$(sed 's/#.*//' "$root/tests/report-only.txt" 2>/dev/null \
              | grep -o '[^[:space:]]\+' || true)

is_report_only() {
  local candidate=$1 listed
  for listed in $report_only; do
    [[ $listed == "$candidate" ]] && return 0
  done
  return 1
}

for name in "${names[@]}"; do
  mon="$cases_dir/$name"
  el="${mon%.mon}.el"
  name=${name%.mon}

  if [[ ! -f $mon || ! -f $el ]]; then
    printf 'SKIP  %s (missing %s)\n' "$name" \
      "$([[ -f $mon ]] && echo "$name.el" || echo "$name.mon")"
    continue
  fi

  g_out=$(run_glemax "$mon"); g_rc=$?
  e_out=$(run_emacs "$el"); e_rc=$?

  if [[ -z $g_out && -z $e_out ]]; then
    printf 'ERROR %s (no output; glemax rc=%d emacs rc=%d)\n' "$name" $g_rc $e_rc
    fail=$((fail + 1))
    failed_cases+=("$name")
    continue
  fi

  if [[ $g_out == "$e_out" ]]; then
    n=$(printf '%s\n' "$g_out" | grep -c . || true)
    if is_report_only "$name"; then
      printf 'XPASS %s (%s assertions) -- drop it from report-only.txt\n' \
        "$name" "$n"
      xpass=$((xpass + 1))
    else
      printf 'ok    %s (%s assertions)\n' "$name" "$n"
      pass=$((pass + 1))
    fi
  elif is_report_only "$name"; then
    n=$(printf '%s\n' "$e_out" | grep -c . || true)
    d=$(diff <(printf '%s\n' "$e_out") <(printf '%s\n' "$g_out") | grep -c '^<' || true)
    printf 'DIFF  %s (survey: %s of %s assertions differ; expected)\n' \
      "$name" "$d" "$n"
    diff -u <(printf '%s\n' "$e_out") <(printf '%s\n' "$g_out") \
      --label "emacs/$name" --label "glemax/$name" | sed 's/^/      /'
  else
    printf 'FAIL  %s\n' "$name"
    diff -u <(printf '%s\n' "$e_out") <(printf '%s\n' "$g_out") \
      --label "emacs/$name" --label "glemax/$name" | sed 's/^/      /'
    fail=$((fail + 1))
    failed_cases+=("$name")
  fi
done

echo
echo "passed: $pass  failed: $fail"
((xpass)) && echo "xpassed (surveys that now match): $xpass"
if ((fail)); then
  printf 'failing: %s\n' "${failed_cases[*]}"
  exit 1
fi
