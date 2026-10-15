#!/bin/sh
set -eu
root=$(CDPATH= cd -- "$(dirname -- "$0")/.." && pwd)
bin=${GLEMAX_BIN:-$root/glemax}
task_dir=$(mktemp -d)
trap 'rm -f "$task_dir/history" "$task_dir/mode-history" "$task_dir/broken-history"; rmdir "$task_dir"' EXIT HUP INT TERM

run_editor_checked() {
  if checked_output=$("$bin" --batch "$@" \
      --eval '(display "SAVEHIST-TEST-PASS\n")' 2>&1); then
    checked_status=0
  else
    checked_status=$?
  fi
  printf '%s\n' "$checked_output"
  test "$checked_status" -eq 0 || return "$checked_status"
  if printf '%s\n' "$checked_output" | rg -q '(^Error:|: error:|Monad diagnostic|Monad module load failed|glemax: skipped failed)'; then
    printf '%s\n' 'savehist: batch evaluation emitted a failure diagnostic' >&2
    return 1
  fi
  if ! printf '%s\n' "$checked_output" | rg -q '^SAVEHIST-TEST-PASS$'; then
    printf '%s\n' 'savehist: batch evaluation missed terminal assertion marker' >&2
    return 1
  fi
}

test_persistence() {
if ! run_editor_checked \
  --eval "(setq savehist-file \"$task_dir/history\")" \
  --eval '(define minibuffer-history (list "first input" "quote\" and newline\n"))' \
  --eval '(define extended-command-history (list "find-file" "dired"))' \
  --eval '(define read-expression-history (list "(+ 1 2)"))' \
  --eval '(define file-name-history (list "/tmp/a file" "relative.mon"))' \
  --eval '(define savehist-audit-value "saved value")' \
  --eval '(define savehist-audit-list (list "compound" "value"))' \
  --eval '(define savehist-audit-symbol '\''audit-symbol)' \
  --eval '(setq savehist-additional-variables (list '\''savehist-audit-value '\''savehist-audit-list '\''savehist-audit-symbol))' \
  --eval '(savehist-save)' \
  --eval '(setq minibuffer-history (list "changed history"))' \
  --eval '(setq savehist-audit-value "changed value")' \
  --eval '(setq savehist-audit-list (list "changed list"))' \
  --eval '(setq savehist-audit-symbol '\''changed-symbol)' \
  --eval '(savehist-load)' \
  --eval '(unless (equal? minibuffer-history (list "first input" "quote\" and newline\n")) (error "savehist did not reload minibuffer history"))' \
  --eval '(unless (equal? savehist-audit-value "saved value") (error "savehist did not reload persisted value"))' \
  --eval '(unless (equal? savehist-audit-list (list "compound" "value")) (error "savehist did not reload compound variable"))' \
  --eval '(unless (eq? savehist-audit-symbol '\''audit-symbol) (error "savehist did not reload symbol variable"))' \
  --eval '(setq savehist-audit-value "second save")' \
  --eval '(savehist-save)' \
  --eval '(setq savehist-audit-value "changed twice")' \
  --eval '(savehist-load)' \
  --eval '(unless (equal? savehist-audit-value "second save") (error "savehist reused a cached load"))'; then
    if test -f "$task_dir/history"; then cat "$task_dir/history" >&2; fi
    exit 1
fi
test -s "$task_dir/history"
# A fresh process must also restore the declarations, including all four
# standard histories and printable compound/symbol additional values.
run_editor_checked \
  --eval "(setq savehist-file \"$task_dir/history\")" \
  --eval '(savehist-load)' \
  --eval '(unless (equal? minibuffer-history (list "first input" "quote\" and newline\n")) (error "fresh session minibuffer history"))' \
  --eval '(unless (equal? extended-command-history (list "find-file" "dired")) (error "fresh session command history"))' \
  --eval '(unless (equal? read-expression-history (list "(+ 1 2)")) (error "fresh session expression history"))' \
  --eval '(unless (equal? file-name-history (list "/tmp/a file" "relative.mon")) (error "fresh session file history"))' \
  --eval '(unless (equal? savehist-audit-value "second save") (error "fresh session additional string"))' \
  --eval '(unless (equal? savehist-audit-list (list "compound" "value")) (error "fresh session additional list"))' \
  --eval '(unless (eq? savehist-audit-symbol '\''audit-symbol) (error "fresh session additional symbol"))' \
  --eval '(setq savehist-save-minibuffer False)' \
  --eval '(setq minibuffer-history (list "do not persist history"))' \
  --eval '(setq savehist-additional-variables (list '\''savehist-audit-value))' \
  --eval '(savehist-save)'
if rg -q 'History:|do not persist history' "$task_dir/history"; then
  printf '%s\n' 'savehist ignored savehist-save-minibuffer' >&2
  exit 1
fi
rg -q 'second save' "$task_dir/history"
printf '%s\n' 'ok: savehist restores histories and additional values across repeated loads and fresh sessions'
}

test_modes() {
run_editor_checked \
  --eval "(setq savehist-file \"$task_dir/mode-history\")" \
  --eval '(setq timer-list '\''())' \
  --eval '(setq savehist-autosave-interval 300)' \
  --eval '(savehist-mode 1)' \
  --eval '(unless savehist--timer (error "savehist mode did not install timer"))' \
  --eval '(unless (and savehist--enabled (procedure? savehist-mode) (timer-active? savehist--timer)) (error "savehist mode overwrote command or lost timer"))' \
  --eval '(define savehist-audit-timer-id (timer-id savehist--timer))' \
  --eval '(savehist-mode 1)' \
  --eval '(unless (and (= (length timer-list) 1) (= (timer-id savehist--timer) savehist-audit-timer-id)) (error "savehist enable duplicated timer"))' \
  --eval '(define savehist-audit-hook-value "exit hook value")' \
  --eval '(setq savehist-additional-variables (list '\''savehist-audit-hook-value))' \
  --eval '(run-hooks '\''kill-glemax-hook)' \
  --eval '(unless (file-exists? savehist-file) (error "savehist exit hook did not save"))' \
  --eval '(setq savehist-audit-hook-value "timer value")' \
  --eval '(setq savehist--last-autosave-time 0)' \
  --eval '(timer-set-next-run! savehist--timer 0)' \
  --eval '(timer-event-handler)' \
  --eval '(setq savehist-audit-hook-value "not yet saved")' \
  --eval '(savehist-load)' \
  --eval '(unless (equal? savehist-audit-hook-value "timer value") (error "savehist due timer did not save"))' \
  --eval '(savehist-mode -1)' \
  --eval '(unless (and (not savehist--enabled) (not savehist--timer) (nil? timer-list) (procedure? savehist-mode)) (error "savehist disable did not cancel timer"))' \
  --eval '(setq savehist-audit-hook-value "disabled hook value")' \
  --eval '(run-hooks '\''kill-glemax-hook)' \
  --eval '(setq savehist-autosave-interval False)' \
  --eval '(unless (not savehist-autosave-interval) (error "savehist nullable interval preserved stale Int instead of False"))' \
  --eval '(savehist-mode 1)' \
  --eval '(unless (and savehist--enabled (not savehist--timer)) (error "savehist disabled autosave still scheduled timer"))' \
  --eval '(savehist-mode -1)'
test -s "$task_dir/mode-history"
if rg -q 'disabled hook value' "$task_dir/mode-history"; then
  printf '%s\n' 'savehist disabled mode retained exit hook' >&2
  exit 1
fi
rg -q 'timer value' "$task_dir/mode-history"
printf '%s\n' 'ok: savehist mode keeps callable command, installs/cancels timer and exit hook'
}

test_load_failure() {
output=$("$bin" --batch \
  --eval "(setq savehist-file \"$task_dir/broken-history\")" \
  --eval '(with-output-to-file savehist-file (lambda () (display "(define savehist-broken-value missing-savehist-binding)\n")))' \
  --eval '(savehist-load)' \
  --eval '(display "after failed history load")' 2>&1)
case "$output" in
  *missing-savehist-binding*'Error loading savehist file'*'after failed history load'*) ;;
  *) printf '%s\n' "$output" >&2; printf '%s\n' 'savehist did not report failed image load' >&2; exit 1 ;;
esac
case "$output" in
  *'Loaded minibuffer history from'*) printf '%s\n' "$output" >&2; printf '%s\n' 'savehist falsely announced successful image load' >&2; exit 1 ;;
esac
printf '%s\n' 'ok: savehist reports failed image loads without claiming restoration'
}

case ${1:-all} in
  all) test_persistence; test_modes; test_load_failure ;;
  persistence) test_persistence ;;
  modes) test_modes ;;
  load-failure) test_load_failure ;;
  *) printf '%s\n' 'usage: savehist-persistence.sh [persistence|modes|load-failure]' >&2; exit 2 ;;
esac
