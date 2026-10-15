#!/bin/sh
set -eu
root=$(CDPATH= cd -- "$(dirname -- "$0")/.." && pwd)
bin=${GLEMAX_BIN:-$root/glemax}
task_dir=$(mktemp -d)
trap 'rm -f "$task_dir/output" "$task_dir/nested"; rmdir "$task_dir"' EXIT HUP INT TERM
output=$("$bin" --batch \
  --eval '(unless (output-port? (current-output-port)) (error "missing default output port"))' \
  --eval '(let ([port (open-output-string)]) (display "hello" port) (write (list 1 2) port) (force-output port) (unless (equal? (get-output-string port) "hello(1 2)") (error "string output lost")) (close-output-port port) (unless (port-closed? port) (error "port not closed")) (unless (catch True (lambda () (display "lost" port) False) (lambda (key args) True)) (error "closed output accepted")))' \
  --eval '(unless (equal? (format False "~a/~s~%" "abc" "def") "abc/\"def\"\n") (error "format discarded arguments"))' \
  --eval '(unless (catch True (lambda () (write 1 (open-input-string "")) False) (lambda (key args) True)) (error "input port accepted output"))' \
  --eval "(with-output-to-file \"$task_dir/output\" (lambda () (display \"outer:\") (with-output-to-file \"$task_dir/nested\" (lambda () (display \"inner\"))) (write (list 1 2)) (force-output)))" \
  --eval "(catch True (lambda () (with-output-to-file \"$task_dir/nested\" (lambda () (display \"before-error\") (display \"invalid\" (open-input-string \"\"))))) (lambda (key args) True))" \
  --eval '(display "restored")')
test "$output" = restored || { printf 'output-ports: unexpected stdout: %s\n' "$output" >&2; exit 1; }
test "$(cat "$task_dir/output")" = 'outer:(1 2)'
test "$(cat "$task_dir/nested")" = before-error
printf '%s\n' 'ok: output string/file ports, format, nested redirection and error restoration'
