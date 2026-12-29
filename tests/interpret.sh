#!/usr/bin/env bash
# Interpreted code must do what compiled code does, and must not start the
# compiler.  See src/interpret.h.
set -euo pipefail
cd "$(dirname "${BASH_SOURCE[0]}")/.."
unset GLEMAX_COMPILE
glemax=${GLEMAX_BIN:-./glemax}

expressions=(
  "(message \"%S\" (let ((x 1)) (setq x (+ x 1)) x))"
  "(message \"%S\" (let* ((x 1) (y (+ x 1))) (list x y (/ 7 2) (/ 7.0 2) (% 7 3))))"
  "(message \"%S\" (mapcar (lambda (x) (* x 2)) '(1 2 3)))"
  "(progn (defun q (n &optional m) (if m (+ n m) (* n 10))) (message \"%S %S\" (q 1) (q 1 2)))"
  "(progn (defun q (a &rest b) (list a b)) (message \"%S %S\" (q 1 2 3) (funcall 'q 7)))"
  "(progn (define (fib n) (if (< n 2) n (+ (fib (- n 1)) (fib (- n 2))))) (message \"%S\" (fib 15)))"
  "(message \"%S\" (condition-case e (error \"bad %s\" 3) (error (list e 1))))"
  "(message \"%S\" (condition-case nil (car '(1 2)) (error 9)))"
  "(message \"%S\" (condition-case e (signal 'quit '(1)) (error 1) (quit e)))"
  "(message \"%S\" (ignore-errors (error \"x\") 1))"
  "(message \"%S\" (catch 'done (dolist (x '(1 2 3)) (when (= x 2) (throw 'done (* x 100))))))"
  "(let ((s 0)) (dotimes (i 5) (setq s (+ s i))) (message \"%S\" s))"
  "(let ((n 0)) (while (< n 5) (setq n (+ n 1))) (message \"%S\" n))"
  "(progn (insert \"abc\") (message \"%S %S\" (save-excursion (goto-char 0) (point)) (point)))"
  "(message \"%S\" (with-temp-buffer (insert \"zz\") (buffer-string)))"
  "(message \"%S\" (unwind-protect 5 (message \"clean\")))"
  "(progn (defvar my-v 4) (setq my-v (+ my-v 1)) (message \"%S\" my-v))"
  "(let ((n 0)) (let ((inc (lambda () (setq n (+ n 1))))) (inc) (inc) (message \"%S\" n)))"
  "(message \"%S\" (cond ((= 1 2) 3) ((member 2 '(1 2)) 4) (t 5)))"
  "(message \"%S %S\" (= 'a 'a) (= 2 3))"
  "(message \"%S\" (sort (list 3 1 2) (lambda (a b) (< a b))))"
  "(message \"%S\" (let* ([y 1] [z (+ y 1)]) (cond [(= z 3) 3] [else (list y z)])))"
  "(message \"%S\" (letrec ([count (lambda (n) (if (= n 0) 'done (count (- n 1))))]) (count 5)))"
  "(message \"%S\" (funcall #'max 3 4))"
  "(message \"%S\" (list (Char 97) (make-string 3 (Char 120)) (make-string 0 (Char 120))))"
  "(message \"%S\" (list (Number? 3) (Number? 1.5) (Number? 'a) (string-append \"a\" (make-string 2 (Char 233)))))"
  "(message \"%S\" (buffer-file-name))"
)
directory=$(mktemp -d)
trap 'rm -rf "$directory"' EXIT

# In one process each: starting the compiler takes seconds.
arguments=()
for expression in "${expressions[@]}"; do arguments+=(--eval "$expression"); done
"$glemax" --batch "${arguments[@]}" > "$directory/interpreted" 2>&1 < /dev/null || true
GLEMAX_COMPILE=1 "$glemax" --batch "${arguments[@]}" > "$directory/compiled" 2>&1 < /dev/null || true
diff "$directory/compiled" "$directory/interpreted"

# What was interpreted lasts when something else needs the compiler.
"$glemax" --batch --eval '(progn (defvar kept 4) (defun keep (n) (+ n kept)) (setq kept 5) (setq made 7))' \
  --eval '(message "%S" [(keep 1)])' --eval '(message "%S %S %S" (keep 2) kept made)' \
  > "$directory/handed-over" 2>&1 < /dev/null || true
grep -qx '7 5 7' "$directory/handed-over" || { cat "$directory/handed-over"; exit 1; }
# None of these may need the compiler, which takes several times the limit.
for expression in '(no-such-function 1)' '(car nil' '(message "x' '(let ([y 1]) y)' '(setq a 1 b 2)' \
                  '(lambda () (next-line))' "(describe-function 'next-line)" '(eval-buffer)' \
                  '(buffer-file-name)' '(make-string 3 (Char 97))' '(Number? 3)'; do
  timeout 2 "$glemax" --batch --eval "$expression" > /dev/null 2>&1 < /dev/null || [ $? -ne 124 ] ||
    { echo "started the compiler: $expression"; exit 1; }
done
echo "ok: interpreted code agrees with compiled code"
