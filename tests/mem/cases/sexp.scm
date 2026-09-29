;;; Shared driver: each case file defines (work n) and is loaded alone.
;;; `rep' swallows errors so one unsupported call does not abort the probe.
(define (rep n thunk)
  (let loop ((i 0))
    (if (< i n)
        (begin
          (catch #t thunk (lambda a #f))
          (loop (+ i 1))))))
(define (work n)
  (rep n (lambda ()
    (goto-char 0) (set-mark (point-max)) (delete-region)
    (insert "(a (b c) \"str ing\" #\\() d) e f g")
    (goto-char 0)
    (forward-sexp) (backward-sexp)
    (forward-list) (backward-list)
    (backward-kill-sexp) (yank)
    (mark-sexp) (delete-region))))
