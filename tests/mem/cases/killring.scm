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
    (insert "aaa\nbbb\nccc\nddd\n")
    (goto-char 0)
    (kill-line) (yank) (yank)
    (backward-kill-word) (yank)
    (kill-region) (yank)
    (copy-region-as-kill) (yank))))
