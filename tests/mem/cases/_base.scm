;;; Shared driver: each case file defines (work n) and is loaded alone.
;;; `rep' swallows errors so one unsupported call does not abort the probe.
(define (rep n thunk)
  (let loop ((i 0))
    (if (< i n)
        (begin
          (catch #t thunk (lambda a #f))
          (loop (+ i 1))))))
