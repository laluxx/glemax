;;; Shared driver: each case file defines (work n) and is loaded alone.
(define (rep n thunk)
  (let loop ((i 0))
    (if (< i n)
        (begin
          (catch #t thunk (lambda a #f))
          (loop (+ i 1))))))
(define (work n)
  (rep n (lambda ()
    (split-window) (split-window) (split-window)
    (delete-window) (delete-window) (delete-window)
    (delete-other-windows))))
