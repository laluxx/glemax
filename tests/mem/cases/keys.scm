;;; Shared driver: each case file defines (work n) and is loaded alone.
(define (rep n thunk)
  (let loop ((i 0))
    (if (< i n)
        (begin
          (catch #t thunk (lambda a #f))
          (loop (+ i 1))))))
(define (work n)
  (rep n (lambda ()
    (keymap-global-set (format #f "C-c C-~a" (remainder (random 90) 26)) 'insert))))
