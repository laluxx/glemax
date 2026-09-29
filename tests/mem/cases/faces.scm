;;; Shared driver: each case file defines (work n) and is loaded alone.
(define (rep n thunk)
  (let loop ((i 0))
    (if (< i n)
        (begin
          (catch #t thunk (lambda a #f))
          (loop (+ i 1))))))
(define (work n)
  (rep n (lambda ()
    (set-face-foreground 'default "red")
    (set-face-background 'default "blue")
    (set-face-attribute 'mode-line :weight "bold"))))
