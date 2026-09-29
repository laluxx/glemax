;;; Shared driver: each case file defines (work n) and is loaded alone.
(define (rep n thunk)
  (let loop ((i 0))
    (if (< i n)
        (begin
          (catch #t thunk (lambda a #f))
          (loop (+ i 1))))))
(define (work n)
  (rep n (lambda () (let ((i (random 1000)))
    (let ((b (get-buffer-create (string-append "*tmp" (number->string i) "*"))))
      (set-buffer b) (insert "xyz") (goto-char 0) (set-mark 3) (kill-region)
      (kill-buffer b)))))
