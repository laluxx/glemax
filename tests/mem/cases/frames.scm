;;; Shared driver: each case file defines (work n) and is loaded alone.
(define (work n)
  (rep n (lambda ()
    (make-frame)
    (other-frame)
    (delete-frame))))
