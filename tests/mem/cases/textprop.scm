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
    (insert "one two three four five")
    (put-text-property 0 9 'face 'bold)
    (put-text-property 4 12 'help-echo "hint")
    (get-text-property 5 'face)
    (remove-text-properties 0 9 'face))))
