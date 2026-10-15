;;; Prefix-argument contract.  Mirrors cases/prefix-arg.mon.

;; Return the string "nil" rather than the symbol nil: `nil' is falsey,
;; so the shared `norm' would flatten it to "false".
(defun parg ()
  (let ((v (and (boundp 'prefix-arg) prefix-arg)))
    (cond ((null v) "nil")
          ((numberp v) v)
          (t v))))

;; --- a motion command must consume the argument ------------------------
(reset!)
(insert "abcdef")
(goto-ec 1)
(t "prefix-arg-initial" (parg))
(forward-char 3)
(t "prefix-arg-after-forward-char" (parg))

(goto-ec 1)
(forward-char 2)
(t "prefix-arg-after-second-forward-char" (parg))

;; --- ... and so must a kill command ------------------------------------
(reset!)
(insert "hello world")
(goto-ec 6)
(kill-line)
(t "prefix-arg-after-kill-line" (parg))

;; --- and an insert ------------------------------------------------------
(reset!)
(insert "abcdef")
(goto-ec 1)
(forward-char 3)
(t "prefix-arg-after-forward-char-again" (parg))
(insert "Z")
(t "prefix-arg-after-insert" (parg))

;; --- the leak's visible consequence -------------------------------------
(reset!)
(insert "abcdef")
(goto-ec 1)
(forward-char 3)
(insert "Q")
(insert "R")
(t "two-inserts-after-prefixed-insert"
   (esc (buffer-substring (point-min) (point-max))))

;; --- insert itself never interprets prefix-arg --------------------------
(reset!)
(setq prefix-arg 4)
(insert "X")
(t "insert-ignores-ambient-prefix"
   (esc (buffer-substring (point-min) (point-max))))
(t "insert-preserves-ambient-prefix" (parg))
