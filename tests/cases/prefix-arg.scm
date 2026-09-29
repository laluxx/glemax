;;; Prefix-argument contract.
;;;
;;; In Emacs, a command that reads the universal argument sets
;;; `prefix-arg' to nil afterwards.  Glemax reads it in ~40 commands
;;; (edit.c/buffer.c) and never resets it, so the value leaks into
;;; whatever command runs next.  These assertions pin that contract down.
;;;
;;; Expected to FAIL on glemax as of this writing; that is the point.

;; Return the string "nil" rather than the symbol nil: in Elisp `nil' is
;; also falsey, which the shared `norm' would flatten to "false".
(define (parg)
  (let ((v (if (defined? 'prefix-arg) prefix-arg 'unset)))
    (cond ((or (not v) (eq? v 'unset)) "nil")
          ((number? v) v)
          (else v))))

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
   (esc (buffer-substring 0 (point-max))))
