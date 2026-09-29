;;; Word, sexp, and paragraph motion, plus word case commands.
;;;
;;; The expected values come from GNU Emacs, not from this file: the
;;; runner diffs the two implementations, so the assertions only need to
;;; perform the same operations in the same order.

;; --- forward-word / backward-word landing positions ---------------------
(reset!)
(insert "foo bar-baz qux  (parens) end.")
(goto-ec 1)
(forward-word 1) (t "fw-1" (ep))
(forward-word 1) (t "fw-2" (ep))
(forward-word 1) (t "fw-3" (ep))
(forward-word 1) (t "fw-4" (ep))
(forward-word 1) (t "fw-5" (ep))
(forward-word 1) (t "fw-6" (ep))
(forward-word 1) (t "fw-7" (ep))
(forward-word 1) (t "fw-8" (ep))

(goto-ec (emax))
(backward-word 1) (t "bw-1" (ep))
(backward-word 1) (t "bw-2" (ep))
(backward-word 1) (t "bw-3" (ep))
(backward-word 1) (t "bw-4" (ep))

;; A large count clamps at the buffer end rather than erroring.
(t "fw-past-end" (attempt (lambda () (goto-ec 1) (forward-word 99) (ep))))
(t "bw-past-begin" (attempt (lambda () (goto-ec (emax)) (backward-word 99) (ep))))

;; --- word at a buffer boundary -----------------------------------------
(reset!)
(insert "solo")
(goto-ec 1)
(forward-word 1) (t "fw-single-word" (ep))
(t "fw-single-word-eob" (eobp))

;; --- kill-word / backward-kill-word ------------------------------------
(reset!)
(insert "alpha beta gamma")
(goto-ec 1)
(kill-word 1)
(t "kill-word-content" (esc (buffer-substring (point-min) (point-max))))
(t "kill-word-point" (ep))

(reset!)
(insert "alpha beta gamma")
(goto-ec (emax))
(backward-kill-word 1)
(t "bkw-content" (esc (buffer-substring (point-min) (point-max))))
(t "bkw-point" (ep))

;; --- upcase-word / downcase-word / capitalize-word ----------------------
(reset!)
(insert "hello wide world")
(goto-ec 1)
(upcase-word 1)
(t "upcase-word" (esc (buffer-substring (point-min) (point-max))))

(reset!)
(insert "HELLO WIDE WORLD")
(goto-ec 1)
(downcase-word 1)
(t "downcase-word" (esc (buffer-substring (point-min) (point-max))))

(reset!)
(insert "hello wide world")
(goto-ec 1)
(capitalize-word 1)
(t "capitalize-word" (esc (buffer-substring (point-min) (point-max))))

;; --- forward-sexp / backward-sexp ---------------------------------------
(reset!)
(insert "(a b (c d) e)")
(goto-ec 1)
(forward-sexp 1) (t "fs-1" (ep))
(forward-sexp 1) (t "fs-2" (ep))
(forward-sexp 1) (t "fs-3" (ep))
(goto-ec (emax))
(backward-sexp 1) (t "bs-1" (ep))
(backward-sexp 1) (t "bs-2" (ep))

;; --- forward-paragraph / backward-paragraph -----------------------------
(reset!)
(insert "one a\none b\n\ntwo a\ntwo b\n\n\nthree")
(goto-ec 1)
(forward-paragraph 1) (t "fp-1" (ep))
(forward-paragraph 1) (t "fp-2" (ep))
(forward-paragraph 1) (t "fp-3" (ep))
(goto-ec (emax))
(backward-paragraph 1) (t "bp-1" (ep))
(backward-paragraph 1) (t "bp-2" (ep))

;; --- transpose-chars -----------------------------------------------------
;; transpose-lines, indent-region, upcase-region, downcase-region and
;; sort-lines are not bound in glemax yet; see cases/api-present.el.
(reset!)
(insert "abcd")
(goto-ec 3)
(transpose-chars 1)
(t "transpose-chars" (esc (buffer-substring (point-min) (point-max))))
