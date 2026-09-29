;;; Core point arithmetic, buffer mutation, and position queries.
;;;
;;; Mirrors cases/point.scm.  All positions go through the coordinate
;;; adapter in the prelude (an identity on the Emacs side).

(reset!)

;; --- point / buffer-size bookkeeping -----------------------------------
(insert "hello world")
(t "size-after-insert" (buffer-size))
(t "point-after-insert" (ep))
(t "point-min" (emin))
(t "point-max" (emax))
(t "buffer-name-scratch" (buffer-name))

(goto-ec 1)
(t "point-at-zero" (ep))
(t "char-after-0" (char-after))
(t "char-before-0" (if (bobp) 'none (char-before)))
(t "bobp-at-zero" (bobp))
(t "eobp-at-zero" (eobp))

(goto-ec (emax))
(t "eobp-at-max" (eobp))
(t "bobp-at-max" (bobp))

;; --- forward-char / backward-char ---------------------------------------
(reset!)
(insert "abcdef")
(goto-ec 1)
(forward-char 3)
(t "forward-char-3" (ep))
(forward-char 2)
(t "forward-char-2" (ep))
(backward-char 1)
(t "backward-char-1" (ep))
;; Emacs signals args-out-of-range past the buffer end; whether glemax
;; clamps or signals is a real behavioural difference, so report it.
(t "forward-char-clamp" (attempt (lambda () (forward-char 100) (ep))))
(t "backward-char-clamp" (attempt (lambda () (backward-char 100) (ep))))
(t "forward-char-negative" (attempt (lambda () (forward-char -2) (ep))))

;; --- line position queries ----------------------------------------------
(reset!)
(insert "one\ntwo\nthree")
(t "line1-beginning" (progn (goto-ec 1) (elb)))
(t "line1-end" (progn (goto-ec 1) (ele)))
(t "line2-beginning" (progn (goto-ec 6) (elb)))
(t "line2-end" (progn (goto-ec 6) (ele)))
(t "line3-beginning" (progn (goto-ec 10) (elb)))
(t "line3-end" (progn (goto-ec 10) (ele)))
(t "current-column-line1" (progn (goto-ec 3) (current-column)))
(t "current-column-line2" (progn (goto-ec 7) (current-column)))
(t "bolp" (progn (goto-ec 5) (bolp)))
(t "eolp" (progn (goto-ec 5) (eolp)))

;; --- delete-region -------------------------------------------------------
;; NOTE: signature divergence.  Emacs is (delete-region BEG END); glemax's
;; takes no arguments and deletes the active region (edit.c:1622).  We
;; therefore compare the *behaviour* by setting the mark; the arity itself
;; is asserted in cases/api-arity.el.
(reset!)
(insert "0123456789")
(goto-ec 6)
(set-mark-ec 3)
(delete-region (region-beginning) (region-end))
(t "after-delete-region-size" (buffer-size))
(t "after-delete-region-content" (esc (buffer-substring (point-min) (point-max))))
(t "after-delete-region-point" (ep))
(goto-ec 1)
(t "after-delete-region-first-char" (char-after))

;; --- insert at an interior point ----------------------------------------
(reset!)
(insert "ac")
(goto-ec 2)
(insert "b")
(t "interior-insert-content" (esc (buffer-substring (point-min) (point-max))))
(t "interior-insert-point" (ep))
(t "interior-insert-size" (buffer-size))

;; --- mark ----------------------------------------------------------------
(reset!)
(insert "mark test")
(goto-ec 5)
(set-mark-ec 1)
(t "mark-value" (emk))
(t "region-beginning" (min (ep) (emk)))
(t "region-end" (max (ep) (emk)))
(goto-ec 1)
(t "mark-survives-goto" (emk))

;; --- empty buffer --------------------------------------------------------
(reset!)
(t "empty-size" (buffer-size))
(t "empty-point-min" (emin))
(t "empty-point-max" (emax))
(t "empty-bobp" (bobp))
(t "empty-eobp" (eobp))
(t "empty-forward-char-clamp" (attempt (lambda () (forward-char 1) (ep))))
(t "empty-backward-char-clamp" (attempt (lambda () (backward-char 1) (ep))))

;; --- buffer with a trailing newline -------------------------------------
(reset!)
(insert "a\n")
(t "trailing-nl-size" (buffer-size))
(t "trailing-nl-max" (emax))
(goto-ec 1)
(t "trailing-nl-eol" (ele))
(goto-ec 3)
(t "trailing-nl-last-line-beginning" (elb))
(t "trailing-nl-last-line-end" (ele))
(t "trailing-nl-last-line-col" (current-column))
