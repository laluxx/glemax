;;; Test prelude for the GNU Emacs side of the differential tests.
;;; Mirrors tests/prelude.scm exactly, in Elisp.

(defun norm (v)
  (cond ((eq v t) "true")
        ((null v) "false")
        ((characterp v) (number-to-string v))
        ((stringp v) (concat "\"" v "\""))
        (t (prin1-to-string v))))

(defun t (name val)
  (princ "\n>>>BEGIN<<<\n")
  (princ name) (princ " => ") (princ (norm val)) (princ "\n")
  (princ ">>>END<<<\n"))

(defun ts (name val expected)
  (princ "\n>>>BEGIN<<<\n")
  (princ name) (princ " => ") (princ (norm val))
  (unless (equal val expected) (princ "   *** MISMATCH ***"))
  (princ "\n")
  (princ ">>>END<<<\n"))

;; Report the outcome of an operation that Emacs is allowed to signal on,
;; so that "Emacs errors, glemax clamps" shows up as a difference rather
;; than aborting the whole run.
(defun attempt (thunk)
  (condition-case nil (funcall thunk) (error 'signalled)))

(defun reset! ()
  (setq prefix-arg nil)
  (goto-char (point-min))
  (when (> (point-max) (point-min))
    (delete-region (point-min) (point-max)))
  (goto-char (point-min))
  (deactivate-mark)
  (set-mark (point-min))
  0)

;; Arity signature of NAME, probed at 0 and 2 arguments -- enough to
;; separate "no arguments" from "BEG END" without feeding garbage to
;; commands that might not survive it.  Any error other than an arity
;; error proves the call was accepted.
(defun arity-probe (name n)
  (condition-case nil
      (progn (apply (intern name) (make-list n 1)) 'accepted)
    (wrong-number-of-arguments 'rejected)
    (error 'accepted-nonarity-error)))

(defun arity-of (name)
  (if (not (fboundp (intern name)))
      'absent
    (list (arity-probe name 0) (arity-probe name 2))))

(defun esc (s)

  ;; Plain Elisp: no cl-lib, so this works under a bare --batch.
  (let ((out "") (i 0) (n (length s)))
    (while (< i n)
      (let ((c (aref s i)))
        (setq out
              (cond ((= c ?\n) (concat out "|NL|"))
                    ((= c ?\t) (concat out "|TAB|"))
                    (t (concat out (char-to-string c))))))
      (setq i (1+ i)))
    out))

;; ------------------------------------------------------------------
;; Coordinate adapter.  Emacs positions are already 1-based, so on this
;; side every helper is the identity.  See tests/prelude.scm.
;; ------------------------------------------------------------------

(defvar ebias 0)

(defun ep () (point))
(defun emin () (point-min))
(defun emax () (point-max))
(defun emk ()
  ;; `mark' returns a marker once it has been set in a real buffer.
  (let ((m (mark)))
    (if (markerp m) (marker-position m) m)))
(defun elb () (line-beginning-position))
(defun ele () (line-end-position))
(defun goto-ec (n) (goto-char n))
(defun set-mark-ec (n) (set-mark n))

;; Is NAME bound as a function?  Mirrored by presentp in prelude.scm.
(defun presentp (name)
  (if (fboundp (intern name)) "yes" "no"))
