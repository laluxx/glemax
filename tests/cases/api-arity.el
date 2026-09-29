;;; Builtin arities.  Mirrors cases/api-arity.scm.

;; goto-char is deliberately absent: with no argument it falls through to
;; read-from-minibuffer, which blocks under --batch.
(defvar probed
  '("delete-region" "insert" "forward-char" "kill-line"
    "yank" "set-mark" "line-beginning-position" "char-after"
    "buffer-size" "beginning-of-line" "kill-region"))

;; Probe against a non-empty buffer: several of these commands signal for
;; reasons unrelated to arity when the buffer is empty, which would show up
;; as a spurious difference.
(defun seed! ()
  (reset!)
  (insert "abcdef")
  (goto-char (point-min)))

(dolist (name probed)
  (seed!)
  (t (concat "maxargs-" name) (arity-of name)))
