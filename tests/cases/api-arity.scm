;;; Builtin arities.
;;;
;;; Probes whether each builtin tolerates five arguments.  Where the two
;;; sides disagree, the glemax binding has a different signature than the
;;; Emacs one -- which is how cases/point.scm ended up needing a special
;;; case for delete-region.
;;;
;;; The buffer is reset between probes because a permissive binding will
;;; happily run with the probe arguments.

;; goto-char is deliberately absent: with no argument it falls through to
;; read-from-minibuffer, which blocks under --batch.
(define probed
  '("delete-region" "insert" "forward-char" "kill-line"
    "yank" "set-mark" "line-beginning-position" "char-after"
    "buffer-size" "beginning-of-line" "kill-region"))

;; Probe against a non-empty buffer: several of these commands signal for
;; reasons unrelated to arity when the buffer is empty, which would show up
;; as a spurious difference.  reset! also clears prefix-arg, so the
;; seeding insert happens exactly once.
(define (seed!)
  (reset!)
  (insert "abcdef")
  (goto-char 0))

(for-each
 (lambda (name)
   (seed!)
   (t (string-append "maxargs-" name) (arity-of name)))
 probed)
