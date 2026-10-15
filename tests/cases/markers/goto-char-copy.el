;;; Adapted from GNU Emacs test/src/marker-tests.el,
;;; `marker-goto-char-from-other-buffer'.

(setq help-buffer (get-buffer-create " *marker-help*"))
(with-current-buffer help-buffer
  (insert "abc")
  (setq marker-1 (make-marker))
  (setq marker-2 (make-marker))
  (set-marker marker-1 (point-max))
  (set-marker marker-2 marker-1)
  (goto-char marker-2)
  (t "goto-char-copied-marker-position" (point))
  (t "goto-char-copied-marker-buffer"
     (eq (marker-buffer marker-2) (current-buffer))))
