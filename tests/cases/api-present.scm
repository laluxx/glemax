;;; API surface coverage.
;;;
;;; Which editing builtins are actually bound.  glemax is a work in
;;; progress, so the interesting output here is the list of names Emacs
;;; has and glemax does not -- the "no" lines that survive into the
;;; glemax column.
;;;
;;; This case is expected to FAIL; it is a coverage report, not a
;;; behavioural assertion.

(define probed
  '("forward-word" "backward-word"
    "forward-word-strictly" "backward-word-strictly"
    "kill-word" "backward-kill-word"
    "upcase-word" "downcase-word" "capitalize-word"
    "transpose-words" "transpose-chars" "transpose-lines"
    "forward-sexp" "backward-sexp"
    "forward-list" "backward-list"
    "beginning-of-paragraph" "end-of-paragraph"
    "forward-paragraph" "backward-paragraph"
    "indent-region" "upcase-region" "downcase-region" "sort-lines"
    "join-line" "fill-paragraph" "indent-for-tab-command"
    "delete-blank-lines" "open-line" "split-line" "newline"
    "quoted-insert" "self-insert-command"
    "delete-char" "delete-backward-char" "kill-line"
    "yank" "yank-pop" "copy-region-as-kill"
    "search-forward" "re-search-forward"
    "point-min" "point-max" "line-beginning-position" "line-end-position"
    "current-column" "beginning-of-line" "end-of-line"
    "char-after" "char-before" "bobp" "eobp" "bolp" "eolp"
    "buffer-substring" "buffer-size" "buffer-name"
    "set-mark" "mark" "goto-char" "delete-region" "kill-region"
    "set-buffer" "current-buffer" "get-buffer" "rename-buffer"
    "split-window-below" "split-window-right" "delete-window"
    "other-window" "selected-window" "window-list" "window-buffer"
    "put-text-property" "get-text-property" "remove-text-properties"
    "define-face" "set-face-foreground" "set-face-background"
    "load-theme" "deftheme" "custom-theme-set-faces"))

(for-each
 (lambda (name)
   (t (string-append "present-" name) (presentp name)))
 probed)
