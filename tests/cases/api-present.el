;;; API surface coverage.  Mirrors cases/api-present.mon.
;;;
;;; Expected to FAIL: this is a coverage report, not an assertion.

(defvar probed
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

(dolist (name probed)
  (t (concat "present-" name) (presentp name)))
