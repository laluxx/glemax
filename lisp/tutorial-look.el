;;; tutorial-look.el --- the tutorial, nicer to follow  -*- lexical-binding: t -*-

;; The text is that of Emacs to the letter.  Here it gets faces, and boxes in
;; place of the ">>" of its exercises.  An exercise is done once its keys have
;; been typed while it was in the window, or, if it names none, when point has
;; got past it: then its box is checked, and the header line counts it.  Nothing of this changes the buffer's text.

;;; Code:

(defgroup tutorial-look nil
  "How the tutorial is shown."
  :group 'help)

(defcustom tutorial-look t
  "Whether the tutorial has more than plain text."
  :type 'boolean)

(defface tutorial-title '((t :inherit outline-1 :weight bold :height 1.5))
  "Face of the first line.")
(defface tutorial-heading '((t :inherit outline-1 :weight bold :height 1.25))
  "Face of the headings.")
(defface tutorial-rule '((t :inherit shadow))
  "Face of the lines below headings.")
(defface tutorial-key '((t :inherit help-key-binding))
  "Face of keys.")
(defface tutorial-exercise '((t :inherit font-lock-doc-face))
  "Face of what there is to try.")
(defface tutorial-done '((t :inherit success))
  "Face of the box of an exercise that is done.")
(defface tutorial-todo '((t :inherit warning))
  "Face of the box of an exercise that is not done.")

(defconst tutorial-key-regexp
  (concat "\\_<\\(?:C-M\\|M-C\\|[CM]\\)-\\(?:<chr>\\|SPC\\|DEL\\|[^ \t\n]\\)"
          "\\(?: \\(?:[CM]-[^ \t\n]\\|[0-9a-z]\\_>\\)\\)*"
          "\\|<\\(?:ESC\\|Return\\|Delback\\|Tab\\)>")
  "What a key looks like in the tutorial.")

(defvar-local tutorial--exercises nil
  "The exercises, (OVERLAY . KEYS) with the KEYS not typed yet.")
(defvar-local tutorial--exercise-count 0)
(defvar-local tutorial--window nil
  "What was in the window after the last command, (START . END).")

(defun tutorial--put-face (start end face)
  "Show the text from START to END in FACE, unless it is a notice."
  (unless (get-text-property start 'tutorial-remark)
    (put-text-property start end 'face face)))

(defun tutorial--keys-in (start end)
  "The keys between START and END that can be typed, each once."
  (let ((keys nil))
    (save-excursion
      (goto-char start)
      (while (re-search-forward tutorial-key-regexp end t)
        (let ((key (match-string-no-properties 0)))
          (unless (or (string-match-p "<" key) (member key keys))
            (push key keys)))))
    (nreverse keys)))

(defun tutorial--box (overlay done)
  "Show OVERLAY, on the mark of an exercise, as one that is DONE or not."
  (overlay-put overlay 'display (if done "✓ " "☐ "))
  (overlay-put overlay 'face (if done 'tutorial-done 'tutorial-todo)))

(defun tutorial--find-exercises ()
  "Put a box on each exercise.  Return them as `tutorial--exercises' has them."
  (let ((exercises nil))
    (goto-char (point-min))
    (while (re-search-forward "^>>" nil t)
      (let ((start (match-beginning 0))
            (overlay (make-overlay (match-beginning 0) (match-end 0)))
            (end (save-excursion
                   (forward-line 1)
                   (while (and (not (eobp)) (looking-at-p "[ \t]+[^ \t\n]"))
                     (forward-line 1))
                   (point))))
        (tutorial--put-face start end 'tutorial-exercise)
        (overlay-put overlay 'tutorial-exercise t)
        (tutorial--box overlay nil)
        (push (cons overlay (tutorial--keys-in start end)) exercises)))
    (nreverse exercises)))

(defun tutorial-look (&optional resumed)
  "Give the tutorial in the current buffer its looks.
If RESUMED is non-nil, the exercises before point were done earlier."
  (let ((inhibit-read-only t)
        (case-fold-search nil)
        (modified (buffer-modified-p)))
    (remove-overlays (point-min) (point-max) 'tutorial-exercise t)
    (save-excursion
      (setq tutorial--exercises (tutorial--find-exercises)
            tutorial--exercise-count (length tutorial--exercises)
            tutorial--window nil)
      (goto-char (point-min))
      (tutorial--put-face (point) (line-end-position) 'tutorial-title)
      (while (re-search-forward "^\\* \\(.+\\)\n\\(-+\\)$" nil t)
        (tutorial--put-face (match-beginning 0) (match-end 1)
                            'tutorial-heading)
        (tutorial--put-face (match-beginning 2) (match-end 2) 'tutorial-rule))
      (goto-char (point-min))
      (while (re-search-forward tutorial-key-regexp nil t)
        (tutorial--put-face (match-beginning 0) (match-end 0) 'tutorial-key)))
    (when resumed
      (let ((line (line-beginning-position)))
        (while (and tutorial--exercises
                    (< (overlay-start (car (car tutorial--exercises))) line))
          (tutorial--box (car (pop tutorial--exercises)) t))))
    (set-buffer-modified-p modified)
    (setq buffer-undo-list nil)
    (add-hook 'post-command-hook #'tutorial--check nil t)
    (tutorial--count)))

(defun tutorial--count ()
  "Say in the header line how many exercises are done."
  (let* ((left (length tutorial--exercises))
         (done (- tutorial--exercise-count left))
         (cells (if (> tutorial--exercise-count 0)
                    (/ (* 20 done) tutorial--exercise-count)
                  0)))
    (setq header-line-format
          (concat " " (propertize "Tutorial" 'face 'bold) "  "
                  (propertize (make-string cells ?━) 'face 'tutorial-done)
                  (propertize (make-string (- 20 cells) ?─) 'face 'shadow)
                  (format "  %d of %d exercises  " done
                          tutorial--exercise-count)
                  (propertize "C-x k RET" 'face 'help-key-binding)
                  " stops, and remembers where you were"))))

(defun tutorial--check ()
  "Note the keys just typed for the exercises in the window."
  (when tutorial--exercises
    ;; The keys can have scrolled away what they were typed for.
    (let* ((key (key-description (this-command-keys)))
           (now (cons (window-start) (window-end nil t)))
           (before (or tutorial--window now))
           (start (min (car now) (car before)))
           (end (max (cdr now) (cdr before)))
           (left nil)
           (changed nil))
      (when (or (> (car now) (cdr before)) (< (cdr now) (car before)))
        (setq start (car before) end (cdr before))) ; A jump
      (setq tutorial--window now)
      (dolist (exercise tutorial--exercises)
        (let* ((overlay (car exercise))
               (at (overlay-start overlay))
               (keys (cdr exercise)))
          (if (not (and at
                        (if keys
                            (and (>= at start) (< at end) (member key keys))
                          (> (line-beginning-position) at))))
              (push exercise left)
            (setq keys (delete key keys))
            (setq changed t)
            (if keys
                (push (cons overlay keys) left)
              (tutorial--box overlay t)))))
      (when changed
        (setq tutorial--exercises (nreverse left))
        (tutorial--count)))))

(provide 'tutorial-look)
;;; tutorial-look.el ends here
