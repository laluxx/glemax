;;; backtrace.el --- the debugger's buffer  -*- lexical-binding: t -*-

;; An error is over when it is shown: what is known about it was noted where
;; it was signaled, and nothing here looks at the evaluator.
;;
;; `debugger--enter' gets one report from C, a list of
;;   (CONDITION DATA MESSAGE COMMAND PHASE ARITY FRAMES SOURCE DETAILS TIME)
;; where FRAMES are (NAME FILE LINE), innermost first, and SOURCE is
;; (FILE LINE COLUMN PHASE) for an error the compiler has found in a file.

;;; Code:

(defgroup backtrace nil
  "Viewing of backtraces."
  :group 'lisp)

(defcustom backtrace-context-lines 2
  "Lines of source shown above and below the one a report is about."
  :type 'integer)

(defcustom debugger-history-length 20
  "How many errors the debugger remembers."
  :type 'integer)

(defface debugger-error '((t :inherit error))
  "Face of the first line of a report.")
(defface debugger-message '((t :inherit bold))
  "Face of the message of an error.")
(defface debugger-context '((t :inherit shadow))
  "Face of what is only said for completeness.")
(defface debugger-section '((t :inherit font-lock-keyword-face))
  "Face of the headings of a report.")
(defface debugger-function '((t :inherit font-lock-function-name-face))
  "Face of the functions of a backtrace.")
(defface debugger-file '((t :inherit font-lock-string-face))
  "Face of file names in a report.")
(defface debugger-line '((t :inherit hl-line))
  "Face of the source line a report is about.")

(defvar debugger-reports nil
  "The errors that the debugger has shown, last one first.")
(defvar debugger--shown 0
  "Which of `debugger-reports' is displayed.")
(defvar debugger--unfolded nil
  "What is unfolded: numbers of frames and names of sections.")

;;; Reports

(defun debugger--file-lines (file line)
  "The lines of FILE around LINE as (NUMBER . TEXT), or nil."
  (when (and file line (file-readable-p file))
    (with-temp-buffer
      (insert-file-contents file)
      (let ((number (max 1 (- line backtrace-context-lines)))
            (last (+ line backtrace-context-lines))
            (lines nil))
        (goto-char (point-min))
        (forward-line (1- number))
        (while (and (<= number last) (not (eobp)))
          (push (cons number
                      (buffer-substring-no-properties
                       (line-beginning-position) (line-end-position)))
                lines)
          (setq number (1+ number))
          (forward-line 1))
        (nreverse lines)))))

(defun debugger--call-site (file line callee)
  "The line where the function at LINE of FILE calls CALLEE.
That is LINE itself unless there is exactly one such place."
  (if (not (and callee (file-readable-p file)))
      line
    (with-temp-buffer
      (insert-file-contents file)
      (goto-char (point-min))
      (forward-line (1- line))
      (let ((start (point))
            (call (concat "(" (regexp-quote callee) "\\_>")))
        (forward-line 1)
        (let ((end (if (re-search-forward "^(" nil t)
                       (match-beginning 0)
                     (point-max)))
              (found nil))
          (goto-char start)
          (forward-line 1)
          (while (re-search-forward call end t)
            (push (match-beginning 0) found))
          (if (= (length found) 1)
              (line-number-at-pos (car found))
            line))))))

(defun debugger--insert (text &rest properties)
  "Insert TEXT with PROPERTIES."
  (let ((start (point)))
    (insert text)
    (when properties
      (add-text-properties start (point) properties))))

(defun debugger--insert-source (file line column)
  "Insert the source around LINE of FILE, with a mark below COLUMN."
  (dolist (entry (debugger--file-lines file line))
    (let ((here (= (car entry) line)))
      (debugger--insert (format "  %s %5d │ " (if here "▶" " ") (car entry))
                        'face (if here 'debugger-error 'debugger-context))
      (debugger--insert (cdr entry) 'face (if here 'debugger-line 'default))
      (insert "\n")
      (when (and here column (> column 0))
        (debugger--insert "          │ " 'face 'debugger-context)
        (debugger--insert (concat (make-string (1- column) ?\s) "^\n")
                          'face 'debugger-error)))))

(defun debugger--insert-heading (section title)
  "Insert the heading TITLE of SECTION.  Return non-nil if it is unfolded."
  (let ((open (memq section debugger--unfolded)))
    (debugger--insert (format "%s %s\n" (if open "▾" "▸") title)
                      'face 'debugger-section
                      'debugger-fold section
                      'mouse-face 'highlight
                      'help-echo "mouse-1, TAB: show or hide")
    open))

(defun debugger--insert-frame (index frame width callee)
  "Insert FRAME, number INDEX, its name padded to WIDTH.
CALLEE is the name of the function that it was calling."
  (let* ((name (nth 0 frame))
         (file (nth 1 frame))
         (open (and file (memql index debugger--unfolded)))
         (line (nth 2 frame))
         (site (if file (debugger--call-site file line callee)))
         (start (point)))
    (debugger--insert (format "  %2d  " index) 'face 'debugger-context)
    (debugger--insert name
                      'face 'debugger-function
                      'button t
                      'follow-link t
                      'mouse-face 'highlight
                      'help-echo "mouse-2, RET: describe this function"
                      'action 'backtrace-button-action)
    (if (null file)
        (unless (member name '("command-execute" "lambda"))
          (insert (make-string (+ 2 (max 0 (- width (string-width name)))) ?\s))
          (debugger--insert "built in" 'face 'debugger-context))
      (insert (make-string (+ 2 (max 0 (- width (string-width name)))) ?\s))
      (debugger--insert (format "%s:%d" (file-name-nondirectory file) site)
                        'face 'debugger-file
                        'button t
                        'follow-link t
                        'mouse-face 'highlight
                        'help-echo (abbreviate-file-name file)
                        'action 'backtrace-source-action))
    (insert "\n")
    (when open
      (debugger--insert-source file site nil))
    (add-text-properties start (point)
                         (list 'backtrace-index index
                               'backtrace-function name
                               'debugger-fold index))
    (when file
      (add-text-properties start (point)
                           (list 'backtrace-source file
                                 'backtrace-line site
                                 'backtrace-column 1)))))

(defun debugger--insert-report (report)
  "Insert REPORT."
  (let* ((condition (nth 0 report))
         (data (nth 1 report))
         (message (nth 2 report))
         (command (nth 3 report))
         (phase (nth 4 report))
         (arity (nth 5 report))
         (frames (nth 6 report))
         (source (nth 7 report))
         (details (nth 8 report))
         (beginning (point)))
    (debugger--insert "Debugger entered--Lisp error: " 'face 'debugger-error)
    (insert (prin1-to-string (cons condition data)) "\n")
    (debugger--insert (concat "  " message "\n") 'face 'debugger-message)
    (when arity
      (insert "  " arity "\n"))
    (debugger--insert (format "  %s  ·  %s  ·  %s\n" command phase
                              (nth 9 report))
                      'face 'debugger-context)
    (when source
      (add-text-properties beginning (point)
                           (list 'backtrace-source (nth 0 source)
                                 'backtrace-line (nth 1 source)
                                 'backtrace-column (nth 2 source)
                                 'diagnostic-phase (nth 3 source)
                                 'action 'backtrace-source-action))
      (insert "\n")
      (let ((start (point)))
        (debugger--insert (format "  %s:%d:%d\n"
                                  (abbreviate-file-name (nth 0 source))
                                  (nth 1 source) (nth 2 source))
                          'face 'debugger-file
                          'button t
                          'follow-link t
                          'mouse-face 'highlight
                          'help-echo "mouse-2, RET: visit the error")
        (debugger--insert-source (nth 0 source) (nth 1 source) (nth 2 source))
        (add-text-properties start (point)
                             (list 'backtrace-source (nth 0 source)
                                   'backtrace-line (nth 1 source)
                                   'backtrace-column (nth 2 source)
                                   'action 'backtrace-source-action))))
    (when frames
      (insert "\n")
      (when (debugger--insert-heading
             'frames (format "Backtrace (%d)" (length frames)))
        (let ((index 0)
              (callee nil)
              (width 0))
          (dolist (frame frames)
            (setq width (max width (min 40 (string-width (car frame))))))
          (dolist (frame frames)
            (debugger--insert-frame index frame width callee)
            (setq callee (car frame)
                  index (1+ index))))))
    (when details
      (insert "\n")
      (when (debugger--insert-heading 'details "Details")
        (dolist (line (split-string details "\n"))
          (debugger--insert (concat "  " line "\n") 'face 'debugger-context)))
      (add-text-properties beginning (point)
                           (list 'backtrace-detail details)))))

(defun debugger--header-line ()
  "The keys of the debugger, for the header line."
  (let ((line (if (cdr debugger-reports)
                  (format " Error %d of %d "
                          (- (length debugger-reports) debugger--shown)
                          (length debugger-reports))
                " ")))
    (dolist (entry '(("n/p" . "frame") ("RET" . "describe") ("s" . "source")
                     ("TAB" . "fold") ("l/r" . "older/newer")
                     ("e" . "eval") ("g" . "retry") ("d" . "details")
                     ("q" . "quit")))
      (setq line (concat line " " (propertize (car entry)
                                              'face 'help-key-binding)
                         " " (cdr entry) " ")))
    line))

(defun debugger--redisplay ()
  "Show the current report again."
  (let ((inhibit-read-only t)
        (report (nth debugger--shown debugger-reports)))
    (erase-buffer)
    (when report
      (debugger--insert-report report))
    (setq header-line-format (debugger--header-line))
    (set-buffer-modified-p nil)
    (goto-char (point-min))))

(defun debugger--enter (report)
  "Show REPORT in the buffer *Backtrace*.  Return the buffer."
  (setq debugger-reports (cons report debugger-reports))
  (when (> (length debugger-reports) debugger-history-length)
    (setq debugger-reports (take debugger-history-length debugger-reports)))
  (setq debugger--shown 0
        debugger--unfolded (list 'frames))
  (with-current-buffer (get-buffer-create "*Backtrace*")
    (unless (eq major-mode 'debugger-mode)
      (debugger-mode))
    (debugger--redisplay)
    (current-buffer)))

;;; Commands

(defun debugger--goto (property value)
  "Move to where PROPERTY is VALUE, if anywhere."
  (let ((position (point-min)))
    (while (and position
                (not (equal (get-text-property position property) value)))
      (setq position (next-single-property-change position property)))
    (when position
      (goto-char position))))

(defun debugger-toggle-fold ()
  "Show or hide what belongs to the line at point.
For a frame that is the source of its function."
  (interactive)
  (let ((what (get-text-property (point) 'debugger-fold)))
    (if (null what)
        (backtrace-next-button)
      (if (and (integerp what)
               (null (get-text-property (point) 'backtrace-source)))
          (message "No source is known for this function")
        (setq debugger--unfolded
              (if (memql what debugger--unfolded)
                  (delql what debugger--unfolded)
                (cons what debugger--unfolded)))
        (debugger--redisplay)
        (debugger--goto 'debugger-fold what)
        ;; What was hidden can be below the window.
        (when (and (memql what debugger--unfolded)
                   (eq (window-buffer) (current-buffer)))
          (recenter 1))))))

(defun debugger-toggle-all ()
  "Show or hide the source of every function."
  (interactive)
  (let ((index 0)
        (open nil))
    (dolist (frame (nth 6 (nth debugger--shown debugger-reports)))
      (when (nth 1 frame)
        (setq open (cons index open)))
      (setq index (1+ index)))
    (setq debugger--unfolded
          (append (if (seq-some #'integerp debugger--unfolded) nil open)
                  (seq-remove #'integerp debugger--unfolded)))
    (debugger--redisplay)))

(defun debugger--show (index)
  "Show report number INDEX."
  (if (or (< index 0) (>= index (length debugger-reports)))
      (message (if (< index 0) "This is the last error" "No older errors"))
    (setq debugger--shown index
          debugger--unfolded (list 'frames))
    (debugger--redisplay)))

(defun debugger-older ()
  "Show the error before this one."
  (interactive)
  (debugger--show (1+ debugger--shown)))

(defun debugger-newer ()
  "Show the error after this one."
  (interactive)
  (debugger--show (1- debugger--shown)))

(defun backtrace-forward-frame ()
  "Move to the next frame."
  (interactive)
  (let ((position (next-single-property-change (point) 'backtrace-index)))
    (when (and position
               (null (get-text-property position 'backtrace-index)))
      (setq position (next-single-property-change position 'backtrace-index)))
    (if position
        (goto-char position)
      (message "No more frames"))))

(defun backtrace-backward-frame ()
  "Move to the start of this frame, or to the one before it."
  (interactive)
  (let ((position (previous-single-property-change (point) 'backtrace-index)))
    (when (and position
               (null (get-text-property position 'backtrace-index)))
      (setq position
            (previous-single-property-change position 'backtrace-index)))
    (if (and position (get-text-property position 'backtrace-index))
        (goto-char position)
      (message "No previous frame"))))

(defun backtrace-next-button ()
  "Move to the next button."
  (interactive)
  (let ((position (next-single-property-change (point) 'button)))
    (when (and position (null (get-text-property position 'button)))
      (setq position (next-single-property-change position 'button)))
    (when (and position (get-text-property position 'button))
      (goto-char position))))

(defun backtrace-previous-button ()
  "Move to the previous button."
  (interactive)
  (let ((position (previous-single-property-change (point) 'button)))
    (when (and position (null (get-text-property position 'button)))
      (setq position (previous-single-property-change position 'button)))
    (when (and position (get-text-property position 'button))
      (goto-char position))))

(defun backtrace-source-action (position)
  "Visit the source of what is at POSITION."
  (goto-char position)
  (%backtrace-visit-frame))

(defun backtrace-button-action (position)
  "Describe the function at POSITION."
  (goto-char position)
  (%backtrace-describe-frame))

(defun backtrace-visit-frame ()
  "Visit the source of the function, or the error, at point."
  (interactive)
  (%backtrace-visit-frame))

(defun backtrace-describe-frame ()
  "Do what the line at point offers.
Describe a function, visit a file, show or hide a section."
  (interactive)
  (cond ((eq (get-text-property (point) 'action) 'backtrace-source-action)
         (%backtrace-visit-frame))
        ((get-text-property (point) 'backtrace-function)
         (%backtrace-describe-frame))
        (t (debugger-toggle-fold))))

(defun backtrace-details ()
  "Show all that was said about the error in a buffer of its own."
  (interactive)
  (%backtrace-details))

(defun debugger-retry ()
  "Run the command that failed again, where it was called."
  (interactive)
  (let ((command (intern (nth 3 (nth debugger--shown debugger-reports)))))
    (if (not (commandp command))
        (message "%s is not a command" command)
      (backtrace-quit)
      (call-interactively command))))

(defun debugger-copy ()
  "Copy the report to the kill ring."
  (interactive)
  (kill-new (buffer-substring-no-properties (point-min) (point-max)))
  (message "Copied the report"))

(defun backtrace-quit ()
  "Close the debugger and its window."
  (interactive)
  (kill-buffer-and-window))

(defvar-keymap backtrace-mode-map
  :doc "Keymap for `backtrace-mode'."
  "n" #'backtrace-forward-frame
  "p" #'backtrace-backward-frame
  "RET" #'backtrace-describe-frame
  "s" #'backtrace-visit-frame
  "TAB" #'debugger-toggle-fold
  "S-TAB" #'backtrace-previous-button
  "v" #'debugger-toggle-all
  "d" #'backtrace-details
  "w" #'debugger-copy
  "q" #'backtrace-quit)

(defvar-keymap debugger-mode-map
  :doc "Keymap for `debugger-mode'."
  :parent backtrace-mode-map
  "l" #'debugger-older
  "r" #'debugger-newer
  "e" #'eval-expression
  "g" #'debugger-retry
  "c" #'backtrace-quit)

(define-derived-mode backtrace-mode special-mode "Backtrace"
  "Major mode for viewing backtraces.

\\{backtrace-mode-map}"
  (setq truncate-lines t))

(define-derived-mode debugger-mode backtrace-mode "Debugger"
  "Major mode for looking at errors.

\\{debugger-mode-map}")

(provide 'backtrace)
;;; backtrace.el ends here
