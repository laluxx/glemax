;;; completion-list.el --- The *Completions* buffer  -*- lexical-binding: t; -*-

;; From minibuffer.el and simple.el of Emacs: the list of candidates in a
;; window, and choosing from it.  Vertico and Corfu show candidates otherwise.

(defun car-less-than-car (a b)
  "Return t if (car A) is numerically less than (car B)."
  (< (car a) (car b)))

(defun display-mouse-p (&optional _display)
  "Return non-nil if DISPLAY has a mouse available."
  t)

(defvar cursor-face--overlay nil "What `cursor-face-highlight-mode' highlights.")

(defun cursor-face--update ()
  "Highlight the text around point that has the `cursor-face' property."
  (when cursor-face--overlay
    (delete-overlay cursor-face--overlay)
    (setq cursor-face--overlay nil))
  (let ((face (and cursor-face-highlight-mode
                   (get-text-property (point) 'cursor-face))))
    (when face
      (setq cursor-face--overlay
            (make-overlay
             (previous-single-property-change (min (point-max) (1+ (point)))
                                              'cursor-face nil (point-min))
             (next-single-property-change (point) 'cursor-face nil (point-max))))
      (overlay-put cursor-face--overlay 'face face))))

(define-minor-mode cursor-face-highlight-mode
  "When enabled, highlight text that has the `cursor-face' property."
  (if cursor-face-highlight-mode
      (add-hook 'post-command-hook #'cursor-face--update nil t)
    (remove-hook 'post-command-hook #'cursor-face--update t)))


;;; From minibuffer.el

(defun completion--selected-candidate ()
  "Return the selected completion candidate if any."
  (when-let* ((window (minibuffer--completions-visible)))
    (with-current-buffer (window-buffer window)
      (get-text-property (point) 'completion--string))))

(defun completions--should-show-p (metadata &optional force-eager-update)
  "Return non-nil if *Completions* should be automatically updated or displayed.

Based on METADATA.

If FORCE-EAGER-UPDATE is non-nil, acts as if the eager-update property
is always true."
  (and
   ;; eager-update is enabled or FORCE-EAGER-UPDATE is true
   ;; (the latter is when we're first starting up completion)
   (or force-eager-update
       (if (eq completion-eager-update 'auto)
           (completion-metadata-get metadata 'eager-update)
         completion-eager-update))
   ;; eager-display is enabled or *Completions* is already displayed.
   (or (if (eq completion-eager-display 'auto)
           (completion-metadata-get metadata 'eager-display)
         completion-eager-display)
       (minibuffer--completions-visible))))

;;; From subr.el

(defun merge-ordered-lists (lists &optional error-function)
  "Merge LISTS in a consistent order.
LISTS is a list of lists of elements.
Merge them into a single list containing the same elements (removing
duplicates), obeying their relative positions in each list.
The order of the (sub)lists determines the final order in those cases where
the order within the sublists does not impose a unique choice.
Equality of elements is tested with `eql'.

If a consistent order does not exist, call ERROR-FUNCTION with
a remaining list of lists that we do not know how to merge.
It should return the candidate to use to continue the merge, which
has to be the head of one of the lists.
By default we choose the head of the first list."
  ;; Algorithm inspired from
  ;; [C3](https://en.wikipedia.org/wiki/C3_linearization)
  (let ((result '()))
    (setq lists (remq nil lists)) ;Don't mutate the original `lists' argument.
    (while (cdr lists)
      ;; Try to find the next element of the result.  This is achieved
      ;; by considering the first element of each input list and accepting
      ;; a candidate if it is consistent with the rest of the input lists.
      (let* ((find-next
	      (lambda (lists)
	        (let ((next nil)
	              (tail lists))
	          (while tail
	            (let ((candidate (caar tail))
	                  (other-lists lists))
	              ;; Ensure CANDIDATE is not in any position but the first
	              ;; in any of the element lists of LISTS.
	              (while other-lists
	                (if (not (memql candidate (cdr (car other-lists))))
	                    (setq other-lists (cdr other-lists))
	                  (setq candidate nil)
	                  (setq other-lists nil)))
	              (if (not candidate)
	                  (setq tail (cdr tail))
	                (setq next candidate)
	                (setq tail nil))))
	          next)))
	     (next (funcall find-next lists)))
	(unless next ;; The graph is inconsistent.
	  (let ((tail lists))
            ;; Try and reduce the "remaining-list" such that its `caar`
            ;; participates in the inconsistency (is part of an actual cycle).
	    (while (and (cdr tail) (null (funcall find-next (cdr tail))))
	      (setq tail (cdr tail)))
	    (setq next (funcall (or error-function
	                            (lambda (remaining-lists)
                                      (message "Inconsistent hierarchy: %S"
                                               remaining-lists)
                                      (caar remaining-lists)))
	                        tail))
	    (unless (assoc next lists #'eql)
	      (error "Invalid candidate returned by error-function: %S" next))
	    ;; Break the cycle, while keeping other dependencies.
            (dolist (list lists) (setcdr list (remq next (cdr list))))))
	;; The graph is consistent so far, add NEXT to result and
	;; merge input lists, dropping NEXT from their heads where
	;; applicable.
	(push next result)
	(setq lists
	      (delq nil
		    (mapcar (lambda (l) (if (eql (car l) next) (cdr l) l))
		            lists)))))
    (if (null result) (car lists) ;; Common case.
      (append (nreverse result) (car lists)))))

;;; From minibuffer.el

(defun minibuffer-force-complete (&optional start end dont-cycle)
  "Complete the minibuffer to an exact match.
Repeated uses step through the possible completions.
DONT-CYCLE tells the function not to setup cycling."
  (interactive)
  (setq minibuffer-scroll-window nil)
  ;; FIXME: Need to deal with the extra-size issue here as well.
  ;; FIXME: ~/src/emacs/t<M-TAB>/lisp/minibuffer.el completes to
  ;; ~/src/emacs/trunk/ and throws away lisp/minibuffer.el.
  (let* ((start (copy-marker (or start (minibuffer--completion-prompt-end))))
         (end (or end (point-max)))
         ;; (md (completion--field-metadata start))
         (all (completion-all-sorted-completions start end))
         (base (+ start (or (cdr (last all)) 0))))
    (cond
     ((not (consp all))
      (completion--message
       (if all "No more completions" "No completions")))
     ((not (consp (cdr all)))
      (let ((done (equal (car all) (buffer-substring-no-properties base end))))
        (unless done (completion--replace base end (car all)))
        (completion--done (buffer-substring-no-properties start (point))
                          'finished (when done "Sole completion"))))
     (t
      (completion--replace base end (car all))
      (setq end (+ base (length (car all))))
      (completion--done (buffer-substring-no-properties start (point)) 'sole)
      (setq this-command 'completion-at-point) ;For completion-in-region.
      ;; Set cycling after modifying the buffer since the flush hook resets it.
      (unless dont-cycle
        ;; If completing file names, (car all) may be a directory, so we'd now
        ;; have a new set of possible completions and might want to reset
        ;; completion-all-sorted-completions to nil, but we prefer not to,
        ;; so that repeated calls minibuffer-force-complete still cycle
        ;; through the previous possible completions.
        (let ((last (last all)))
          (setcdr last (cons (car all) (cdr last)))
          (completion--cache-all-sorted-completions start end (cdr all)))
        ;; Make sure repeated uses cycle, even though completion--done might
        ;; have added a space or something that moved us outside of the field.
        ;; (bug#12221).
        (let* ((table minibuffer-completion-table)
               (pred minibuffer-completion-predicate)
               (extra-prop completion-extra-properties)
               (cmd
                (lambda () "Cycle through the possible completions."
                  (interactive)
                  (let ((completion-extra-properties extra-prop))
                    (completion-in-region start (point) table pred)))))
          (setq completion-cycling
                (set-transient-map
                 (let ((map (make-sparse-keymap)))
                   (define-key map [remap completion-at-point] cmd)
                   (define-key map (vector last-command-event) cmd)
                   map)))))))))

(defun minibuffer-visible-completions--maybe-compose-map (map)
  (cond
   ((eq minibuffer-visible-completions 'up-down)
    (make-composed-keymap (list minibuffer-visible-completions-up-down-map map)))
   ((eq minibuffer-visible-completions t)
    (make-composed-keymap (list minibuffer-visible-completions-map map)))
   (t map)))

;;; From simple.el

(defun switch-to-completions ()
  "Select the completion list window."
  (interactive)
  (when-let* ((window (or (minibuffer--completions-visible)
		          ;; Make sure we have a completions window.
                          (progn (minibuffer-completion-help)
                                 (minibuffer--completions-visible)))))
    (select-window window)
    (completion--lazy-insert-strings)
    (when (bobp)
      (cond
       ((and (memq this-command '(completion-at-point minibuffer-complete))
             (equal (this-command-keys) [backtab]))
        (goto-char (point-max))
        (last-completion))
       (t (first-completion))))))

;;; From minibuffer.el

(defcustom minibuffer-visible-completions nil
  "Whether to enable navigation of candidates in *Completions* from minibuffer.
When non-nil, if the *Completions* buffer is displayed in a window,
you can use the arrow keys in the minibuffer to move point in
the window showing the *Completions* buffer.  Typing `RET' selects
the highlighted completion candidate.
If the *Completions* buffer is not displayed on the screen, or this
variable is nil, the arrow keys move point in the minibuffer as usual,
and `RET' accepts the input typed into the minibuffer.
If the value is t, both up/down and right/left arrow keys move point
in *Completions*; if the value is \\+`up-down', only up/down arrow
keys move point in *Completions*, while left/right arrows move point
in the minibuffer window."
  :type '(choice (const :tag
                        "Disable completions navigation with arrow keys" nil)
                 (const :tag
                        "Enable completions navigation with arrow keys" t)
                 (const :tag
                        "Enable completions navigation with up/down arrows"
                        up-down))
  :version "30.1")

(defun minibuffer-force-complete-and-exit ()
  "Complete the minibuffer with first of the matches and exit."
  (interactive)
  ;; If `completion-cycling' is t, then surely a
  ;; `minibuffer-force-complete' has already executed.  This is not
  ;; just for speed: the extra rotation caused by the second
  ;; unnecessary call would mess up the final result value
  ;; (bug#34116).
  (unless completion-cycling
    (minibuffer-force-complete nil nil 'dont-cycle))
  (completion--complete-and-exit
   (minibuffer--completion-prompt-end) (point-max) #'exit-minibuffer
   ;; If the previous completion completed to an element which fails
   ;; test-completion, then we shouldn't exit, but that should be rare.
   (lambda ()
     (if minibuffer--require-match
         (completion--message "Incomplete")
       ;; If a match is not required, exit after all.
       (exit-minibuffer)))))

(defun minibuffer-completion-help (&optional start end)
  "Display a list of possible completions of the current minibuffer contents."
  (interactive)
  (message "Making completion list...")
  (let* ((start (or start (minibuffer--completion-prompt-end)))
         (end (or end (point-max)))
         (string (buffer-substring start end))
         (md (completion--field-metadata start))
         (completion-lazy-hilit t)
         (completions (completion-all-completions
                       string
                       minibuffer-completion-table
                       minibuffer-completion-predicate
                       (- (point) start)
                       md)))
    (message nil)
    (when (or completion-auto-deselect completion-eager-update)
      (add-hook 'after-change-functions #'completions--after-change nil t))
    (if (or (null completions)
            (and (not (consp (cdr completions)))
                 (equal (car completions) string)))
        (progn
          ;; If there are no completions, or if the current input is already
          ;; the sole completion, then hide (previous&stale) completions.
          (minibuffer-hide-completions)
          (if completions
              (completion--message "Sole completion")
            (unless completion-fail-discreetly
	      (ding)
	      (completion--message "No match"))))

      (let* ((last (last completions))
             (base-size (or (cdr last) 0))
             (prefix (unless (zerop base-size) (substring string 0 base-size)))
             (minibuffer-completion-base (substring string 0 base-size))
             (ctable minibuffer-completion-table)
             (cpred minibuffer-completion-predicate)
             (cprops completion-extra-properties)
             (field-end
              (save-excursion
                (forward-char
                 (cdr (completion-boundaries (buffer-substring start (point))
                                             ctable
                                             cpred
                                             (buffer-substring (point) end))))
                (point)))
             (field-char (and (< field-end end) (char-after field-end)))
             (base-position (list (+ start base-size) field-end))
             (all-md (completion--metadata (buffer-substring-no-properties
                                            start (point))
                                           base-size md
                                           ctable
                                           cpred))
             (ann-fun (completion-metadata-get all-md 'annotation-function))
             (aff-fun (completion-metadata-get all-md 'affixation-function))
             (sort-fun (completion-metadata-get all-md 'display-sort-function))
             (group-fun (completion-metadata-get all-md 'group-function))
             (mainbuf (current-buffer))
             (current-candidate-and-offset
              (when-let* ((buffer (get-buffer "*Completions*"))
                          (window (get-buffer-window buffer 0)))
                (with-current-buffer buffer
                  (when-let* ((cand (completion-list-candidate-at-point
                                     (window-point window))))
                    (cons (car cand) (- (point) (cadr cand)))))))
             ;; If the *Completions* buffer is shown in a new
             ;; window, mark it as softly-dedicated, so bury-buffer in
             ;; minibuffer-hide-completions will know whether to
             ;; delete the window or not.
             (display-buffer-mark-dedicated 'soft))
        (with-current-buffer-window
          "*Completions*"
          ;; This is a copy of `display-buffer-fallback-action'
          ;; where `display-buffer-use-some-window' is replaced
          ;; with `display-buffer-at-bottom'.
          `((display-buffer--maybe-same-window
             display-buffer-reuse-window
             display-buffer--maybe-pop-up-frame
             ;; Use `display-buffer-below-selected' for inline completions,
             ;; but not in the minibuffer (e.g. in `eval-expression')
             ;; for which `display-buffer-at-bottom' is used.
             ,(if (eq (selected-window) (minibuffer-window))
                  'display-buffer-at-bottom
                'display-buffer-below-selected))
            (window-height . completions--fit-window-to-buffer)
            ,(when temp-buffer-resize-mode
               '(preserve-size . (nil . t)))
            (body-function
             . ,#'(lambda (window)
                    (with-current-buffer mainbuf
                      ;; Remove the base-size tail because `sort' requires a properly
                      ;; nil-terminated list.
                      (when last (setcdr last nil))

                      ;; Sort first using the `display-sort-function'.
                      ;; FIXME: This function is for the output of
                      ;; all-completions, not
                      ;; completion-all-completions.  Often it's the
                      ;; same, but not always.
                      (setq completions (if sort-fun
                                            (funcall sort-fun completions)
                                          (pcase completions-sort
                                            ('nil completions)
                                            ('alphabetical (minibuffer-sort-alphabetically completions))
                                            ('historical (minibuffer-sort-by-history completions))
                                            (_ (funcall completions-sort completions)))))

                      ;; After sorting, group the candidates using the
                      ;; `group-function'.
                      (when group-fun
                        (setq completions
                              (minibuffer--group-by
                               group-fun
                               (pcase completions-group-sort
                                 ('nil #'identity)
                                 ('alphabetical
                                  (lambda (groups)
                                    (sort groups
                                          (lambda (x y)
                                            (string< (car x) (car y))))))
                                 (_ completions-group-sort))
                               completions)))

                      (cond
                       (aff-fun
                        (setq completions
                              (funcall aff-fun completions)))
                       (ann-fun
                        (setq completions
                              (mapcar (lambda (s)
                                        (let ((ann (funcall ann-fun s)))
                                          (if ann (list s ann) s)))
                                      completions))))

                      (with-current-buffer standard-output
                        (setq-local completion-base-position base-position)
                        (setq-local completion-list-insert-choice-function
                               (lambda (start end choice)
                                 (unless (or (zerop (length prefix))
                                             (equal prefix
                                                    (buffer-substring-no-properties
                                                     (max (point-min)
                                                          (- start (length prefix)))
                                                     start)))
                                   (message "*Completions* out of date"))
                                 (when (> (point) end)
                                   ;; Completion suffix has changed, have to adapt.
                                   (setq end (+ end
                                                (cdr (completion-boundaries
                                                      (concat prefix choice) ctable cpred
                                                      (buffer-substring end (point))))))
                                   ;; Stopped before some field boundary.
                                   (when (> (point) end)
                                     (setq field-char (char-after end))))
                                 (when (and field-char
                                            (= (aref choice (1- (length choice)))
                                               field-char))
                                   (setq end (1+ end)))
                                 ;; Tried to use a marker to track buffer changes
                                 ;; but that clashed with another existing marker.
                                 (decf (nth 1 base-position)
                                          (- end start (length choice)))
                                 ;; FIXME: Use `md' to do quoting&terminator here.
                                 (completion--replace start (min end (point-max)) choice)
                                 (let* ((minibuffer-completion-table ctable)
                                        (minibuffer-completion-predicate cpred)
                                        (completion-extra-properties cprops)
                                        (result (concat prefix choice))
                                        (bounds (completion-boundaries
                                                 result ctable cpred "")))
                                   ;; If the completion introduces a new field, then
                                   ;; completion is not finished.
                                   (completion--done result
                                                     (if (eq (car bounds) (length result))
                                                         'exact 'finished))))))

                      (display-completion-list completions nil group-fun)
                      (when current-candidate-and-offset
                        (with-current-buffer standard-output
                          (when-let* ((match (text-property-search-forward
                                              'completion--string (car current-candidate-and-offset) t)))
                            (goto-char (prop-match-beginning match))
                            ;; Preserve the exact offset for the sake of
                            ;; `choose-completion-deselect-if-after'.
                            (forward-char (cdr current-candidate-and-offset))
                            (set-window-point window (point)))))))))
          nil)))
    nil))

;;; From simple.el

(defvar completion-list-mode-map
  (let ((map (make-sparse-keymap)))
    (set-keymap-parent map special-mode-map)
    (define-key map "g" nil) ;; There's nothing to revert from.
    (define-key map [mouse-2] 'choose-completion)
    (define-key map [follow-link] 'mouse-face)
    (define-key map [down-mouse-2] nil)
    (define-key map "\C-m" 'choose-completion)
    (define-key map "\e\e\e" 'delete-completion-window)
    (define-key map [remap keyboard-quit] #'delete-completion-window)
    (define-key map [up] 'previous-line-completion)
    (define-key map [down] 'next-line-completion)
    (define-key map [left] 'previous-column-completion)
    (define-key map [right] 'next-column-completion)
    (define-key map [?\t] 'next-completion)
    (define-key map [backtab] 'previous-completion)
    (define-key map [M-up] 'minibuffer-previous-completion)
    (define-key map [M-down] 'minibuffer-next-completion)
    (define-key map "\M-\r" 'minibuffer-choose-completion)
    (define-key map "z" 'kill-current-buffer)
    (define-key map "n" 'next-completion)
    (define-key map "p" 'previous-completion)
    (define-key map "\M-g\M-c" 'switch-to-minibuffer)
    map)
  "Local map for completion list buffers.")

(define-derived-mode completion-list-mode nil "Completion List"
  "Major mode for buffers showing lists of possible completions.
Type \\<completion-list-mode-map>\\[choose-completion] in the completion list\
 to select the completion near point.
Or click to select one with the mouse.

See the `completions-format' user option to control how this
buffer is formatted.

\\{completion-list-mode-map}")

(defun completion-setup-function ()
  (let* ((mainbuf (current-buffer))
         (base-dir
          ;; FIXME: This is a bad hack.  We try to set the default-directory
          ;; in the *Completions* buffer so that the relative file names
          ;; displayed there can be treated as valid file names, independently
          ;; from the completion context.  But this suffers from many problems:
          ;; - It's not clear when the completions are file names.  With some
          ;;   completion tables (e.g. bzr revision specs), the listed
          ;;   completions can mix file names and other things.
          ;; - It doesn't pay attention to possible quoting.
          ;; - With fancy completion styles, the code below will not always
          ;;   find the right base directory.
          (if minibuffer-completing-file-name
              (file-name-directory
               (expand-file-name
                (buffer-substring (minibuffer-prompt-end) (point)))))))
    (with-current-buffer standard-output
      (let ((base-position completion-base-position)
            (insert-fun completion-list-insert-choice-function)
            (lazy-button completions--lazy-insert-button))
        (completion-list-mode)
        (when completions-highlight-face
          (setq-local cursor-face-highlight-nonselected-window t))
        (setq-local completions--lazy-insert-button lazy-button)
        (setq-local completion-base-position base-position)
        (setq-local completion-list-insert-choice-function insert-fun))
      (setq-local completion-reference-buffer mainbuf)
      (if base-dir (setq default-directory base-dir))
      (when completion-tab-width
        (setq tab-width completion-tab-width))
      (add-hook 'window-scroll-functions
                'completion--lazy-insert-strings-on-scroll nil t)
      ;; Maybe enable cursor completions-highlight.
      (when completions-highlight-face
        (cursor-face-highlight-mode 1))
      ;; Maybe insert help string.
      (when completion-show-help
	(goto-char (point-min))
        (let ((helps
               (with-current-buffer (window-buffer (active-minibuffer-window))
                 (let ((minibuffer-visible-completions--always-bind t))
                   (list
                    (substitute-command-keys
	             (if (display-mouse-p)
	                 "Click or type \\[minibuffer-choose-completion] on a completion to select it.\n"
                       "Type \\[minibuffer-choose-completion] on a completion to select it.\n"))
                    (if (eq minibuffer-visible-completions t)
                        (substitute-command-keys
		         "Type \\[minibuffer-next-completion], \\[minibuffer-previous-completion], \
\\[minibuffer-next-line-completion], \\[minibuffer-previous-line-completion] \
to move point between completions.\n\n")
                      (substitute-command-keys
		       "Type \\[minibuffer-next-completion] or \\[minibuffer-previous-completion] \
to move point between completions.\n\n")))))))
          (dolist (help helps)
            (insert help)))))))

(defun choose-completion (&optional event no-exit no-quit)
  "Choose the completion at point.
If EVENT, use EVENT's position to determine the starting position.
With prefix argument NO-EXIT, insert the completion at point to the
minibuffer, but don't exit the minibuffer.  When the prefix argument
is not provided, then whether to exit the minibuffer depends on the value
of `completion-no-auto-exit'.
If NO-QUIT is non-nil, insert the completion at point to the
minibuffer, but don't quit the completions window."
  (interactive (list last-nonmenu-event current-prefix-arg))
  ;; In case this is run via the mouse, give temporary modes such as
  ;; isearch a chance to turn off.
  (run-hooks 'mouse-leave-buffer-hook)
  (with-current-buffer (window-buffer (posn-window (event-start event)))
    (let ((buffer completion-reference-buffer)
          (base-position completion-base-position)
          (insert-function completion-list-insert-choice-function)
          (completion-no-auto-exit (if no-exit t completion-no-auto-exit))
          (choice
           (if choose-completion-deselect-if-after
               (or (get-text-property (posn-point (event-start event))
                                      'completion--string)
                   (error "No completion here"))
             (or (car (completion-list-candidate-at-point
                       (posn-point (event-start event))))
                 (error "No completion here")))))

      (unless (buffer-live-p buffer)
        (error "Destination buffer is dead"))
      (unless no-quit
        (quit-window nil (posn-window (event-start event))))

      (with-current-buffer buffer
        (choose-completion-string
         choice buffer
         (or base-position
             ;; If all else fails, just guess.
             (list (choose-completion-guess-base-position choice)))
         insert-function)))))

(defun choose-completion-string (choice &optional
                                        buffer base-position insert-function)
  "Switch to BUFFER and insert the completion choice CHOICE.
BASE-POSITION says where to insert the completion.
INSERT-FUNCTION says how to insert the completion and falls
back on `completion-list-insert-choice-function' when nil."

  ;; If BUFFER is the minibuffer, exit the minibuffer
  ;; unless it is reading a file name and CHOICE is a directory,
  ;; or completion-no-auto-exit is non-nil.

  (let* ((buffer (or buffer completion-reference-buffer))
	 (mini-p (minibufferp buffer)))
    ;; If BUFFER is a minibuffer, barf unless it's the currently
    ;; active minibuffer.
    (if (and mini-p
             (not (and (active-minibuffer-window)
                       (equal buffer
			     (window-buffer (active-minibuffer-window))))))
	(error "Minibuffer is not active for completion")
      ;; Set buffer so buffer-local choose-completion-string-functions works.
      (set-buffer buffer)
      (unless (run-hook-with-args-until-success
	       'choose-completion-string-functions
               ;; The fourth arg used to be `mini-p' but was useless
               ;; (since minibufferp can be used on the `buffer' arg)
               ;; and indeed unused.  The last used to be `base-size', so we
               ;; keep it to try and avoid breaking old code.
	       choice buffer base-position nil)
        ;; This remove-text-properties should be unnecessary since `choice'
        ;; comes from buffer-substring-no-properties.
        ;;(remove-text-properties 0 (length choice) '(mouse-face nil) choice)
	;; Insert the completion into the buffer where it was requested.
        (funcall (or insert-function completion-list-insert-choice-function)
                 (or (car base-position) (point))
                 (or (cadr base-position) (point))
                 choice)
        ;; Update point in the window that BUFFER is showing in.
	(let ((window (get-buffer-window buffer t)))
	  (set-window-point window (point)))
	;; If completing for the minibuffer, exit it with this choice.
	(and (not completion-no-auto-exit)
             (minibufferp buffer)
	     minibuffer-completion-table
	     ;; If this is reading a file name, and the file name chosen
	     ;; is a directory, don't exit the minibuffer.
             (let* ((result (buffer-substring (field-beginning) (point)))
                    (bounds
                     (completion-boundaries result minibuffer-completion-table
                                            minibuffer-completion-predicate
                                            "")))
               (if (eq (car bounds) (length result))
                   ;; The completion chosen leads to a new set of completions
                   ;; (e.g. it's a directory): don't exit the minibuffer yet.
                   (let ((mini (active-minibuffer-window)))
                     (select-window mini)
                     (when minibuffer-auto-raise
                       (raise-frame (window-frame mini))))
                 (exit-minibuffer))))))))

(defvar choose-completion-string-functions nil
  "Functions that may override the normal insertion of a completion choice.
These functions are called in order with three arguments:
CHOICE - the string to insert in the buffer,
BUFFER - the buffer in which the choice should be inserted,
BASE-POSITION - where to insert the completion.

Functions should also accept and ignore a potential fourth
argument, passed for backwards compatibility.

If a function in the list returns non-nil, that function is supposed
to have inserted the CHOICE in the BUFFER, and possibly exited
the minibuffer; no further functions will be called.

If all functions in the list return nil, that means to use
the default method of inserting the completion in BUFFER.")

(defun next-completion (&optional n)
  "Move according to `completions-format' to next completion item.
In horizontal format movement is between columns within the same line,
in vertical format between lines within the same column.  With non-nil
`completion-auto-wrap', movement continues to the next line or column,
respectively."
  (interactive "p")
  (pcase completions-format
    ('vertical (next-line-completion n))
    (_ (next-column-completion n))))

(defun previous-completion (&optional n)
  "Move according to `completions-format' to previous completion item.
In horizontal format movement is between columns within the same line,
in vertical format between lines within the same column.  With non-nil
`completion-auto-wrap', movement continues to the next line or column,
respectively."
  (interactive "p")
  (pcase completions-format
    ('vertical (previous-line-completion n))
    (_ (previous-column-completion n))))

(defun next-line-completion (&optional n)
  "Move to completion candidate on the next line in the completions buffer.
With prefix argument N, move N lines forward (negative N means move
backward).  In vertical format (see user option `completions-format')
this command moves line-wise through all columns in the completions
buffer, in horizontal format movement is confined to the current column
of completions.

Also see the `completion-auto-wrap' variable."
  (interactive "p")
  (let ((tabcommand (member (this-command-keys) '("\t" [backtab])))
        line column pos found last first)
    (catch 'bound
      (when (and (bobp)
                 (> n 0)
                 (get-text-property (point) 'mouse-face)
                 (not (get-text-property (point) 'first-completion)))
        (let ((inhibit-read-only t))
          (add-text-properties (point) (1+ (point)) '(first-completion t)))
        (setq n (1- n)))

      (if (get-text-property (point) 'mouse-face)
          ;; If in a completion, move to the start of it.
          (completion--move-to-candidate-start)
        ;; Try to move to the previous completion.
        (setq pos (previous-single-property-change (point) 'mouse-face))
        (if pos
            ;; Move to the start of the previous completion.
            (progn
              (goto-char pos)
              (unless (get-text-property (point) 'mouse-face)
                (goto-char (previous-single-property-change
                            (point) 'mouse-face nil (point-min)))))
          (cond ((> n 0) (setq n (1- n)) (first-completion))
                ((< n 0) (first-completion)))))

    (while (> n 0)
      (setq found nil pos (point) column (current-column)
            line (line-number-at-pos)
            last (= (point) (save-excursion (last-completion) (point))))
      (if (and (eq completions-format 'vertical)
               completion-auto-wrap last)
          (if (and (eq completion-auto-select t) tabcommand
                   (minibufferp completion-reference-buffer))
              (progn
                (completions--clear-selection)
                (throw 'bound nil))     ; Skip to minibuffer.
            (first-completion))         ; Wrap from last to first item.
        (completion--move-to-candidate-end)
        (while (and (not found)
                    (eq (forward-line 1) 0)
                    (not (eobp))
                    (move-to-column column))
          (when (get-text-property (point) 'mouse-face)
            (setq found t)))
        (when (not found)
          (if (and (not completion-auto-wrap)
                   (if (eq completions-format 'vertical)
                       (and (or last (get-text-property (point) 'mouse-face))
                            (last-completion))
                     (goto-char pos)))
              t
            (save-excursion
              (setq pos nil)
              (goto-char (point-min))
              (when (and (eq (move-to-column column) column)
                         (get-text-property (point) 'mouse-face))
                (setq pos (point)))
              (while (and (not pos) (> line (line-number-at-pos)))
                (forward-line 1)
                (when (and (eq (move-to-column column) column)
                           (get-text-property (point) 'mouse-face))
                  (setq pos (point)))))
            (if pos (goto-char pos))
            (when (eq completions-format 'vertical)
              (next-column-completion 1)))))   ; Move to next column.
      (setq n (1- n)))

    (while (< n 0)
      (setq found nil pos (point) column (current-column)
            line (line-number-at-pos)
            first (= (point) (save-excursion (first-completion) (point))))
      (if (and (eq completions-format 'vertical)
               completion-auto-wrap first)
          (if (and (eq completion-auto-select t) tabcommand
                   (minibufferp completion-reference-buffer))
              (progn
                (completions--clear-selection)
                (throw 'bound nil))     ; Skip to minibuffer.
            (last-completion))          ; Wrap from first to last item.
        (completion--move-to-candidate-start)
        (while (and (not found)
                    (eq (forward-line -1) 0)
                    (move-to-column column))
          (when (get-text-property (point) 'mouse-face)
            (setq found t)))
        (when (not found)
          (if (and (not completion-auto-wrap)
                   (if (eq completions-format 'vertical)
                       (and (or last first
                                (get-text-property (point) 'mouse-face))
                            first (first-completion))
                     (goto-char pos)))
              t
            (save-excursion
              (setq pos nil)
              (goto-char (point-max))
              (when (and (eq (move-to-column column) column)
                         (get-text-property (point) 'mouse-face))
                (setq pos (point)))
              (while (and (not pos) (< line (line-number-at-pos)))
                (forward-line -1)
                (when (and (eq (move-to-column column) column)
                           (get-text-property (point) 'mouse-face))
                  (setq pos (point)))))
            (if pos (goto-char pos))
            (when (eq completions-format 'vertical)
              (previous-column-completion 1)   ; Move to previous column.
              (setq column (current-column))
              ;; Move to last item in this column (previous column may
              ;; have fewer items).
              (while (not (eobp))
                (move-to-column column)
                (setq pos (point))
                (forward-line))
              (goto-char pos)))))
      (setq n (1+ n))))

    (when (/= 0 n)
      (switch-to-minibuffer))))

(defun previous-line-completion (&optional n)
  "Move to completion candidate on the previous line in the completions buffer.
With prefix argument N, move back N lines (negative N means move
forward).  In vertical format (see user option `completions-format')
this command moves line-wise through all columns in the completions
buffer, in horizontal format movement is confined to the current column
of completions.

Also see the `completion-auto-wrap' variable."
  (interactive "p")
  (next-line-completion (- n)))

;;; From minibuffer.el

(defun display-completion-list (completions &optional common-substring group-fun)
  "Display the list of completions, COMPLETIONS, using `standard-output'.
Each element may be just a symbol or string
or may be a list of two strings to be printed as if concatenated.
If it is a list of two strings, the first is the actual completion
alternative, the second serves as annotation.
`standard-output' must be a buffer.
The actual completion alternatives, as inserted, are given `mouse-face'
properties of `highlight'.
At the end, this runs the normal hook `completion-setup-hook'.
It can find the completion buffer in `standard-output'.
GROUP-FUN is a `group-function' used for grouping the completion
candidates."
  (declare (advertised-calling-convention (completions) "24.4"))
  (if common-substring
      (setq completions (completion-hilit-commonality
                         completions (length common-substring)
                         ;; We don't know the base-size.
                         nil)))
  (if (not (bufferp standard-output))
      ;; This *never* (ever) happens, so there's no point trying to be clever.
      (with-temp-buffer
	(let ((standard-output (current-buffer))
	      (completion-setup-hook nil))
          (with-suppressed-warnings ((callargs display-completion-list))
	    (display-completion-list completions common-substring group-fun)))
	(princ (buffer-string)))

    (with-current-buffer standard-output
      (goto-char (point-max))
      (if completions-header-format
          (insert (format completions-header-format (length completions)))
        (unless completion-show-help
          ;; Ensure beginning-of-buffer isn't a completion.
          (insert (propertize "\n" 'face '(:height 0)))))
      (completion--insert-strings completions group-fun)))

  (run-hooks 'completion-setup-hook)
  nil)

;;; From simple.el

(defun delete-completion-window ()
  "Delete the completion list window.
Go to the window from which completion was requested."
  (interactive)
  (let ((buf completion-reference-buffer))
    (if (one-window-p t)
	(if (window-dedicated-p) (delete-frame))
      (delete-window (selected-window))
      (if (get-buffer-window buf)
	  (select-window (get-buffer-window buf))))))

(defcustom completion-auto-select nil
  "If non-nil, automatically select the window showing the *Completions* buffer.
When the value is t, pressing TAB will switch to the completion list
buffer when Emacs pops up a window showing that buffer.
If the value is `second-tab', then the first TAB will pop up the
window showing the completions list buffer, and the next TAB will
select that window.
See `completion-auto-help' for controlling when the window showing
the completions is popped up and down."
  :type '(choice (const :tag "Don't auto-select completions window" nil)
                 (const :tag "Select completions window on first TAB" t)
                 (const :tag "Select completions window on second TAB"
                        second-tab))
  :version "29.1"
  :group 'completion)

(defcustom completion-auto-wrap t
  "Non-nil means to wrap around when selecting completion candidates.
This affects the commands `next-completion', `previous-completion',
`next-line-completion' and `previous-line-completion'.
When `completion-auto-select' is t, it wraps through the minibuffer
for the commands bound to the TAB key."
  :type 'boolean
  :version "29.1"
  :group 'completion)

;;; From minibuffer.el

(defcustom completion-auto-deselect t
  "If non-nil, deselect current completion candidate when you type in minibuffer.

A non-nil value means that after typing at the minibuffer prompt,
any completion candidate highlighted in *Completions* window (to
indicate that it is the selected candidate) will be un-highlighted,
and point in the *Completions* window will be moved off such a candidate.
This means that `RET' (`minibuffer-choose-completion-or-exit') will exit
the minibuffer with the minibuffer's current contents, instead of the
selected completion candidate."
  :type '(choice (const :tag "Candidates in *Completions* stay selected as you type" nil)
                 (const :tag "Typing deselects any completion candidate in *Completions*" t))
  :version "30.1")

;;; From simple.el

(defvar completion-list-insert-choice-function #'completion--replace
  "Function to use to insert the text chosen in *Completions*.
Called with three arguments (BEG END TEXT), it should replace the text
between BEG and END with TEXT.  Expected to be set buffer-locally
in the *Completions* buffer.")

(defvar completion-base-position nil
  "Position of the base of the text corresponding to the shown completions.
This variable is used in the *Completions* buffers.
Its value is a list of the form (START END) where START is the place
where the completion should be inserted and END (if non-nil) is the end
of the text to replace.  If END is nil, point is used instead.")

;;; From minibuffer.el

(defcustom completions-max-height nil
  "Maximum height for *Completions* buffer window."
  :type '(choice (const nil) natnum)
  :version "29.1")

(defcustom completions-format 'horizontal
  "Define the appearance and sorting of completions.
If the value is `vertical', display completions sorted vertically
in columns in the *Completions* buffer.
If the value is `horizontal', display completions sorted in columns
horizontally in alphabetical order, rather than down the screen.
If the value is `one-column', display completions down the screen
in one column."
  :type '(choice (const horizontal) (const vertical) (const one-column))
  :version "23.2")

(defcustom completions-header-format
  (propertize "%s possible completions:\n" 'face 'shadow)
  "If non-nil, the format string for completions heading line.
The heading line is inserted before the completions, and is intended
to summarize the completions.
The format string may include one %s, which will be replaced with
the total count of possible completions.
If this is nil, no heading line will be shown."
  :type '(choice (const :tag "No heading line" nil)
                 (string :tag "Format string for heading line"))
  :version "29.1")

(defcustom completions-detailed nil
  "When non-nil, display completions with details added as prefix/suffix.
This makes some commands (for instance, \\[describe-symbol]) provide a
detailed view with more information prepended or appended to
completions."
  :type 'boolean
  :version "28.1")

(defvar completion-show-inline-help t
  "If non-nil, print helpful inline messages during completion.")

(defcustom completions-sort 'alphabetical
  "Sort candidates in the *Completions* buffer.

Completion candidates in the *Completions* buffer are sorted
depending on the value.

If it's nil, sorting is disabled.
If it's the symbol `alphabetical', candidates are sorted by
`minibuffer-sort-alphabetically'.
If it's the symbol `historical', candidates are sorted by
`minibuffer-sort-by-history', which first sorts alphabetically,
and then rearranges the order according to the order of the
candidates in the minibuffer history.
If it's a function, the function is called to sort the candidates.
The sorting function takes a list of completion candidate
strings, which it may modify; it should return a sorted list,
which may be the same.

If the completion-specific metadata provides a
`display-sort-function', that function overrides the value of
this variable."
  :type '(choice (const :tag "No sorting" nil)
                 (const :tag "Alphabetical sorting" alphabetical)
                 (const :tag "Historical sorting" historical)
                 (function :tag "Custom function"))
  :version "30.1")

(defun minibuffer-next-completion (&optional n vertical)
  "Move to the next item in its completions window from the minibuffer.
When the optional argument VERTICAL is non-nil, move vertically
to the next item on the next line using `next-line-completion'.
Otherwise, move to the next item horizontally using `next-column-completion'.
When `minibuffer-completion-auto-choose' is non-nil, then also
insert the selected completion candidate to the minibuffer."
  (interactive "p")
  (let ((auto-choose minibuffer-completion-auto-choose))
    (with-minibuffer-completions-window
      (if (or vertical (eq completions-format 'vertical))
          (next-line-completion (or n 1))
        (next-column-completion (or n 1)))
      (when auto-choose
        (let ((completion-auto-deselect nil))
          (choose-completion nil t t))))))

(defun minibuffer-previous-completion (&optional n)
  "Move to the previous item in its completions window from the minibuffer.
When `minibuffer-completion-auto-choose' is non-nil, then also
insert the selected completion candidate to the minibuffer."
  (interactive "p")
  (minibuffer-next-completion (- (or n 1))))

(defun minibuffer-choose-completion (&optional no-exit no-quit)
  "Run `choose-completion' from the minibuffer in its completions window.
With prefix argument NO-EXIT, insert the completion candidate at point to
the minibuffer, but don't exit the minibuffer.  When the prefix argument
is not provided, then whether to exit the minibuffer depends on the value
of `completion-no-auto-exit'.
If NO-QUIT is non-nil, insert the completion candidate at point to the
minibuffer, but don't quit the completions window."
  (interactive "P")
  (with-minibuffer-completions-window
    (choose-completion nil no-exit no-quit)))

(defun minibuffer-complete-history ()
  "Complete as far as possible using the minibuffer history.
Like `minibuffer-complete' but completes using the history of minibuffer
inputs for the prompting command, instead of the default completion table."
  (interactive)
  (let* ((history (symbol-value minibuffer-history-variable))
         (completions
          (if (listp history)
              ;; Support e.g. `C-x ESC ESC TAB' as
              ;; a replacement of `list-command-history'
              (mapcar (lambda (h)
                        (if (stringp h) h (format "%S" h)))
                      history)
            (user-error "No history available"))))
    ;; FIXME: Can we make it work for CRM?
    (let ((completion-in-region-mode-predicate
           (lambda () (minibuffer--completions-visible))))
      (completion-in-region
       (minibuffer--completion-prompt-end) (point-max)
       (completion-table-with-metadata
        completions '((display-sort-function . identity)
                      (cycle-sort-function . identity)))))))

(defun minibuffer-complete-defaults ()
  "Complete as far as possible using the minibuffer defaults.
Like `minibuffer-complete' but completes using the default items
provided by the prompting command, instead of the completion table."
  (interactive)
  (when (and (not minibuffer-default-add-done)
             (functionp minibuffer-default-add-function))
    (setq minibuffer-default-add-done t
          minibuffer-default (funcall minibuffer-default-add-function)))
  (let ((completions (ensure-list minibuffer-default))
        (completion-in-region-mode-predicate
         (lambda () (minibuffer--completions-visible))))
    (completion-in-region
     (minibuffer--completion-prompt-end) (point-max)
     (completion-table-with-metadata
      completions '((display-sort-function . identity)
                    (cycle-sort-function . identity))))))

(defun minibuffer-next-line-completion (&optional n)
  "Move to the next completion line from the minibuffer.
This means to move to the completion candidate on the next line
in the *Completions* buffer while point stays in the minibuffer.
When `minibuffer-completion-auto-choose' is non-nil, then also
insert the selected completion candidate to the minibuffer."
  (interactive "p")
  (minibuffer-next-completion (or n 1) t))

(defun minibuffer-previous-line-completion (&optional n)
  "Move to the previous completion line from the minibuffer.
This means to move to the completion candidate on the previous line
in the *Completions* buffer while point stays in the minibuffer.
When `minibuffer-completion-auto-choose' is non-nil, then also
insert the selected completion candidate to the minibuffer."
  (interactive "p")
  (minibuffer-next-completion (- (or n 1)) t))

;;; From simple.el

(defvar choose-completion-deselect-if-after nil
  "If non-nil, don't choose a completion candidate if point is right after it.

This makes `completions--deselect' effective.")

(defun choose-completion-guess-base-position (string)
  (save-excursion
    (let ((opoint (point))
          len)
      ;; Try moving back by the length of the string.
      (goto-char (max (- (point) (length string))
                      (minibuffer-prompt-end)))
      ;; See how far back we were actually able to move.  That is the
      ;; upper bound on how much we can match and delete.
      (setq len (- opoint (point)))
      (if completion-ignore-case
          (setq string (downcase string)))
      (while (and (> len 0)
                  (let ((tail (buffer-substring (point) opoint)))
                    (if completion-ignore-case
                        (setq tail (downcase tail)))
                    (not (string= tail (substring string 0 len)))))
        (setq len (1- len))
        (forward-char 1))
      (point))))

;;; From minibuffer.el

(defun completion--complete-and-exit (beg end
                                          exit-function completion-function)
  "Exit from `require-match' minibuffer.
COMPLETION-FUNCTION is called if the current buffer's content does not
appear to be a match."
  (cond
   ;; Allow user to specify null string
   ((= beg end) (funcall exit-function))
   ;; The CONFIRM argument is a predicate.
   ((functionp minibuffer-completion-confirm)
    (if (funcall minibuffer-completion-confirm
                 (buffer-substring beg end))
        (funcall exit-function)
      (unless completion-fail-discreetly
	(ding)
	(completion--message "No match"))))
   ;; See if we have a completion from the table.
   ((test-completion (buffer-substring beg end)
                     minibuffer-completion-table
                     minibuffer-completion-predicate)
    ;; FIXME: completion-ignore-case has various slightly
    ;; incompatible meanings.  E.g. it can reflect whether the user
    ;; wants completion to pay attention to case, or whether the
    ;; string will be used in a context where case is significant.
    ;; E.g. usually try-completion should obey the first, whereas
    ;; test-completion should obey the second.
    (when completion-ignore-case
      ;; Fixup case of the field, if necessary.
      (let* ((string (buffer-substring beg end))
             (compl (try-completion
                     string
                     minibuffer-completion-table
                     minibuffer-completion-predicate)))
        (when (and (stringp compl) (not (equal string compl))
                   ;; If it weren't for this piece of paranoia, I'd replace
                   ;; the whole thing with a call to do-completion.
                   ;; This is important, e.g. when the current minibuffer's
                   ;; content is a directory which only contains a single
                   ;; file, so `try-completion' actually completes to
                   ;; that file.
                   (= (length string) (length compl)))
          (completion--replace beg end compl))))
    (funcall exit-function))
   ;; The user is permitted to exit with an input that's rejected
   ;; by test-completion, after confirming her choice.
   ((memq minibuffer-completion-confirm '(confirm confirm-after-completion))
    (if (or (eq last-command this-command)
            ;; For `confirm-after-completion' we only ask for confirmation
            ;; if trying to exit immediately after typing TAB (this
            ;; catches most minibuffer typos).
            (and (eq minibuffer-completion-confirm 'confirm-after-completion)
                 (not (memq last-command minibuffer-confirm-exit-commands))))
        (funcall exit-function)
      (minibuffer-message "Confirm")
      nil))

   (t
    ;; Call do-completion, but ignore errors.
    (funcall completion-function))))

(defun completion--insert-strings (strings &optional group-fun)
  "Insert a list of STRINGS into the current buffer.
The candidate strings are inserted into the buffer depending on the
completions format as specified by the variable `completions-format'.
Runs of equal candidate strings are eliminated.  GROUP-FUN is a
`group-function' used for grouping the completion candidates."
  (when (consp strings)
    (let* ((length (apply #'max
			  (mapcar (lambda (s)
				    (if (consp s)
				        (apply #'+ (mapcar #'string-width s))
				      (string-width s)))
				  strings)))
	   (window (get-buffer-window (current-buffer) 0))
	   (wwidth (if window (1- (window-width window)) 79))
	   (columns (min
		     ;; At least 2 spaces between columns.
		     (max 1 (/ wwidth (+ 2 length)))
		     ;; Don't allocate more columns than we can fill.
		     ;; Windows can't show less than 3 lines anyway.
		     (max 1 (/ (length strings) 2))))
	   (colwidth (/ wwidth columns))
	   (lines (or completions-max-height
                      (frame-height (window-frame window)))))
      (unless (or tab-stop-list (null completion-tab-width)
                  (zerop (mod colwidth completion-tab-width)))
        ;; Align to tab positions for the case
        ;; when the caller uses tabs inside prefix.
        (setq colwidth (- colwidth (mod colwidth completion-tab-width))))
      (let ((completions-continuation
             (catch 'completions-truncated
               (funcall (intern (format "completion--insert-%s"
                                        completions-format))
                        strings group-fun length wwidth colwidth columns lines)
               nil)))
        (when completions-continuation
          ;; If there's a bug which causes us to not insert the remaining
          ;; completions automatically, the user can at least press this button.
          (setq-local completions--lazy-insert-button
                      (insert-button
                       "[Completions truncated, click here to insert the rest.]"
                       'action #'completion--lazy-insert-strings))
          (button-put completions--lazy-insert-button
                      'completions-continuation completions-continuation))))))

(defun completion--lazy-insert-strings (&optional button)
  (setq button (or button completions--lazy-insert-button))
  (when button
    (let ((completion-lazy-hilit t)
          (standard-output (current-buffer))
          (inhibit-read-only t)
          (completions-continuation
           (button-get button 'completions-continuation)))
      (save-excursion
        (goto-char (button-start button))
        (delete-region (point) (button-end button))
        (setq-local completions--lazy-insert-button nil)
        (funcall completions-continuation)))))

;;; From simple.el

(defun completion-list-candidate-at-point (&optional pt)
  "Candidate string and bounds at PT in completions buffer.
The return value has the format (STR BEG END).
The optional argument PT defaults to (point)."
  (setq pt (or pt (point)))
  (when (cond
         ((and (/= pt (point-max))
               (get-text-property pt 'completion--string))
          (incf pt))
         ((and (/= pt (point-min))
               (get-text-property (1- pt) 'completion--string))))
    (setq pt (or (previous-single-property-change pt 'completion--string) pt))
    (list (get-text-property pt 'completion--string) pt
          (or (next-single-property-change pt 'completion--string)
              (point-max)))))

(defun completion--move-to-candidate-end ()
  "If in a completion candidate, move point to its end.
More precisely, point moves the the position immediately after the last
character of the completion candidate."
  (when (get-text-property (point) 'mouse-face)
    (goto-char (or (next-single-property-change (point) 'mouse-face)
                   (point-max)))))

(defun completion--move-to-candidate-start ()
  "If in a completion candidate, move point to its start."
  (when (and (get-text-property (point) 'mouse-face)
             (not (bobp))
             (get-text-property (1- (point)) 'mouse-face))
    (goto-char (previous-single-property-change (point) 'mouse-face))))

;;; From minibuffer.el

(defun completions--after-change (_start _end _old-len)
  "Update displayed *Completions* buffer after change in buffer contents."
  (if (not (or (minibufferp nil t) completion-in-region-mode))
      (remove-hook 'after-change-functions #'completions--after-change t)
    (when-let* ((window (get-buffer-window "*Completions*" 'visible)))
      (when completion-auto-deselect
        (with-selected-window window
          (completions--deselect))))
    (when (or completion-in-region-mode
              (completions--should-show-p
               (completion--field-metadata (minibuffer-prompt-end))))
      (completions--start-background-update))))

;;; From simple.el

(defun first-completion ()
  "Move to the first item in the completions buffer."
  (interactive)
  (goto-char (point-min))
  (if (get-text-property (point) 'mouse-face)
      (unless (get-text-property (point) 'first-completion)
        (let ((inhibit-read-only t))
          (add-text-properties (point) (min (1+ (point)) (point-max))
                               '(first-completion t))))
    (when-let* ((pos (next-single-property-change (point) 'mouse-face)))
      (goto-char pos))))

(defun last-completion ()
  "Move to the last item in the completions buffer."
  (interactive)
  ;; Move to the last item in horizontal or one-column format.
  (goto-char (previous-single-property-change
              (point-max) 'mouse-face nil (point-min)))
  ;; Move to the start of the item.
  (unless (get-text-property (point) 'mouse-face)
    (when-let* ((pos (previous-single-property-change (point) 'mouse-face)))
      (goto-char pos)))
  ;; In vertical format the last item is in the last column even if its
  ;; line number is less than that of the last item in earlier columns.
  (when (eq completions-format 'vertical)
    (let ((pt (point))
          (col (current-column))
          (last-col (progn
                      (first-completion)
                      (goto-char (pos-eol))
                      ;; Go to the beginning of the candidate.  We loop
                      ;; to move past any completion annotations.
                      (while (not (get-text-property (point) 'mouse-face))
                        (goto-char
                         (previous-single-property-change (point) 'mouse-face)))
                      (current-column))))
      (if (zerop last-col)
          ;; If there is only one column of completions, the last
          ;; completion in vertical format is the same as in horizontal
          ;; format, so go there now.
          (goto-char pt)
        ;; Otherwise, we set `pt' to the beginning of first item in last
        ;; column here because if the last column contains only one
        ;; item, `pt' will not be set below.)
        (setq pt (point))
        ;; If all columns contain the same number of items, `col' (which
        ;; specifies the column of the last item in horizontal format)
        ;; equals `last-col', so the test must be with `>=', not `>'.
        (when (>= last-col col)
          (while (= (current-column) last-col)
            (forward-line)
            (unless (eobp)
              (goto-char (pos-eol))
              (move-to-column last-col)
              (when (= (current-column) last-col)
                (setq pt (point))))))
        (goto-char pt)))))

;;; From minibuffer.el

(defun minibuffer--completion-prompt-end ()
  (let ((end (minibuffer-prompt-end)))
    (if (< (point) end)
        (user-error "Can't complete in prompt")
      end)))

;;; From simple.el

(defun next-column-completion (n)
  "Move to the item in the next column of the completions buffer.
With prefix argument N, move N columns (negative N means move
backward).

Also see the `completion-auto-wrap' variable."
  (interactive "p")
  (let ((tabcommand (member (this-command-keys) '("\t" [backtab])))
        (one-col (save-excursion
                   (first-completion)
                   (completion--move-to-candidate-end)
                   (eolp)))
        pos line last first)
    (catch 'bound
      (when (and (bobp)
                 (> n 0)
                 (get-text-property (point) 'mouse-face)
                 (not (get-text-property (point) 'first-completion)))
        (let ((inhibit-read-only t))
          (add-text-properties (point) (1+ (point)) '(first-completion t)))
        (setq n (1- n)))

      (while (> n 0)
        (setq pos (point) line (line-number-at-pos)
              last (if one-col
                       (save-excursion (and (forward-line) (eobp)))
                     (save-excursion (completion--move-to-candidate-end) (eolp))))
        ;; If in a completion, move to the end of it.
        (when (get-text-property pos 'mouse-face)
          (setq pos (next-single-property-change pos 'mouse-face)))
        (when pos (setq pos (next-single-property-change pos 'mouse-face)))
        (if (and pos
                 (if last
                     (not (eq completions-format 'vertical))
                   t))
            ;; Move to the start of next one.
            (goto-char pos)
          ;; If at the last completion option, wrap or skip
          ;; to the minibuffer, if requested.
          (when (and completion-auto-wrap
                     (or one-col
                         (not (eq completions-format 'vertical))))
            (if (and (eq completion-auto-select t) tabcommand
                     (minibufferp completion-reference-buffer))
                (progn
                  (completions--clear-selection)
                  (throw 'bound nil))
              (first-completion))))
        (when (and (eq completions-format 'vertical)
                   (or last
                       (= (point) (save-excursion (first-completion) (point)))))
          (if (> (line-number-at-pos) line)
              (forward-line -1)
            (when completion-auto-wrap
              (goto-char (pos-bol))
              (completion--move-to-candidate-start))))
        (setq n (1- n)))

      (while (< n 0)
        (setq pos (point) line (line-number-at-pos)
              first (if one-col
                        (save-excursion
                          (forward-line -1)
                          (not (get-text-property (point) 'mouse-face)))
                      (save-excursion (completion--move-to-candidate-start)
                                      (bolp))))
        ;; If in a completion, move to the start of it.
        (when (and (get-text-property pos 'mouse-face)
                   (not (bobp))
                   (get-text-property (1- pos) 'mouse-face))
          (setq pos (previous-single-property-change pos 'mouse-face)))
        (when pos (setq pos (previous-single-property-change pos 'mouse-face)))
        (if (and pos
                 (not (and completion-auto-wrap
                           (eq completions-format 'vertical)
                           (not one-col)
                           (bolp)))
                 (if first
                     (not (eq completions-format 'vertical))
                   t))
            (progn
              (goto-char pos)
              ;; Move to the start of that one.
              (unless (get-text-property (point) 'mouse-face)
                (goto-char (previous-single-property-change
                            (point) 'mouse-face nil (point-min)))))
          ;; If at the first completion option, wrap or skip
          ;; to the minibuffer, if requested.
          (when completion-auto-wrap
            (cond ((and (eq completions-format 'vertical)
                        (not one-col)
                        (or first (not pos)))
                   (when (> line (line-number-at-pos))
                     (forward-line))
                   (goto-char (1- (pos-eol)))
                   (completion--move-to-candidate-start))
                  ((and (eq completion-auto-select t) tabcommand
                        (minibufferp completion-reference-buffer))
                   (completions--clear-selection)
                   (throw 'bound nil))
                  (t
                   (last-completion)))))
        (setq n (1+ n))))

    (when (/= 0 n)
      (switch-to-minibuffer))))

(defun previous-column-completion (n)
  "Move to the item in the previous column of the completions buffer.
With prefix argument N, move back N columns (negative N means move
forward).

Also see the `completion-auto-wrap' variable."
  (interactive "p")
  (next-column-completion (- n)))

(defun switch-to-minibuffer ()
  "Select the minibuffer window."
  (interactive)
  (when (active-minibuffer-window)
    (select-window (active-minibuffer-window))))

;;; From minibuffer.el

(defun completions--deselect ()
  "If point is in a completion candidate, move to just after the end of it.

The candidate will still be chosen by `choose-completion' unless
`choose-completion-deselect-if-after' is non-nil."
  (when (get-text-property (point) 'completion--string)
    (goto-char (or (next-single-property-change (point) 'completion--string)
                   (point-max)))))

(defun completions--start-background-update (&optional force-eager-update)
  "Maybe update the *Completions* buffer when the user is next idle.

Whether we update the buffer is based on `completion-eager-display' and
`completion-eager-update', and the completion table properties
`eager-display' and `eager-update'.

If FORCE-EAGER-UPDATE is non-nil, we only check eager-display."
  (when (and force-eager-update completions--background-update-timer)
    (cancel-timer completions--background-update-timer)
    (setq completions--background-update-timer nil))
  (unless completions--background-update-timer
    (setq completions--background-update-timer
          (run-with-idle-timer
           0 nil #'completions--background-update
           force-eager-update (current-buffer)))))

(defun completions--background-update (force-eager-update buffer)
  "Try to update *Completions* without blocking input.

This function uses `while-no-input' and sets `non-essential' to t
so that the update is less likely to interfere with user typing."
  (setq completions--background-update-timer nil)
  (when (and
         (eq buffer (current-buffer))
         (while-no-input
           (let ((non-essential t))
             (redisplay)
             (cond
              (completion-in-region-mode (completion-help-at-point t))
              ((completions--should-show-p
                (completion--field-metadata (minibuffer-prompt-end))
                force-eager-update)
               (minibuffer-completion-help))))
           nil))
    ;; If we got interrupted, try again the next time the user is idle.
    (completions--start-background-update force-eager-update)))


(provide 'completion-list)
