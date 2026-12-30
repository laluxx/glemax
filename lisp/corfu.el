;;; corfu.el --- Completion in a popup at point  -*- lexical-binding: t; -*-

;; What corfu.el of Daniel Mendler does, with its options and commands, so that
;; one's configuration keeps working, but made for this editor: the popup is
;; drawn by the renderer over the text (popup.c) instead of being a frame with a
;; buffer; ranking thousands of names happens natively (candidates.c); and
;; automatic completion, documentation, history, quick keys and icons are here
;; instead of in extensions.

(defgroup corfu nil "COmpletion in Region FUnction." :group 'completion)

;;; Options

(defcustom corfu-count 10
  "Maximal number of candidates to show." :type 'natnum)

(defcustom corfu-scroll-margin 2
  "Number of lines at the top and bottom when scrolling.
The value should lie between 0 and corfu-count/2." :type 'natnum)

(defcustom corfu-min-width 15
  "Popup minimum width in characters." :type 'natnum)

(defcustom corfu-max-width 100
  "Popup maximum width in characters." :type 'natnum)

(defcustom corfu-cycle nil
  "Enable cycling for `corfu-next' and `corfu-previous'." :type 'boolean)

(defcustom corfu-on-exact-match nil
  "Configure how a single exact match should be handled.
- nil: No special handling, continue completion.
- insert: Insert candidate, quit and call the `:exit-function'.
- quit: Quit completion without further action.
- show: Initiate completion even for a single match only."
  :type '(choice (const insert) (const show) (const quit) (const nil)))

(defcustom corfu-continue-commands
  '( ignore universal-argument universal-argument-more
     digit-argument mwheel-scroll
     "\\`corfu-" "\\`scroll-other-window")
  "Continue completion after executing these commands.
The list can contain either command symbols or regular expressions."
  :type '(repeat (choice regexp symbol)))

(defcustom corfu-preview-current 'insert
  "Preview the currently selected candidate in the text.
If the variable has the value `insert', the candidate is automatically
inserted on further input."
  :type '(choice boolean (const insert)))

(defcustom corfu-preselect 'valid
  "Configure if the prompt or first candidate is preselected.
- prompt: Always select the prompt.
- first: Always select the first candidate.
- valid: Only select the prompt if valid and not equal to the first candidate.
- directory: Like first, but select the prompt if it is a directory."
  :type '(choice (const prompt) (const valid) (const first) (const directory)))

(defcustom corfu-separator ?\s
  "Component separator character.
The character used for separating components in the input.  The presence
of this separator character will inhibit quitting at completion
boundaries, so that any further characters can be entered.  To enter the
first separator character, call `corfu-insert-separator' (bound to M-SPC
by default).  Useful for multi-component completion styles such as
Orderless."
  :type 'character)

(defcustom corfu-quit-at-boundary 'separator
  "Automatically quit at completion boundary.
nil: Never quit at completion boundary.
t: Always quit at completion boundary.
separator: Quit at boundary if no `corfu-separator' has been inserted."
  :type '(choice boolean (const separator)))

(defcustom corfu-quit-no-match 'separator
  "Automatically quit if no matching candidate is found.
When staying alive even if there is no match a warning message is
shown in the popup.
nil: Stay alive even if there is no match.
t: Quit if there is no match.
separator: Only stay alive if there is no match and
`corfu-separator' has been inserted."
  :type '(choice boolean (const separator)))

(defcustom corfu-left-margin-width 0.5
  "Width of the left margin in units of the character width." :type 'float)

(defcustom corfu-right-margin-width 0.5
  "Width of the right margin in units of the character width." :type 'float)

(defcustom corfu-bar-width 0.25
  "Width of the bar in units of the character width." :type 'float)

(defcustom corfu-border-width 1
  "Width of the border in pixels." :type 'natnum)

(defcustom corfu-corner-radius 6
  "Radius of the corners of the popup in pixels; 0 makes them square."
  :type 'natnum)

(defcustom corfu-shadow t
  "Whether the popup casts a shadow." :type 'boolean)

(defcustom corfu-animate t
  "Whether the popup fades in and the highlight glides between candidates."
  :type 'boolean)

(defcustom corfu-margin-formatters nil
  "Registry for margin formatter functions.
Each function of the list is called with the completion metadata as
argument until an appropriate formatter is found.  The function should
return a formatter function, which takes the candidate string and must
return a string, possibly an icon.  The popup measures the strings, so
that they can have any width."
  :type 'hook)

(defcustom corfu-sort-function #'corfu-sort-length-alpha
  "Default sorting function.
This function is used if the completion table does not specify a
`display-sort-function'."
  :type '(choice (const :tag "No sorting" nil)
                 (const :tag "By length and alpha" corfu-sort-length-alpha)
                 (function :tag "Custom function")))

(defcustom corfu-sort-override-function nil
  "Override sort function which overrides the `display-sort-function'.
This function is used even if a completion table specifies its
own sort function."
  :type '(choice (const nil) function))

(defcustom corfu-auto nil
  "Show the popup while typing, without a key for it.
See also `corfu-auto-delay', `corfu-auto-prefix', `corfu-auto-trigger' and
`corfu-auto-commands'."
  :type 'boolean)

(defcustom corfu-auto-trigger ""
  "Characters which trigger auto completion.
If a trigger character is detected `corfu-auto-prefix' is ignored."
  :type 'string)

(defcustom corfu-auto-prefix 3
  "Minimum length of prefix for auto completion.
The completion backend can override this with :company-prefix-length."
  :type 'natnum)

(defcustom corfu-auto-delay 0.2
  "Delay for auto completion, in seconds." :type 'float)

(defcustom corfu-auto-commands
  '("self-insert-command\\'" "delete-backward-char\\'" "\\`backward-delete-char"
    c-electric-colon c-electric-lt-gt c-electric-slash c-scope-operator)
  "Commands which initiate auto completion.
The list can contain either command symbols or regular expressions."
  :type '(repeat (choice regexp symbol)))

(defcustom corfu-popupinfo-delay '(2.0 . 0.5)
  "Show what is known of the candidate after that number of seconds.
The value can be a pair of two floats to specify initial and
subsequent delay.  If it is nil, the popup can be requested
via `corfu-popupinfo-toggle', `corfu-popupinfo-documentation' and
`corfu-popupinfo-location'."
  :type '(choice (const :tag "Never" nil) (number :tag "Delay in seconds")
                 (cons :tag "Two Delays" (choice (const nil) number)
                       (choice (const nil) number))))

(defcustom corfu-popupinfo-hide nil
  "Hide the popup during the transition between candidates." :type 'boolean)

(defcustom corfu-popupinfo-margin-width 1
  "Margin at the left and right side of the popup." :type 'natnum)

(defcustom corfu-popupinfo-max-width 80
  "The maximum width of the info popup in characters." :type 'natnum)

(defcustom corfu-popupinfo-min-width 30
  "The minimum width of the info popup in characters." :type 'natnum)

(defcustom corfu-popupinfo-max-height 10
  "The maximum height of the info popup in characters." :type 'natnum)

(defcustom corfu-popupinfo-min-height 1
  "The minimum height of the info popup in characters." :type 'natnum)

(defcustom corfu-popupinfo-resize t
  "Resize the info popup automatically if non-nil." :type 'boolean)

(defcustom corfu-popupinfo-direction '(right left vertical)
  "Preferred directions for the popup in order."
  :type '(repeat (choice (const left) (const right) (const vertical))))

(defcustom corfu-echo-delay '(2.0 . 1.0)
  "Show the signature of the candidate in the echo area after that delay.
The value can be a pair of two floats to specify initial and subsequent
delay.  Only with `corfu-echo-mode'."
  :type '(choice (const :tag "Never" nil) (number :tag "Delay in seconds")
                 (cons number number)))

(defcustom corfu-indexed-start 0
  "Start of the indexing that `corfu-indexed-mode' shows." :type 'natnum)

(defcustom corfu-quick1 "asdfgh" "First level quick keys." :type 'string)
(defcustom corfu-quick2 "jkluionm" "Second level quick keys." :type 'string)

(defcustom corfu-history-duplicate 10
  "History position shift for duplicate history elements.
The more often a duplicate element occurs in the history, the earlier it
appears in the completion list.  The shift decays exponentially with
`corfu-history-decay'."
  :type 'number)

(defcustom corfu-history-decay 10
  "Exponential decay for the position shift of duplicate elements.
The shift will decay away after `corfu-history-duplicate' times
`corfu-history-decay' history elements."
  :type 'number)

(defcustom global-corfu-minibuffer t
  "Corfu should be enabled in the minibuffer by `global-corfu-mode'.
The variable can either be t, nil or a custom predicate function.  If
the variable is set to t, Corfu is only enabled if the minibuffer has
local `completion-at-point-functions'."
  :type '(choice (const t) (const nil) function))

;;; Faces

(defface corfu-default
  '((((background dark)) :background "#191a1b")
    (t :background "#f0f0f0"))
  "The background color used for the popup.")

(defface corfu-current
  '((((background dark)) :background "#00415e" :foreground "white" :extend t)
    (t :background "#c0efff" :foreground "black" :extend t))
  "Face used to highlight the currently selected candidate.")

(defface corfu-bar
  '((((background dark)) :background "#a8a8a8")
    (t :background "#505050"))
  "The background color is used for the scrollbar indicator.")

(defface corfu-border
  '((((background dark)) :background "#323232")
    (t :background "#d7d7d7"))
  "The background color used for the thin border.")

(defface corfu-annotations '((t :inherit completions-annotations))
  "Face used for annotations.")

(defface corfu-deprecated '((t :inherit shadow :strike-through t))
  "Face used for deprecated candidates.")

(defface corfu-popupinfo '((t :inherit corfu-default))
  "Face used for the info popup.")

(defface corfu-echo '((t :inherit completions-annotations))
  "Face used for the echo area.")

(defface corfu-indexed '((t :inherit font-lock-comment-face))
  "Face used for the candidate index prefix.")

(defface corfu-quick1
  '((((background dark)) :background "#0050af" :foreground "white" :weight bold)
    (t :background "#7feaff" :foreground "black" :weight bold))
  "Face used for the first quick key.")

(defface corfu-quick2
  '((((background dark)) :background "#7f1f7f" :foreground "white" :weight bold)
    (t :background "#ffaaff" :foreground "black" :weight bold))
  "Face used for the second quick key.")

;;; Keys

(defvar-keymap corfu-mode-map :doc "Keymap used when `corfu-mode' is active.")

(defvar-keymap corfu-map
  :doc "Keymap used when popup is shown."
  "<remap> <move-beginning-of-line>" #'corfu-prompt-beginning
  "<remap> <move-end-of-line>" #'corfu-prompt-end
  "<remap> <beginning-of-buffer>" #'corfu-first
  "<remap> <end-of-buffer>" #'corfu-last
  "<remap> <scroll-down-command>" #'corfu-scroll-down
  "<remap> <scroll-up-command>" #'corfu-scroll-up
  "<remap> <next-line>" #'corfu-next
  "<remap> <previous-line>" #'corfu-previous
  "<remap> <completion-at-point>" #'corfu-complete
  "<remap> <keyboard-escape-quit>" #'corfu-reset
  "<remap> <scroll-other-window>" #'corfu-popupinfo-scroll-up
  "<remap> <scroll-other-window-down>" #'corfu-popupinfo-scroll-down
  "<remap> <end-of-buffer-other-window>" #'corfu-popupinfo-end
  "<remap> <beginning-of-buffer-other-window>" #'corfu-popupinfo-beginning
  "<down>" #'corfu-next
  "<up>" #'corfu-previous
  "M-n" #'corfu-next
  "M-p" #'corfu-previous
  "C-g" #'corfu-quit
  "RET" #'corfu-insert
  "TAB" #'corfu-complete
  "M-TAB" #'corfu-expand
  "M-g" #'corfu-info-location
  "M-h" #'corfu-info-documentation
  "M-t" #'corfu-popupinfo-toggle
  "M-SPC" #'corfu-insert-separator)

;;; State

(defvar corfu--candidates nil "List of candidates.")
(defvar corfu--metadata nil "Completion metadata.")
(defvar corfu--base "" "Base string, which is concatenated with the candidate.")
(defvar corfu--total 0 "Length of the candidate list `corfu--candidates'.")
(defvar corfu--hilit #'identity "Lazy candidate highlighting function.")
(defvar corfu--index -1
  "Index of current candidate or negative for prompt selection.")
(defvar corfu--preselect -1
  "Index of preselected candidate, negative for prompt selection.")
(defvar corfu--scroll 0 "Scroll position.")
(defvar corfu--input nil "Cons of last prompt contents and point.")
(defvar corfu--preview-ov nil "Current candidate overlay.")
(defvar corfu--change-group nil "Undo change group.")
(defvar corfu--width 0
  "Popup width of current completion to reduce width fluctuations.")
(defvar corfu--buffer nil "The buffer with the text that is being completed.")
(defvar corfu--quick nil "Function that returns the quick keys of a row, or nil.")

(defvar corfu-history nil
  "History of Corfu candidates.")
(defvar corfu-history--hash nil "Hash table of Corfu candidates.")

(defun corfu--reset-state ()
  "Forget all of the completion that ended."
  (setq corfu--candidates nil corfu--metadata nil corfu--base "" corfu--total 0
        corfu--hilit #'identity corfu--index -1 corfu--preselect -1
        corfu--scroll 0 corfu--input nil corfu--preview-ov nil
        corfu--change-group nil corfu--width 0 corfu--buffer nil
        corfu--quick nil))

(defun corfu--set-state (state)
  "Take over STATE, as `corfu--compute' returns it."
  (dolist (each state) (set (car each) (cdr each))))

;;; Candidates

(defun corfu--replace (beg end str)
  "Replace range between BEG and END with STR."
  (unless (equal str (buffer-substring-no-properties beg end))
    (completion--replace beg end str)))

(defun corfu--try-completion (str table pred pt &optional md)
  "Complete STR given TABLE, predicate PRED, point PT and optional metadata MD."
  (completion-try-completion
   str table pred pt (or md (completion-metadata (substring str 0 pt) table pred))))

(defun corfu-sort-length-alpha (list)
  "Sort LIST by length and alphabetically."
  (candidates-rank list "" nil t))

(defun corfu--rank (field all completing-file)
  "Sort ALL, the completions of FIELD; COMPLETING-FILE if they are files.
What FIELD starts goes first."
  (let* ((sort (or corfu-sort-override-function
                   (corfu--metadata-get 'display-sort-function)
                   corfu-sort-function))
         (native (eq sort #'corfu-sort-length-alpha))
         (ranked (candidates-rank
                  (if (or native (null sort)) all (funcall sort all))
                  (replace-regexp-in-string
                   (regexp-quote (char-to-string corfu-separator)) " " field t t)
                  (and native
                       (append (and corfu-history-mode (list (corfu-history--table)))
                               (and capf--near
                                    (eq (corfu--metadata-get 'category) 'symbol)
                                    (list capf--near))))
                  native)))
    (if (and completing-file (not (equal field ""))
             (not (string-suffix-p "/" field))
             (member (concat field "/") ranked))
        (cons (concat field "/") (delete (concat field "/") ranked))
      ranked)))

(defun corfu--compute (input table pred)
  "Compute state from INPUT, TABLE and PRED."
  (let* ((str (car input)) (pt (cdr input))
         (before (substring str 0 pt)) (after (substring str pt))
         (metadata (completion-metadata before table pred))
         (bounds (condition-case nil
                     (completion-boundaries before table pred after)
                   (error (cons 0 (length after)))))
         (field (substring str (car bounds) (+ pt (cdr bounds))))
         (completing-file nil) (hilit nil) (all nil) (base 0) (pre 0))
    (setq corfu--metadata metadata)
    (setq completing-file (eq (corfu--metadata-get 'category) 'file))
    (dlet ((completion-lazy-hilit t) (completion-lazy-hilit-fn nil))
      (setq all (completion-all-completions str table pred pt metadata))
      (setq hilit completion-lazy-hilit-fn))
    (setq base (or (and (consp all) (cdr (last all))) 0))
    ;; Without the number at the end.
    (setq all (corfu--rank field all completing-file))
    (when completing-file
      (let ((exact (and (not (equal field "")) (member field all))))
        (setq all (completion-pcm--filename-try-filter all))
        (when (and exact (not (member field all)))
          (setq all (cons field all)))))
    (setq corfu--base (substring str 0 base))
    (setq pre (if (or (eq corfu-preselect 'prompt) (not all)
                      (and completing-file (eq corfu-preselect 'directory)
                           (= (length corfu--base) (length str))
                           (test-completion str table pred))
                      (and (eq corfu-preselect 'valid)
                           (not (equal field (car all)))
                           (not (and completing-file
                                     (equal (concat field "/") (car all))))
                           (test-completion str table pred)))
                  -1 0))
    (list (cons 'corfu--input input)
          (cons 'corfu--base corfu--base)
          (cons 'corfu--metadata metadata)
          (cons 'corfu--index
                (or (and (>= corfu--index 0) (/= corfu--index corfu--preselect)
                         (seq-position all (nth corfu--index corfu--candidates)))
                    pre))
          (cons 'corfu--candidates all)
          (cons 'corfu--total (length all))
          (cons 'corfu--hilit (or hilit #'identity))
          (cons 'corfu--preselect pre))))

(defun corfu--update ()
  "Compute the candidates again if the text changed; return the input."
  (let* ((data completion-in-region--data) (beg (nth 0 data))
         (input (cons (buffer-substring-no-properties beg (nth 1 data))
                      (- (point) beg))))
    (unless (equal corfu--input input)
      (corfu--set-state (corfu--compute input (nth 2 data) (nth 3 data))))
    input))

(defun corfu--match-symbol-p (pattern sym)
  "Return non-nil if SYM is matching an element of the PATTERN list."
  (and sym (symbolp sym)
       (let ((case-fold-search nil) (name (symbol-name sym)))
         (seq-some (lambda (x) (if (symbolp x) (eq sym x) (string-match-p x name)))
                   pattern))))

(defun corfu--metadata-get (prop)
  "Return PROP from completion metadata."
  (dlet ((completion-extra-properties
          (or (nth 4 completion-in-region--data) completion-extra-properties)))
    (completion-metadata-get corfu--metadata prop)))

(defun corfu--property (name)
  "Return the function that the completion source gives as NAME.
It is there as a keyword like :company-kind, or as metadata."
  (or (plist-get (nth 4 completion-in-region--data)
                 (intern (concat ":" (symbol-name name))))
      (corfu--metadata-get name)))

(defun corfu--candidate ()
  "Return the selected candidate, or nil."
  (and (>= corfu--index 0) (nth corfu--index corfu--candidates)))

;;; What is shown

(defun corfu--affixate (cands)
  "Return a list (CANDIDATE PREFIX SUFFIX) for each of CANDS."
  (let ((aff (corfu--property 'affixation-function))
        (ann (corfu--property 'annotation-function)))
    (cond (aff (funcall aff cands))
          (ann (mapcar (lambda (cand) (list cand "" (or (funcall ann cand) "")))
                       cands))
          (t (mapcar (lambda (cand) (list cand "" "")) cands)))))

(defun corfu--one-line (string)
  "Return STRING without line breaks."
  (if (string-search "\n" string)
      (replace-regexp-in-string "[ \t]*\n[ \t]*" " " string)
    string))

(defun corfu--row (affixed row formatter deprecated)
  "Return what the popup shows in ROW for AFFIXED, (CANDIDATE PREFIX SUFFIX).
FORMATTER returns the icon; DEPRECATED says whether to strike it through."
  (let* ((cand (nth 0 affixed))
         (text (funcall corfu--hilit
                        (corfu--one-line
                         (or (get-text-property 0 'completion--unquoted cand)
                             cand))))
         (note (string-trim-left (corfu--one-line (or (nth 2 affixed) ""))))
         (icon (if formatter (funcall formatter cand) (or (nth 1 affixed) "")))
         (keys (and corfu--quick (funcall corfu--quick row))))
    (when (and deprecated (funcall deprecated cand))
      (setq text (copy-sequence text))
      (add-face-text-property 0 (length text) 'corfu-deprecated t text))
    (when corfu-indexed-mode
      (setq icon (concat (propertize (format "%2d " (+ row corfu-indexed-start))
                                     'face 'corfu-indexed)
                         icon)))
    (list (or keys icon) text
          (if (or (string= note "") (get-text-property 0 'face note)) note
            (propertize note 'face 'corfu-annotations)))))

(defun corfu--compute-scroll ()
  "Compute new scroll position."
  (let ((off (max (min corfu-scroll-margin (/ corfu-count 2)) 0))
        (corr (if (= corfu-scroll-margin (/ corfu-count 2))
                  (1- (mod corfu-count 2)) 0)))
    (setq corfu--scroll
          (min (max 0 (- corfu--total corfu-count))
               (max 0 (+ corfu--index off 1 (- corfu-count))
                    (min (- corfu--index off corr) corfu--scroll))))))

(defun corfu--popup-options (at &rest more)
  "Return the options of the popup at the position AT, with MORE first."
  (append more
          (list :at at :min-width corfu-min-width :max-width corfu-max-width
                :margin (/ (+ corfu-left-margin-width corfu-right-margin-width) 2.0)
                :bar-width corfu-bar-width :border-width corfu-border-width
                :radius corfu-corner-radius :shadow corfu-shadow
                :animate corfu-animate
                :face 'corfu-default :current-face 'corfu-current
                :border-face 'corfu-border :bar-face 'corfu-bar)))

(defun corfu--popup-position ()
  "Return the place that the candidates replace the text from."
  (min (point-max) (+ (nth 0 completion-in-region--data) (length corfu--base))))

(defun corfu--candidates-popup ()
  "Show the candidates."
  (corfu--compute-scroll)
  (let* ((cands (seq-take (nthcdr corfu--scroll corfu--candidates) corfu-count))
         (formatter (run-hook-with-args-until-success
                     'corfu-margin-formatters corfu--metadata))
         (deprecated (corfu--property 'company-deprecated))
         (row -1))
    (popup--show "corfu"
                 (mapcar (lambda (affixed)
                           (setq row (1+ row))
                           (corfu--row affixed row formatter deprecated))
                         (corfu--affixate cands))
                 (corfu--popup-options
                  (corfu--popup-position)
                  :current (- corfu--index corfu--scroll)
                  :first corfu--scroll :total corfu--total))))

(defun corfu--preview-current-p ()
  "Return t if the selected candidate is previewed."
  (and corfu-preview-current (>= corfu--index 0) (/= corfu--index corfu--preselect)))

(defun corfu--preview-delete ()
  "Delete the preview overlay."
  (when corfu--preview-ov
    (delete-overlay corfu--preview-ov)
    (setq corfu--preview-ov nil)))

(defun corfu--preview-current (beg end)
  "Show the selected candidate in the text between BEG and END."
  (corfu--preview-delete)
  (when (corfu--preview-current-p)
    (let ((from (+ beg (length corfu--base))))
      (setq corfu--preview-ov (make-overlay from end nil))
      (overlay-put corfu--preview-ov 'priority 1000)
      (overlay-put corfu--preview-ov 'window (selected-window))
      (overlay-put corfu--preview-ov (if (= from end) 'after-string 'display)
                   (substring-no-properties (corfu--candidate))))))

;;; Life of a popup

(defun corfu--range-valid-p ()
  "Check the completion range, return non-nil if valid."
  (let ((beg (nth 0 completion-in-region--data))
        (end (nth 1 completion-in-region--data)) (pt (point)))
    (and beg end
         (eq (current-buffer) (marker-buffer end))
         (eq (current-buffer) (window-buffer))
         (<= beg pt end)
         (save-excursion (goto-char beg) (<= (pos-bol) pt (pos-eol))))))

(defun corfu--separated-p ()
  "Whether the input has a `corfu-separator'."
  (seq-contains-p (or (car corfu--input) "") corfu-separator))

(defun corfu--continue-p ()
  "Check if completion should continue after a command."
  (and (corfu--range-valid-p)
       (or overriding-terminal-local-map
           (corfu--match-symbol-p corfu-continue-commands this-command)
           (let ((beg (nth 0 completion-in-region--data))
                 (end (nth 1 completion-in-region--data)))
             (and (or (equal (or (car corfu--input) "") "") (< beg end))
                  (or (not corfu-quit-at-boundary)
                      (and (eq corfu-quit-at-boundary 'separator)
                           (or (eq this-command #'corfu-insert-separator)
                               (corfu--separated-p)))
                      (funcall completion-in-region-mode--predicate)))))))

(defun corfu--protect (fun)
  "Call FUN; an error ends the completion and is told."
  (condition-case err
      (funcall fun)
    (error (ignore-errors (corfu-quit))
           (message "Corfu detected an error: %s" (error-message-string err))
           nil)))

(defun corfu--post-command ()
  "Refresh Corfu after last command."
  (corfu--protect
   (lambda () (if (corfu--continue-p) (corfu--exhibit) (corfu-quit)))))

(defun corfu--goto (index)
  "Go to candidate with INDEX."
  (setq corfu--index (max corfu--preselect (min index (1- corfu--total)))))

(defun corfu--exit-function (str status cands)
  "Call the `:exit-function' with STR and STATUS.
Lookup STR in CANDS to restore text properties."
  (let ((exit (plist-get completion-extra-properties :exit-function)))
    (when exit (funcall exit (or (car (member str cands)) str) status))))

(defun corfu--done (str status cands)
  "Exit completion and call the exit function with STR and STATUS.
Lookup STR in CANDS to restore text properties."
  (dlet ((completion-extra-properties (nth 4 completion-in-region--data)))
    ;; So that the completion can be undone in a single step.
    (undo-amalgamate-change-group corfu--change-group)
    (corfu-quit)
    (corfu--exit-function str status cands)))

(defun corfu--setup (beg end table pred &optional state)
  "Start completion of the text from BEG to END.
See `completion-in-region' for TABLE and PRED.  STATE is what
`corfu--compute' found already."
  (setq end (if (and (markerp end) (marker-insertion-type end)) end
              (copy-marker end t)))
  (setq completion-in-region--data
        (list (+ 0 beg) end table pred completion-extra-properties))
  (when state (corfu--set-state state))
  (completion-in-region-mode 1)
  (setq corfu--buffer (current-buffer))
  (setq corfu--change-group (prepare-change-group))
  (activate-change-group corfu--change-group)
  (setq minor-mode-overriding-map-alist
        (cons (cons 'completion-in-region-mode corfu-map)
              (assq-delete-all 'completion-in-region-mode
                               minor-mode-overriding-map-alist)))
  (add-hook 'pre-command-hook #'corfu--prepare nil 'local)
  (add-hook 'post-command-hook #'corfu--post-command)
  ;; There are our own checks in `corfu--post-command'.
  (remove-hook 'post-command-hook #'completion-in-region--postch)
  (add-hook 'completion-in-region-mode-hook #'corfu--teardown))

(defun corfu--teardown ()
  "Clean up once `completion-in-region-mode' is off."
  (unless completion-in-region-mode
    (remove-hook 'completion-in-region-mode-hook #'corfu--teardown)
    (remove-hook 'post-command-hook #'corfu--post-command)
    (popup--hide "corfu")
    (corfu-popupinfo--reset)
    (corfu--cancel-echo)
    (when (buffer-live-p corfu--buffer)
      (with-current-buffer corfu--buffer
        (corfu--preview-delete)
        (remove-hook 'pre-command-hook #'corfu--prepare 'local)
        (accept-change-group corfu--change-group)))
    (corfu--reset-state)))

(defun corfu--message (&rest msg)
  "Show completion MSG."
  (let (message-log-max) (apply #'message msg)))

(defun corfu--in-region (beg end table &optional pred)
  "Complete in region, see `completion-in-region' for BEG, END, TABLE, PRED."
  (barf-if-buffer-read-only)
  ;; It can be asked for again while there is a popup.
  (when completion-in-region-mode (corfu-quit))
  (let* ((pt (max 0 (- (point) beg)))
         (str (buffer-substring-no-properties beg end))
         (md (completion-metadata (substring str 0 pt) table pred))
         (threshold (completion--cycle-threshold md))
         (found (corfu--try-completion str table pred pt md)))
    (dlet ((completion-in-region-mode-predicate
            (or completion-in-region-mode-predicate #'always)))
      (cond
       ((null found) (corfu--message "No match") nil)
       ((eq found t)
        (goto-char end)
        (corfu--message "Sole match")
        (if (eq corfu-on-exact-match 'show)
            (corfu--setup beg end table pred)
          (corfu--exit-function str 'finished nil))
        t)
       (t
        (let ((newstr (car found)) (newpt (cdr found)))
          (setq end (copy-marker end t))
          (corfu--replace beg end newstr)
          (goto-char (+ beg newpt))
          (let* ((state (corfu--compute found table pred))
                 (base (alist-get 'corfu--base state))
                 (total (alist-get 'corfu--total state))
                 (cands (alist-get 'corfu--candidates state)))
            (cond
             ((= total 0)
              (when (test-completion newstr table pred)
                (corfu--exit-function newstr 'finished nil)))
             ((= total 1)
              ;; Is there more to complete, such as in a directory?
              (if (or (eq corfu-on-exact-match 'show)
                      (consp (corfu--try-completion newstr table pred newpt)))
                  (corfu--setup beg end table pred state)
                (corfu--exit-function (car cands) 'finished nil)))
             ((or (not threshold)
                  (and (not (eq threshold t)) (< threshold total)))
              (corfu--setup beg end table pred state))
             (t
              (corfu--cycle-candidates total cands (+ (length base) beg) end)
              (unless (equal (completion-boundaries (car cands) table pred "")
                             '(0 . 0))
                (corfu--setup beg end table pred))))))
        t)))))

(defun corfu--cycle-candidates (total cands beg end)
  "Cycle between TOTAL number of CANDS.
See `completion-in-region' for the arguments BEG and END."
  (let* ((idx 0) (map (make-sparse-keymap)) (replace nil))
    (setq replace (lambda ()
                    (interactive)
                    (corfu--replace beg end (nth idx cands))
                    (corfu--message "Cycling %d/%d..." (1+ idx) total)
                    (setq idx (mod (1+ idx) total))
                    (set-transient-map map)))
    (define-key map [remap completion-at-point] replace)
    (define-key map [remap corfu-complete] replace)
    (define-key map (vector last-command-event) replace)
    (funcall replace)))

(defun corfu--insert (status)
  "Insert current candidate, exit with STATUS if non-nil."
  (let ((str (concat corfu--base (corfu--candidate))))
    (corfu-history--add (corfu--candidate))
    (corfu--replace (nth 0 completion-in-region--data)
                    (nth 1 completion-in-region--data) str)
    (corfu--goto -1)
    (when status (corfu--done str status nil))
    str))

(defun corfu--prepare ()
  "Insert selected candidate unless command is marked to continue completion."
  (corfu--protect
   (lambda ()
     (corfu--preview-delete)
     (when (and this-command (symbolp this-command)
                (string-prefix-p "corfu-" (symbol-name this-command)))
       (corfu--update))
     (and (corfu--preview-current-p) (eq corfu-preview-current 'insert)
          (not (or overriding-terminal-local-map
                   (corfu--match-symbol-p corfu-continue-commands this-command)))
          (corfu--insert 'exact)))))

(defun corfu--exhibit ()
  "Show the state of the completion."
  (let* ((data completion-in-region--data) (beg (nth 0 data))
         (input (corfu--update)) (str (car input)))
    (cond
     ;; Nothing more to complete.
     ((and corfu-on-exact-match
           (not (eq corfu-on-exact-match 'show))
           (equal corfu--candidates (list str))
           (not (consp (corfu--try-completion str (nth 2 data) (nth 3 data)
                                              (cdr input)))))
      (if (eq corfu-on-exact-match 'quit)
          (corfu-quit)
        (corfu--done (car corfu--candidates) 'finished nil)))
     (corfu--candidates
      (corfu--preview-current beg (nth 1 data))
      (corfu--candidates-popup)
      (corfu-popupinfo--exhibit)
      (corfu--echo-exhibit))
     ((cond ((eq corfu-quit-no-match t) nil)
            ((eq corfu-quit-no-match 'separator) (corfu--separated-p))
            (t corfu--input))
      (corfu-popupinfo--hide)
      (popup--show "corfu" (list (propertize "No match" 'face 'italic))
                   (corfu--popup-options beg)))
     (t (corfu-quit)))))

;;; Commands

(defun corfu-quit ()
  "Quit Corfu completion."
  (interactive)
  (completion-in-region-mode -1))

(defun corfu-reset ()
  "Reset Corfu completion.
This command can be executed multiple times by hammering the ESC key.  If a
candidate is selected, unselect the candidate.  Otherwise reset the input.  If
there hasn't been any input, then quit."
  (interactive)
  (if (/= corfu--index corfu--preselect)
      (progn (corfu--goto -1)
             (setq this-command #'corfu-first))
    (let* ((beg (nth 0 completion-in-region--data))
           (end (nth 1 completion-in-region--data))
           (str (buffer-substring-no-properties beg end)))
      (cancel-change-group corfu--change-group)
      (goto-char end)
      (setq corfu--change-group (prepare-change-group))
      (activate-change-group corfu--change-group)
      (when (equal str (buffer-substring-no-properties beg end))
        (corfu-quit)))))

(defun corfu-insert-separator ()
  "Insert a separator character, inhibiting quit on completion boundary.
If the currently selected candidate is previewed, jump to the input
prompt instead.  See `corfu-separator' for more details."
  (interactive)
  (if (not (corfu--preview-current-p))
      (insert corfu-separator)
    (corfu--goto -1)
    (unless (or (= (car completion-in-region--data) (point))
                (= (char-before) corfu-separator))
      (insert corfu-separator))))

(defun corfu-next (&optional n)
  "Go forward N candidates."
  (interactive "p")
  (let ((index (+ corfu--index (or n 1))))
    (corfu--goto
     (cond ((not corfu-cycle) index)
           ((= corfu--total 0) -1)
           ((< corfu--preselect 0) (1- (mod (1+ index) (1+ corfu--total))))
           (t (mod index corfu--total))))))

(defun corfu-previous (&optional n)
  "Go backward N candidates."
  (interactive "p")
  (corfu-next (- (or n 1))))

(defun corfu-scroll-down (&optional n)
  "Go back by N pages."
  (interactive "p")
  (corfu--goto (max 0 (- corfu--index (* (or n 1) corfu-count)))))

(defun corfu-scroll-up (&optional n)
  "Go forward by N pages."
  (interactive "p")
  (corfu-scroll-down (- (or n 1))))

(defun corfu-first ()
  "Go to first candidate.
If the first candidate is already selected, go to the prompt."
  (interactive)
  (corfu--goto (if (> corfu--index 0) 0 -1)))

(defun corfu-last ()
  "Go to last candidate."
  (interactive)
  (corfu--goto (1- corfu--total)))

(defun corfu-prompt-beginning (arg)
  "Move to beginning of the prompt line.
If the point is already the beginning of the prompt move to the
beginning of the line.  If ARG is not 1 or nil, move backward ARG - 1
lines first."
  (interactive "p")
  (let ((beg (nth 0 completion-in-region--data)))
    (if (or (not (eq arg 1))
            (and (= corfu--preselect corfu--index) (= (point) beg)))
        (move-beginning-of-line arg)
      (corfu--goto -1)
      (goto-char beg))))

(defun corfu-prompt-end (arg)
  "Move to end of the prompt line.
If the point is already the end of the prompt move to the end of
the line.  If ARG is not 1 or nil, move forward ARG - 1 lines
first."
  (interactive "p")
  (let ((end (nth 1 completion-in-region--data)))
    (if (or (not (eq arg 1))
            (and (= corfu--preselect corfu--index) (= (point) end)))
        (move-end-of-line arg)
      (corfu--goto -1)
      (goto-char end))))

(defun corfu-complete ()
  "Complete current input.
If a candidate is selected, insert it.  Otherwise invoke
`corfu-expand'.  Return non-nil if the input has been expanded."
  (interactive)
  (if (< corfu--index 0)
      (corfu-expand)
    (let* ((table (nth 2 completion-in-region--data))
           (pred (nth 3 completion-in-region--data))
           (newstr (corfu--insert nil)))
      (when (and (test-completion newstr table pred)
                 (or (not (consp (corfu--try-completion newstr table pred
                                                        (length newstr))))
                     ;; It was selected, even if others are longer.
                     (equal (completion-boundaries newstr table pred "") '(0 . 0))))
        (corfu--done newstr 'finished nil))
      t)))

(defun corfu-expand ()
  "Expands the common prefix of all candidates.
If the currently selected candidate is previewed, invoke
`corfu-complete' instead.  Expansion relies on the completion
styles via `completion-try-completion'.  Return non-nil if the
input has been expanded."
  (interactive)
  (if (corfu--preview-current-p)
      (corfu-complete)
    (let* ((data completion-in-region--data) (beg (nth 0 data)) (end (nth 1 data))
           (table (nth 2 data)) (pred (nth 3 data))
           (pt (max 0 (- (point) beg)))
           (str (buffer-substring-no-properties beg end))
           (found (corfu--try-completion str table pred pt)))
      (cond
       ((eq found t)
        (goto-char end)
        (corfu--done str 'finished corfu--candidates)
        t)
       ((and (consp found)
             (not (and (= pt (cdr found)) (equal (car found) str))))
        (corfu--replace beg end (car found))
        (goto-char (+ beg (cdr found)))
        (when (and (test-completion (car found) table pred)
                   (not (consp (corfu--try-completion (car found) table pred
                                                      (cdr found)))))
          (corfu--done (car found) 'finished corfu--candidates))
        t)))))

(defun corfu-insert ()
  "Insert current candidate.
Quit if no candidate is selected."
  (interactive)
  (if (>= corfu--index 0) (corfu--insert 'finished) (corfu-quit)))

(defun corfu-send ()
  "Insert current candidate and send it when inside comint or eshell."
  (interactive)
  (corfu-insert)
  (cond ((and (derived-mode-p 'eshell-mode) (fboundp 'eshell-send-input))
         (eshell-send-input))
        ((and (derived-mode-p 'comint-mode) (fboundp 'comint-send-input))
         (comint-send-input))))

;;; History

(define-minor-mode corfu-history-mode
  "Sort candidates by how recently and often they were chosen.
With `savehist-mode' this lasts from one session to the next."
  :global t
  (when corfu-history-mode
    (add-to-list 'savehist-minibuffer-history-variables 'corfu-history)))

(defun corfu-history--table ()
  "Return a hash table of the rank of what was chosen before."
  (or corfu-history--hash
      (let ((table (make-hash-table :test 'equal)) (idx 0)
            (decay (/ -1.0 (* corfu-history-duplicate corfu-history-decay))))
        (dolist (elem corfu-history)
          (let ((rank (gethash elem table)))
            (puthash elem
                     (cond (rank (- rank (round (* corfu-history-duplicate
                                                   (exp (* decay idx))))))
                           ;; The last one is always first.
                           ((= idx 0) -1000000000)
                           (t idx))
                     table))
          (setq idx (1+ idx)))
        (setq corfu-history--hash table))))

(defun corfu-history--add (candidate)
  "Remember that CANDIDATE was chosen."
  (when (and corfu-history-mode candidate)
    (add-to-history 'corfu-history (substring-no-properties candidate))
    (setq corfu-history--hash nil)))

;;; Documentation of the candidate

(defvar corfu-popupinfo--timer nil "Corfu info popup auto display timer.")
(defvar corfu-popupinfo--toggle 'init "Toggle state.")
(defvar corfu-popupinfo--function #'corfu-popupinfo--get-documentation
  "Function called to obtain documentation string.")
(defvar corfu-popupinfo--shown nil "The candidate in the info popup.")
(defvar corfu-popupinfo--text nil "What the info popup shows.")
(defvar corfu-popupinfo--first 0 "The first line that the info popup shows.")
(defvar corfu-popupinfo--lines 0 "How many lines there are for the info popup.")

(define-minor-mode corfu-popupinfo-mode
  "Show candidate documentation in a popup." :global t)

(defun corfu-popupinfo--get-documentation (candidate)
  "Get the documentation for CANDIDATE."
  (let* ((fun (corfu--property 'company-doc-buffer))
         (res (and fun (save-excursion (save-current-buffer (funcall fun candidate)))))
         (buffer (if (consp res) (car res) res)))
    (when buffer
      (with-current-buffer buffer
        (let ((text (string-trim (buffer-string))))
          (and (not (string-blank-p text)) text))))))

(defun corfu-popupinfo--get-location (candidate)
  "Get source at location of CANDIDATE."
  (let* ((fun (corfu--property 'company-location))
         (loc (and fun (ignore-errors (funcall fun candidate)))))
    (when loc
      (save-current-buffer
        (set-buffer (if (bufferp (car loc)) (car loc)
                      (find-file-noselect (car loc) t)))
        (save-excursion
          (corfu--goto-location loc)
          (let ((beg (line-beginning-position)))
            (forward-line (* 2 corfu-popupinfo-max-height))
            (font-lock-ensure beg (point))
            (let ((text (string-trim-right (buffer-substring beg (point)))))
              (and (not (string-blank-p text)) text))))))))

(defun corfu--goto-location (loc)
  "Go to the place of LOC, (BUFFER . POSITION) or (FILE . LINE)."
  (cond ((null (cdr loc)) (goto-char (point-min)))
        ((bufferp (car loc)) (goto-char (cdr loc)))
        (t (goto-char (point-min)) (forward-line (1- (cdr loc))))))

(defun corfu-popupinfo--visible-p ()
  "Whether the info popup is shown."
  (popup-visible-p "corfu-info"))

(defun corfu-popupinfo--render ()
  "Show `corfu-popupinfo--text' from `corfu-popupinfo--first' on."
  (let ((place (popup--show
                "corfu-info" (split-string corfu-popupinfo--text "\n")
                (list :beside "corfu" :directions corfu-popupinfo-direction
                      :wrap t :first corfu-popupinfo--first
                      :height corfu-popupinfo-max-height
                      :min-width (if corfu-popupinfo-resize 0
                                   corfu-popupinfo-max-width)
                      :max-width corfu-popupinfo-max-width
                      :margin corfu-popupinfo-margin-width
                      :bar-width corfu-bar-width
                      :border-width corfu-border-width
                      :radius corfu-corner-radius :shadow corfu-shadow
                      :animate corfu-animate
                      :face 'corfu-popupinfo :border-face 'corfu-border
                      :bar-face 'corfu-bar))))
    (setq corfu-popupinfo--first (car place))
    (setq corfu-popupinfo--lines (cdr place))))

(defun corfu-popupinfo--show (candidate)
  "Show the info popup for CANDIDATE."
  (corfu-popupinfo--cancel)
  (when completion-in-region-mode
    (unless (and (corfu-popupinfo--visible-p)
                 (equal candidate corfu-popupinfo--shown))
      (let ((text (funcall corfu-popupinfo--function candidate)))
        (setq corfu-popupinfo--first 0)
        (setq corfu-popupinfo--shown candidate)
        (setq corfu-popupinfo--text text)
        (if text (progn (setq corfu-popupinfo--toggle t)
                        (corfu-popupinfo--render))
          (corfu-popupinfo--hide))))))

(defun corfu-popupinfo--cancel ()
  "Do not show the info popup later."
  (when corfu-popupinfo--timer
    (cancel-timer corfu-popupinfo--timer)
    (setq corfu-popupinfo--timer nil)))

(defun corfu-popupinfo--hide ()
  "Hide the info popup."
  (setq corfu-popupinfo--shown nil)
  (popup--hide "corfu-info"))

(defun corfu-popupinfo--reset ()
  "Forget the info popup, as the completion ended."
  (corfu-popupinfo--cancel)
  (corfu-popupinfo--hide)
  (setq corfu-popupinfo--toggle 'init
        corfu-popupinfo--function #'corfu-popupinfo--get-documentation))

(defun corfu--delay (delay initial)
  "Return the first of the pair DELAY if INITIAL, otherwise the second."
  (cond ((not (consp delay)) delay) (initial (car delay)) (t (cdr delay))))

(defun corfu-popupinfo--exhibit ()
  "Show what is known of the candidate, now or after `corfu-popupinfo-delay'."
  (when (or corfu-popupinfo-mode (corfu-popupinfo--visible-p))
    (corfu-popupinfo--cancel)
    (let ((candidate (corfu--candidate)))
      (cond
       ((or (null candidate) (null corfu-popupinfo--toggle))
        (corfu-popupinfo--hide))
       ((and (corfu-popupinfo--visible-p)
             (equal candidate corfu-popupinfo--shown)))
       (t
        (let ((delay (corfu--delay corfu-popupinfo-delay
                                   (eq corfu-popupinfo--toggle 'init))))
          (when corfu-popupinfo-hide (corfu-popupinfo--hide))
          (cond ((null delay) (corfu-popupinfo--hide))
                ((<= delay 0) (corfu-popupinfo--show candidate))
                (t (setq corfu-popupinfo--timer
                         (run-with-timer
                          delay nil
                          (lambda ()
                            (corfu--protect
                             (lambda ()
                               (corfu-popupinfo--show candidate)))))))))))))) 

(defun corfu-popupinfo--do-toggle (fun)
  "Set documentation getter FUN and toggle popup."
  (unless (corfu--candidate)
    (corfu-popupinfo--hide)
    (user-error "No candidate selected"))
  (setq corfu-popupinfo--toggle
        (not (and (corfu-popupinfo--visible-p) (eq corfu-popupinfo--function fun))))
  (if (not corfu-popupinfo--toggle)
      (corfu-popupinfo--hide)
    (setq corfu-popupinfo--function fun
          corfu-popupinfo--shown nil)
    (corfu-popupinfo--show (corfu--candidate))
    (unless (corfu-popupinfo--visible-p)
      (user-error "Nothing is known of `%s'"
                  (substring-no-properties (corfu--candidate))))))

(defun corfu-popupinfo-documentation ()
  "Show or hide documentation in popup.
Behaves like `corfu-popupinfo-toggle'."
  (interactive)
  (corfu-popupinfo--do-toggle #'corfu-popupinfo--get-documentation))

(defun corfu-popupinfo-location ()
  "Show or hide the source in popup.
Behaves like `corfu-popupinfo-toggle'."
  (interactive)
  (corfu-popupinfo--do-toggle #'corfu-popupinfo--get-location))

(defun corfu-popupinfo-toggle ()
  "Toggle the info popup display or hide.

When using this command to manually hide the info popup, it will
not be displayed until this command is called again, even if
`corfu-popupinfo-delay' is non-nil."
  (interactive)
  (corfu-popupinfo--do-toggle corfu-popupinfo--function))

(defun corfu-popupinfo--scroll (lines)
  "Scroll the info popup by LINES."
  (setq corfu-popupinfo--first (max 0 (+ corfu-popupinfo--first lines)))
  (corfu-popupinfo--render))

(defun corfu-popupinfo-scroll-up (&optional n)
  "Scroll text of info popup window upward N lines.
If the info popup is not visible, the other window is scrolled."
  (interactive "P")
  (if (corfu-popupinfo--visible-p)
      (corfu-popupinfo--scroll (if n (prefix-numeric-value n)
                                 (max 1 (- corfu-popupinfo-max-height 2))))
    (scroll-other-window n)))

(defun corfu-popupinfo-scroll-down (&optional n)
  "Scroll text of info popup window down N lines.
See `corfu-popupinfo-scroll-up' for more details."
  (interactive "P")
  (if (corfu-popupinfo--visible-p)
      (corfu-popupinfo--scroll (- (if n (prefix-numeric-value n)
                                    (max 1 (- corfu-popupinfo-max-height 2)))))
    (scroll-other-window-down n)))

(defun corfu-popupinfo-end (&optional n)
  "Scroll text of info popup window to its end.
If a numerical value N, go N/10 of the way from the end."
  (interactive "P")
  (if (corfu-popupinfo--visible-p)
      (progn
        (setq corfu-popupinfo--first
              (if (numberp n) (/ (* corfu-popupinfo--lines (- 10 n)) 10)
                corfu-popupinfo--lines))
        (corfu-popupinfo--render))
    (end-of-buffer-other-window n)))

(defun corfu-popupinfo-beginning (&optional n)
  "Scroll text of info popup window to beginning of buffer.
See `corfu-popupinfo-end' for the argument N."
  (interactive "P")
  (corfu-popupinfo-end (- 10 (if (numberp n) n 0))))

;;; Documentation in a window

(defvar corfu-info--configuration nil
  "The windows as they were before `corfu-info-documentation' and the like.")

(defun corfu-info--restore ()
  "Restore the windows before the next command, but for scrolling."
  (unless (memq this-command '(scroll-other-window scroll-other-window-down
                               corfu-popupinfo-scroll-up
                               corfu-popupinfo-scroll-down))
    (when (memq this-command '(corfu-quit corfu-reset))
      (setq this-command #'ignore))
    (remove-hook 'pre-command-hook #'corfu-info--restore)
    (set-window-configuration corfu-info--configuration)
    (setq corfu-info--configuration nil)))

(defun corfu-info--display-buffer (buffer name)
  "Display BUFFER and return window displaying the buffer.
Make the buffer persistent with NAME if non-nil."
  (if name
      (unless (buffer-local-value 'buffer-file-name buffer)
        (let ((old (get-buffer name)))
          (if old (setq buffer (prog1 old (kill-buffer buffer)))
            (with-current-buffer buffer (rename-buffer name)))))
    (setq corfu-info--configuration (current-window-configuration))
    (add-hook 'pre-command-hook #'corfu-info--restore))
  (setq other-window-scroll-buffer buffer)
  (display-buffer buffer t))

(defun corfu-info-documentation (&optional arg)
  "Show documentation of current candidate.
If called with a prefix ARG, the buffer is persistent."
  (interactive "P")
  (let* ((cand (or (corfu--candidate) (user-error "No candidate selected")))
         (fun (corfu--property 'company-doc-buffer))
         (res (and fun (funcall fun cand))))
    (unless res (user-error "No documentation available for `%s'" cand))
    (corfu-info--display-buffer
     (get-buffer (if (consp res) (car res) res))
     (and arg (format "*corfu info: %s*" cand)))))

(defun corfu-info-location (&optional arg)
  "Show location of current candidate.
If called with a prefix ARG, the buffer is persistent."
  (interactive "P")
  (let* ((cand (or (corfu--candidate) (user-error "No candidate selected")))
         (fun (corfu--property 'company-location))
         (loc (and fun (ignore-errors (funcall fun cand)))))
    (unless loc (user-error "No location available for `%s'" cand))
    (with-selected-window
        (corfu-info--display-buffer
         (if (bufferp (car loc)) (car loc) (find-file-noselect (car loc) t))
         (and arg (format "*corfu loc: %s*" cand)))
      (corfu--goto-location loc)
      (recenter 0))))

;;; Signature in the echo area

(defvar corfu--echo-timer nil "Timer for the echo area.")
(defvar corfu--echo-shown nil "Whether something was shown there.")

(define-minor-mode corfu-echo-mode
  "Show the signature of the candidate in the echo area." :global t)

(defun corfu--cancel-echo ()
  "Do not show the signature later, and remove what is shown."
  (when corfu--echo-timer
    (cancel-timer corfu--echo-timer)
    (setq corfu--echo-timer nil))
  (when corfu--echo-shown
    (setq corfu--echo-shown nil)
    (corfu--message "")))

(defun corfu--echo-exhibit ()
  "Show the signature of the candidate after `corfu-echo-delay'."
  (when corfu-echo-mode
    (let ((delay (corfu--delay corfu-echo-delay (not corfu--echo-shown)))
          (fun (corfu--property 'company-docsig)) (candidate (corfu--candidate)))
      (corfu--cancel-echo)
      (when (and delay fun candidate)
        (setq corfu--echo-timer
              (run-with-timer
               delay nil
               (lambda ()
                 (let ((text (funcall fun candidate)))
                   (when text
                     (setq corfu--echo-shown t)
                     (corfu--message
                      "%s" (propertize (car (split-string text "\n"))
                                       'face 'corfu-echo)))))))))))

;;; Quick keys and numbers

(define-minor-mode corfu-indexed-mode
  "Show numbers before the candidates.
A prefix argument then says which one `corfu-insert' and
`corfu-complete' take."
  :global t)

(defun corfu--indexed (orig &rest args)
  "Call ORIG with ARGS on the candidate that the prefix argument says."
  (when (and corfu-indexed-mode current-prefix-arg)
    (let ((index (+ corfu--scroll (- (prefix-numeric-value current-prefix-arg)
                                     corfu-indexed-start))))
      (if (and (>= index 0) (< index corfu--total))
          (setq corfu--index index)
        (user-error "No such candidate"))))
  (apply orig args))

(advice-add 'corfu-insert :around #'corfu--indexed)
(advice-add 'corfu-complete :around #'corfu--indexed)

(defun corfu-quick--keys (row)
  "Return the quick keys of ROW as a list of one or two characters."
  (let ((one (length corfu-quick1)) (two (length corfu-quick2)))
    (if (< row one) (list (aref corfu-quick1 row))
      (let ((rest (- row one)))
        (list (aref corfu-quick2 (mod (/ rest one) two))
              (aref corfu-quick1 (mod rest one)))))))

(defun corfu-quick--read (first)
  "Return the row of the keys that are read, FIRST being the one before."
  (setq corfu--quick
        (lambda (row)
          (let ((keys (corfu-quick--keys row)))
            (cond ((and first (not (eq first (car keys)))) "")
                  ((and first (null (cdr keys))) "")
                  (first (propertize (char-to-string (cadr keys))
                                     'face 'corfu-quick1))
                  (t (concat (propertize (char-to-string (car keys))
                                         'face 'corfu-quick1)
                             (if (cdr keys)
                                 (propertize (char-to-string (cadr keys))
                                             'face 'corfu-quick2)
                               "")))))))
  (corfu--candidates-popup)
  (redisplay)
  (let* ((key (unwind-protect (read-key--notation) (setq corfu--quick nil)))
         (rows (number-sequence 0 (1- (min corfu-count
                                           (- corfu--total corfu--scroll)))))
         (wanted (if first (list first key) (list key))))
    (or (seq-find (lambda (row) (equal (corfu-quick--keys row) wanted)) rows)
        (and (not first)
             (seq-some (lambda (row)
                         (and (cdr (corfu-quick--keys row))
                              (eq (car (corfu-quick--keys row)) key)))
                       rows)
             (corfu-quick--read key)))))

(defun corfu-quick-jump ()
  "Jump to candidate using quick keys."
  (interactive)
  (if (= corfu--total 0)
      (and (message "No match") nil)
    (let ((row (corfu-quick--read nil)))
      (when row (setq corfu--index (+ corfu--scroll row))))))

(defun corfu-quick-insert ()
  "Insert candidate using quick keys."
  (interactive)
  (when (corfu-quick-jump) (corfu-insert)))

(defun corfu-quick-complete ()
  "Complete candidate using quick keys."
  (interactive)
  (when (corfu-quick-jump) (corfu-complete)))

;;; Mouse

(defun popup-mouse-event (name event row)
  "Do what a mouse EVENT on ROW of the popup called NAME asks for.
EVENT is `click', `up' or `down'."
  (when completion-in-region-mode
    (corfu--protect
     (lambda ()
       (corfu--preview-delete)
       (cond ((string= name "corfu-info")
              (cond ((eq event 'up) (corfu-popupinfo--scroll -2))
                    ((eq event 'down) (corfu-popupinfo--scroll 2))))
             ((eq event 'click)
              (setq corfu--index (min (+ corfu--scroll row) (1- corfu--total)))
              (corfu-insert))
             ((eq event 'up) (corfu--goto (max 0 (- corfu--index 3))))
             (t (corfu--goto (+ corfu--index 3))))
       (when (and completion-in-region-mode (not (string= name "corfu-info")))
         (corfu--exhibit))))))

;;; While typing

(defvar corfu-auto--timer nil "Auto completion timer.")

(defun corfu-auto--tick ()
  "Return the current tick/status of the buffer.
Auto completion is only performed if the tick did not change."
  (list (selected-window) (current-buffer) (buffer-chars-modified-tick) (point)))

(defun corfu--capf-wrapper (fun &optional prefix)
  "Wrapper for `completion-at-point' FUN.
It says whether there is something to complete, by the completion styles, and
if PREFIX is a number, whether so many characters are there already."
  (let ((res (funcall fun)))
    (when (and (consp res) (integer-or-marker-p (car res))
               (<= (car res) (point) (nth 1 res)))
      (let* ((beg (car res)) (end (nth 1 res)) (table (nth 2 res))
             (plist (nthcdr 3 res))
             (long (or (plist-get plist :company-prefix-length) (- (point) beg))))
        (when (or (not prefix) (eq long t) (>= long prefix))
          (let ((state (dlet ((completion-extra-properties plist))
                         (corfu--compute
                          (cons (buffer-substring-no-properties beg end)
                                (- (point) beg))
                          table (plist-get plist :predicate)))))
            (cond ((alist-get 'corfu--candidates state)
                   (append (list fun beg end table :corfu--state state) plist))
                  ((not (eq 'no (plist-get plist :exclusive))) (list nil)))))))))

(defun corfu-auto--complete (tick)
  "Initiate auto completion if TICK did not change."
  (setq corfu-auto--timer nil)
  (when (and (not completion-in-region-mode)
             (or (not tick) (equal tick (corfu-auto--tick))))
    (let ((found (run-hook-wrapped
                  'completion-at-point-functions #'corfu--capf-wrapper
                  (and (not (corfu-auto--trigger-p)) corfu-auto-prefix))))
      (when (car found)
        (let* ((fun (car found)) (beg (nth 1 found))
               (table (nth 3 found)) (plist (nthcdr 4 found))
               (state (nth 1 plist)) (plist (nthcdr 2 plist))
               (input (alist-get 'corfu--input state))
               (pred (plist-get plist :predicate)))
          (dlet ((completion-extra-properties plist)
                 (completion-in-region-mode-predicate
                  (lambda () (equal (car-safe (funcall fun)) beg))))
            (when (or (eq corfu-on-exact-match 'show)
                      (not (equal (alist-get 'corfu--candidates state)
                                  (list (car input))))
                      (consp (corfu--try-completion (car input) table pred
                                                    (cdr input))))
              (corfu--setup beg (nth 2 found) table pred state)
              (corfu--exhibit))))))))

(defun corfu-auto--trigger-p ()
  "Whether the last key is in `corfu-auto-trigger'."
  (and (characterp last-command-event)
       (seq-contains-p corfu-auto-trigger last-command-event)))

(defun corfu-auto--post-command ()
  "Post command hook which initiates auto completion."
  (when corfu-auto--timer
    (cancel-timer corfu-auto--timer)
    (setq corfu-auto--timer nil))
  (when (and corfu-auto
             (not completion-in-region-mode)
             (not defining-kbd-macro)
             (not buffer-read-only)
             (corfu--match-symbol-p corfu-auto-commands this-command))
    (if (or (<= corfu-auto-delay 0) (corfu-auto--trigger-p))
        (corfu--protect (lambda () (corfu-auto--complete nil)))
      (let ((tick (corfu-auto--tick)))
        (setq corfu-auto--timer
              (run-with-timer
               corfu-auto-delay nil
               (lambda ()
                 (corfu--protect (lambda () (corfu-auto--complete tick))))))))))

;;; Modes

(define-minor-mode corfu-mode
  "Show the completions of `completion-at-point' in a popup at point."
  :keymap corfu-mode-map
  (cond (corfu-mode
         (add-hook 'post-command-hook #'corfu-auto--post-command 10 'local)
         (setq-local completion-in-region-function #'corfu--in-region))
        (t (remove-hook 'post-command-hook #'corfu-auto--post-command 'local)
           (kill-local-variable 'completion-in-region-function))))

(defun corfu--on ()
  "Enable `corfu-mode' in the current buffer."
  (unless (or noninteractive buffer-read-only
              (string-prefix-p " " (buffer-name)))
    (corfu-mode 1)))

(define-globalized-minor-mode global-corfu-mode corfu-mode corfu--on
  (remove-hook 'minibuffer-setup-hook #'corfu--minibuffer-on)
  (when (and global-corfu-mode global-corfu-minibuffer)
    (add-hook 'minibuffer-setup-hook #'corfu--minibuffer-on 100)))

(defun corfu--minibuffer-on ()
  "Enable `corfu-mode' in the minibuffer respecting `global-corfu-minibuffer'."
  (when (and global-corfu-minibuffer (not noninteractive)
             (if (functionp global-corfu-minibuffer)
                 (funcall global-corfu-minibuffer)
               (local-variable-p 'completion-at-point-functions)))
    (corfu-mode 1)))

(dolist (sym '( corfu-next corfu-previous corfu-first corfu-last corfu-quit
                corfu-reset corfu-complete corfu-insert corfu-scroll-up
                corfu-scroll-down corfu-expand corfu-send corfu-insert-separator
                corfu-prompt-beginning corfu-prompt-end corfu-info-location
                corfu-info-documentation corfu-quick-jump corfu-quick-insert
                corfu-quick-complete corfu-popupinfo-toggle
                corfu-popupinfo-documentation corfu-popupinfo-location
                corfu-popupinfo-scroll-up corfu-popupinfo-scroll-down
                corfu-popupinfo-end corfu-popupinfo-beginning))
  (put sym 'completion-predicate #'ignore))

;; Functions for `completion-at-point-functions' that are not :exclusive are
;; judged by the completion styles, not by whether the text starts something.
(defun corfu--capf-wrapper-advice (orig fun which)
  "Around advice for `completion--capf-wrapper', ORIG, with FUN and WHICH."
  (if (not corfu-mode) (funcall orig fun which)
    (let ((found (corfu--capf-wrapper fun)))
      (and (car found)
           (append (list (car found) (nth 1 found) (nth 2 found) (nth 3 found))
                   (nthcdr 6 found))))))
(advice-add 'completion--capf-wrapper :around #'corfu--capf-wrapper-advice)

;;; Icons, after nerd-icons-corfu.el

(defcustom nerd-icons-corfu-mapping
  '((array :style "cod" :icon "symbol_array" :face font-lock-type-face)
    (boolean :style "cod" :icon "symbol_boolean" :face font-lock-builtin-face)
    (class :style "cod" :icon "symbol_class" :face font-lock-type-face)
    (color :style "cod" :icon "symbol_color" :face success)
    (command :style "cod" :icon "terminal" :face font-lock-function-name-face)
    (constant :style "cod" :icon "symbol_constant" :face font-lock-constant-face)
    (constructor :style "cod" :icon "triangle_right" :face font-lock-function-name-face)
    (enummember :style "cod" :icon "symbol_enum_member" :face font-lock-builtin-face)
    (enum-member :style "cod" :icon "symbol_enum_member" :face font-lock-builtin-face)
    (enum :style "cod" :icon "symbol_enum" :face font-lock-builtin-face)
    (event :style "cod" :icon "symbol_event" :face font-lock-warning-face)
    (field :style "cod" :icon "symbol_field" :face font-lock-variable-name-face)
    (file :fn nerd-icons-icon-for-file)
    (folder :fn nerd-icons-icon-for-dir)
    (interface :style "cod" :icon "symbol_interface" :face font-lock-type-face)
    (keyword :style "cod" :icon "symbol_keyword" :face font-lock-keyword-face)
    (macro :style "cod" :icon "symbol_misc" :face font-lock-keyword-face)
    (magic :style "cod" :icon "wand" :face font-lock-builtin-face)
    (method :style "cod" :icon "symbol_method" :face font-lock-function-name-face)
    (function :style "cod" :icon "symbol_method" :face font-lock-function-name-face)
    (module :style "cod" :icon "file_submodule" :face font-lock-preprocessor-face)
    (numeric :style "cod" :icon "symbol_numeric" :face font-lock-builtin-face)
    (operator :style "cod" :icon "symbol_operator" :face font-lock-comment-delimiter-face)
    (param :style "cod" :icon "symbol_parameter" :face default)
    (property :style "cod" :icon "symbol_property" :face font-lock-variable-name-face)
    (reference :style "cod" :icon "references" :face font-lock-variable-name-face)
    (snippet :style "cod" :icon "symbol_snippet" :face font-lock-string-face)
    (string :style "cod" :icon "symbol_string" :face font-lock-string-face)
    (struct :style "cod" :icon "symbol_structure" :face font-lock-variable-name-face)
    (text :style "cod" :icon "text_size" :face font-lock-doc-face)
    (typeparameter :style "cod" :icon "list_unordered" :face font-lock-type-face)
    (type-parameter :style "cod" :icon "list_unordered" :face font-lock-type-face)
    (unit :style "cod" :icon "symbol_ruler" :face font-lock-constant-face)
    (value :style "cod" :icon "symbol_field" :face font-lock-builtin-face)
    (variable :style "cod" :icon "symbol_variable" :face font-lock-variable-name-face)
    (t :style "cod" :icon "code" :face font-lock-warning-face))
  "Mapping of completion kinds to icons.
Each element has the form (KIND :style STYLE :icon NAME [:face FACE]) for the
glyph nf-STYLE-NAME, or (KIND :fn FUNCTION [:face FACE]) for what FUNCTION
returns when it is given the candidate.  The kind t is for all others."
  :type 'alist)

(defun nerd-icons-corfu--icon (kind candidate)
  "Return the icon for CANDIDATE, which is of KIND."
  (let* ((plist (cdr (or (assq kind nerd-icons-corfu-mapping)
                         (assq t nerd-icons-corfu-mapping))))
         (fn (plist-get plist :fn))
         (found (if fn (funcall fn candidate)
                  (nerd-icons-glyph (concat "nf-" (plist-get plist :style) "-"
                                            (plist-get plist :icon)))))
         (glyph (if (consp found) (car found) found))
         (face (or (and (consp found) (cdr found)) (plist-get plist :face))))
    (if face (propertize glyph 'face face) glyph)))

(defun nerd-icons-corfu-formatter (_metadata)
  "A margin formatter for Corfu, adding icons."
  (let ((kind (or (corfu--property 'company-kind)
                  (corfu--property 'kind))))
    (lambda (candidate)
      (nerd-icons-corfu--icon (and kind (funcall kind candidate)) candidate))))

(provide 'corfu)
;;; corfu.el ends here
