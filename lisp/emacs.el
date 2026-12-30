;;; emacs.el --- Functions of Emacs that nothing else here needs  -*- lexical-binding: t; -*-

;;; Commentary:

;; Libraries of Emacs count on these.  First what is written in C there, then
;; definitions that are copied from its Lisp files.

;;; Code:

;;; Vectors of truth values

(defun make-bool-vector (length init)
  "Return a new bool-vector of length LENGTH, using INIT for each element."
  (make-vector length (and init t)))
(defun bool-vector (&rest objects)
  "Return a new bool-vector with specified arguments as elements."
  (vconcat (mapcar (lambda (object) (and object t)) objects)))
(defun bool-vector-p (object)
  "Return t if OBJECT is a bool-vector."
  (and (vectorp object)
       (seq-every-p (lambda (element) (memq element '(t nil))) object)))
(defun bool-vector-count-population (a)
  "Count how many elements in A are t."
  (seq-count #'identity a))
(defun bool-vector--combine (function a b c)
  (let ((c (or c (make-vector (length a) nil))) (changed nil))
    (dotimes (i (length a))
      (let ((value (and (funcall function (aref a i) (aref b i)) t)))
        (unless (eq value (aref c i))
          (setq changed t)
          (aset c i value))))
    (cons c changed)))
(defun bool-vector--result (result given)
  (if (and given (not (cdr result))) nil (car result)))
(defun bool-vector-union (a b &optional c)
  "Return A | B, i.e., bitwise or."
  (bool-vector--result (bool-vector--combine (lambda (x y) (or x y)) a b c) c))
(defun bool-vector-intersection (a b &optional c)
  "Return A & B, i.e., bitwise and."
  (bool-vector--result (bool-vector--combine (lambda (x y) (and x y)) a b c) c))
(defun bool-vector-exclusive-or (a b &optional c)
  "Return A ^ B, i.e., bitwise exclusive or."
  (bool-vector--result (bool-vector--combine (lambda (x y) (not (eq x y))) a b c)
                       c))
(defun bool-vector-set-difference (a b &optional c)
  "Return A &~ B, i.e., set difference."
  (bool-vector--result (bool-vector--combine (lambda (x y) (and x (not y))) a b c)
                       c))
(defun bool-vector-not (a &optional b)
  "Compute the complement of A, set complement."
  (car (bool-vector--combine (lambda (x _) (not x)) a a b)))
(defun bool-vector-subsetp (a b)
  "Return t if every t value in A is also t in B, nil otherwise."
  (null (bool-vector-union b a (copy-sequence b))))
(defun bool-vector-count-consecutive (a b i)
  "Count how many consecutive elements in A equal B starting at I."
  (let ((n i))
    (while (and (< n (length a)) (eq (aref a n) b)) (setq n (1+ n)))
    (- n i)))

;;; Files

(defvar temporary-file-directory "/tmp/"
  "The directory for writing temporary files.")
(defvar file-name-handler-alist nil)
(defvar completion-ignored-extensions
  '(".o" "~" ".bin" ".lbin" ".so" ".a" ".ln" ".blg" ".bbl" ".elc" ".lof"
    ".glo" ".idx" ".lot" ".fmt" ".tfm" ".class" ".lib" ".mo" ".gmo" ".pyc"
    ".pyo" ".git/")
  "Completion ignores file names ending in any string in this list.")
(defvar vc-directory-exclusion-list
  '("SCCS" "RCS" "CVS" "MCVS" ".src" ".svn" ".git" ".hg" ".bzr" "_MTN"
    "_darcs" "{arch}" ".repo" ".jj")
  "List of directory names to be ignored when walking directory trees.")
(defvar tramp-mode nil)
(defvar non-essential nil
  "Whether the currently executing code is performing an essential task.")
(defun file-remote-p (_file &optional _identification _connected)
  "Test whether FILE specifies a location on a remote system: never."
  nil)
(defun find-file-name-handler (_filename _operation) nil)
(defun file-local-copy (_file) nil)
(defun file-regular-p (filename)
  "Return t if FILENAME names a regular file."
  (let ((filename (expand-file-name filename)))
    (and (file-exists-p filename) (not (file-directory-p filename)))))
(defun file-accessible-directory-p (filename)
  "Return t if FILENAME names a directory you can open."
  (and (file-directory-p filename) (file-executable-p filename)))
(defun directory-name-p (name)
  "Return non-nil if NAME ends with a directory separator character."
  (string-suffix-p "/" name))
(defun file-name-concat (directory &rest components)
  "Append COMPONENTS to DIRECTORY and return the resulting string."
  (let ((parts (seq-filter (lambda (part) (and part (not (equal part ""))))
                           (cons directory components))))
    (mapconcat (lambda (part) part)
               (append (mapcar (lambda (part)
                                 (if (string-suffix-p "/" part) part
                                   (concat part "/")))
                               (butlast parts))
                       (last parts))
               "")))
(defun file-name-with-extension (filename extension)
  "Return FILENAME modified to have the specified EXTENSION."
  (concat (file-name-sans-extension filename) "."
          (string-trim-left extension "[.]")))
(defun file-newer-than-file-p (file1 file2)
  "Return t if file FILE1 is newer than file FILE2."
  (cond ((not (file-exists-p file1)) nil)
        ((not (file-exists-p file2)) t)
        (t (time-less-p (file-attribute-modification-time (file-attributes file2))
                        (file-attribute-modification-time (file-attributes file1))))))
(defun directory-files-and-attributes (directory &optional full match nosort
                                                 id-format count)
  "Return a list of names of files and their attributes in DIRECTORY."
  (mapcar (lambda (file)
            (cons file (file-attributes (expand-file-name file directory)
                                        id-format)))
          (let ((files (directory-files directory full match nosort)))
            (if count (seq-take files count) files))))
(defun file-name-all-completions (file directory)
  "Return a list of all completions of file name FILE in directory DIRECTORY."
  (let ((directory (expand-file-name directory)))
    (when (file-directory-p directory)
      (mapcar (lambda (name)
                (if (file-directory-p (concat (file-name-as-directory directory)
                                              name))
                    (concat name "/")
                  name))
              (seq-filter (lambda (name)
                            (string-prefix-p file name
                                             read-file-name-completion-ignore-case))
                          (directory-files directory nil nil t))))))
(defvar read-file-name-completion-ignore-case nil
  "Non-nil means when reading a file name completion ignores case.")

;;; Windows

(defvar window--parameters (make-hash-table :test 'eq)
  "The parameters of each window, an alist.")
(defun window-parameters (&optional window)
  "Return the parameters of WINDOW and their values."
  (gethash (or window (selected-window)) window--parameters))
(defun window-parameter (window parameter)
  "Return WINDOW's value for PARAMETER."
  (cdr (assq parameter (window-parameters window))))
(defun set-window-parameter (window parameter value)
  "Set WINDOW's value of PARAMETER to VALUE.  Return VALUE."
  (let ((window (or window (selected-window))))
    (puthash window
             (cons (cons parameter value)
                   (seq-remove (lambda (entry) (eq (car entry) parameter))
                               (gethash window window--parameters)))
             window--parameters)
    value))
(defun window-dedicated-p (&optional window)
  "Return non-nil when WINDOW is dedicated to its buffer."
  (window-parameter window 'window--dedicated))
(defun set-window-dedicated-p (window flag)
  "Mark WINDOW as dedicated according to FLAG."
  (set-window-parameter window 'window--dedicated flag))
(defun window-valid-p (window) (and (windowp window) (window-live-p window)))
(defun window-margins (&optional _window) (cons nil nil))
(defun set-window-margins (_window _left &optional _right) nil)
(defun window-fringes (&optional _window) (list 8 8 nil nil))
(defun set-window-fringes (&rest _) nil)
(defun window-parent (&optional _window) nil)
(defun window-preserve-size (&rest _) nil)
(defun minibuffer-depth ()
  "Return current depth of activations of minibuffer."
  (if (minibufferp) 1 0))
(defun active-minibuffer-window ()
  "Return the currently active minibuffer window, or nil if none."
  (seq-find #'window-minibuffer-p (window-list)))

;;; Options and state that libraries refer to

(defvar menu-bar-final-items nil)
(defvar menu-bar-separator '("--"))
(defvar menu-bar-project-item nil)
(defvar font-lock-support-mode 'jit-lock-mode)
(defvar font-lock-dont-widen nil)
(defvar font-lock-fontify-region-function nil)
(defvar font-lock-builtin-face 'font-lock-builtin-face)
(defvar font-lock-doc-face 'font-lock-doc-face)
(defvar font-lock-keyword-face 'font-lock-keyword-face)
(defvar font-lock-function-name-face 'font-lock-function-name-face)
(defvar font-lock-variable-name-face 'font-lock-variable-name-face)
(defvar font-lock-string-face 'font-lock-string-face)
(defvar font-lock-comment-face 'font-lock-comment-face)
(defvar font-lock-warning-face 'font-lock-warning-face)
(defvar font-lock-type-face 'font-lock-type-face)
(defvar font-lock-constant-face 'font-lock-constant-face)
(defvar delay-mode-hooks nil)
(defvar indent-region-function nil)
(defvar indent-line-function 'indent-relative)
(defvar syntax-propertize-function nil)
(defvar jit-lock-mode nil)
(defvar jit-lock-contextually 'syntax-driven)
(defvar jit-lock-defer-time nil)
(defvar minibuffer-completion-predicate nil)
(defvar minibuffer-completion-table nil)
(defvar minibuffer-completing-file-name nil)
(defvar minibuffer-history-search-history nil)
(defvar completion-reference-buffer nil)
(defvar isearch-nonincremental nil)
(defvar isearch-message "")
(defvar isearch-success t)
(defvar isearch-forward t)
(defvar isearch-suspended nil)
(defvar isearch-opoint 0)
(defvar isearch-mode-hook nil)
(defvar isearch-mode-end-hook nil)
(defvar isearch-lazy-count nil)
(defvar isearch-push-state-function nil)
(defvar isearch-wrap-function nil)
(defvar isearch-message-function nil)
(defvar isearch-search-fun-function 'isearch-search-fun-default)
(defvar isearch-message-prefix-add nil)
(defvar isearch-filter-predicate 'isearch-filter-visible)
(defvar system-uses-terminfo t)
(defvar next-line-add-newlines nil)
(defvar filter-buffer-substring-function nil)
(defvar text-conversion-style nil)
(defvar window-point-insertion-type nil)
(defvar parse-sexp-ignore-comments t)
(defvar window-buffer-change-functions nil)
(defvar window-size-change-functions nil)
(defvar left-margin 0)
(defvar last-input-event nil)
(defvar overlay-arrow-string "=>")
(defvar overlay-arrow-position nil)
(defvar overlay-arrow-variable-list '(overlay-arrow-position))
(defvar page-delimiter "^\f")
(defvar selective-display nil)
(defvar revert-buffer-function nil)
(defvar revert-buffer-restore-functions nil)
(defvar file-name-at-point-functions nil)
(defvar kill-transform-function nil)
(defvar regexp-unmatchable "\\`a\\`")
(defvar find-tag-default-function nil)
(defvar multi-query-replace-map (make-sparse-keymap))
(defvar inhibit-modification-hooks nil)
(defvar add-log-current-defun-function nil)
(defvar imenu-extract-index-name-function nil)
(defvar imenu-prev-index-position-function nil)
(defvar widen-automatically t)
(defvar find-file-suppress-same-file-warnings nil)
(defvar last-coding-system-used nil)
(defvar print-level nil)
(defvar print-length nil)
(defvar Buffer-menu-files-only nil)
(defvar Buffer-menu-show-internal nil)
(defvar uniquify-buffer-name-style 'post-forward-angle-brackets)
(defvar read-buffer-completion-ignore-case nil)
(defvar minibuffer-default-add-function nil)
(defvar file-name-history nil)
(defvar history-add-new-input t)
(defvar confirm-nonexistent-file-or-buffer 'after-completion)
(defvar tab-prefix-map (make-sparse-keymap))
(defvar vc-ignore-dir-regexp "\\`\\(?:[\\/][\\/][^\\/]+[\\/]\\|/\\(?:net\\|afs\\|\\.\\.\\.\\)/\\)\\'")
(defvar locate-dominating-stop-dir-regexp "\\`\\(?:[\\/][\\/][^\\/]+[\\/]\\|/\\(?:net\\|afs\\|\\.\\.\\.\\)/\\)\\'")
(defvar vc-handled-backends '(Git))
(defvar vc-file-prop-obarray nil)
(defvar tags-table-list nil)
(defvar tags-file-name nil)
(defvar find-program "find")
(defvar xargs-program "xargs")
(defvar list-buffers-directory nil)
(defvar inhibit-quit nil)
(defvar menu-bar-tools-menu (make-sparse-keymap))
(defvar word-wrap nil)
(defvar char-property-alias-alist nil)
(defvar yank-excluded-properties nil)
(defvar buffer-display-table nil)
(make-variable-buffer-local 'selective-display)
(make-variable-buffer-local 'list-buffers-directory)
(make-variable-buffer-local 'indent-line-function)
(make-variable-buffer-local 'word-wrap)

;;; Words of prompts

(defvar password-word-equivalents
  '("password" "passcode" "passphrase" "pass phrase" "pin"
    "decryption key" "encryption key")
  "List of words equivalent to \"password\".")
(defvar password-colon-equivalents '(?: ?：)
  "List of characters equivalent to trailing colon in \"password\" prompts.")

;;; Buffers and text

(defun buffer-modified-tick (&optional buffer)
  "Return BUFFER's tick counter, incremented for each change in text."
  (with-current-buffer (or buffer (current-buffer)) (buffer--edit-serial)))
(defun buffer-chars-modified-tick (&optional buffer)
  "Return BUFFER's character-change tick counter."
  (buffer-modified-tick buffer))
(defun compare-buffer-substrings (buffer1 start1 end1 buffer2 start2 end2)
  "Compare two substrings of two buffers; return result as number."
  (let* ((text (lambda (buffer start end)
                 (with-current-buffer (or buffer (current-buffer))
                   (buffer-substring-no-properties (or start (point-min))
                                                   (or end (point-max))))))
         (a (funcall text buffer1 start1 end1))
         (b (funcall text buffer2 start2 end2))
         (n (min (length a) (length b))) (i 0))
    (while (and (< i n)
                (let ((x (aref a i)) (y (aref b i)))
                  (or (eq x y)
                      (and case-fold-search (eq (downcase x) (downcase y))))))
      (setq i (1+ i)))
    (cond ((< i n) (if (< (aref a i) (aref b i)) (- (1+ i)) (1+ i)))
          ((< (length a) (length b)) (- (1+ n)))
          ((> (length a) (length b)) (1+ n))
          (t 0))))
(defun buffer-base-buffer (&optional _buffer) nil)
(defun verify-visited-file-modtime (&optional _buffer) t)
(defun char-displayable-p (char)
  "Return non-nil if we should be able to display CHAR."
  (characterp char))
(defun max-char (&optional _unicode) "Return the maximum character code." #x3fffff)
(defun multibyte-string-p (object)
  "Return t if OBJECT is a multibyte string."
  (and (stringp object) (not (string-match-p "\\`[[:ascii:]]*\\'" object))))
(defun unibyte-char-to-multibyte (char) char)
(defun decode-char (_charset code) code)
(defun encode-char (char _charset) char)
(defun encode-coding-string (string _coding &optional _nocopy _buffer) string)
(defun decode-coding-string (string _coding &optional _nocopy _buffer) string)
(defun coding-system-change-eol-conversion (coding _eol) coding)
(defun string-as-unibyte (string) string)
(defun string-to-unibyte (string) string)
(defun string-to-multibyte (string) string)
(defun string-make-unibyte (string) string)
(defun ngettext (msgid msgid-plural n)
  "Return the translation of MSGID (plural MSGID-PLURAL) for N."
  (if (= n 1) msgid msgid-plural))
(defun shorthands-intern (name) (intern name))
(defun obarrayp (_object) nil)
(defun num-processors (&optional _query)
  "Return the number of processors."
  (max 1 (string-to-number (shell-command-to-string "nproc"))))
(defun timerp (object)
  "Return t if OBJECT is a timer."
  (and (memq object timer-list) t))

(defun parse-partial-sexp (from to &optional _targetdepth _stopbefore oldstate
                                _commentstop)
  "Parse Lisp syntax starting at FROM until TO; return status of parse at TO.
The state is that from the start of the buffer, as from `syntax-ppss', unless
FROM is somewhere in the middle and there is no OLDSTATE."
  (goto-char to)
  (let ((state (syntax-ppss to)))
    (if (or oldstate (= from (point-min))) state
      (let ((before (syntax-ppss from)))
        (cons (- (car state) (car before)) (cdr state))))))
(defun syntax-ppss-toplevel-pos (state) (or (car (nth 9 state)) (nth 8 state)))
(defun syntax-ppss-flush-cache (&rest _) nil)
(defun syntax-propertize (_pos) nil)

;;; What query-replace, project, xref and local variables need

(defun etags--xref-backend () nil)
(defun single-key-description (key &optional no-angles)
  "Return a pretty description of the character or function KEY."
  (let ((text (key-description (vector key))))
    (if (and no-angles (string-match "\\`<\\(.*\\)>\\'" text)) (match-string 1 text)
      text)))
(defun exit-minibuffer ()
  "Terminate this minibuffer argument."
  (interactive)
  (exit-recursive-edit))
(defun help-key () (car (where-is-internal 'help-command nil t)))
(defun display-popup-menus-p (&optional _display) nil)
(defun diff-no-select (&rest _) (user-error "Not possible here"))
(defun view-mode-enter (&rest _) (read-only-mode 1))
(defvar yes-or-no-p-history nil)
(defvar read-char-history nil)
(defvar y-or-n-p-history-variable 'y-or-n-p-history)
(defvar y-or-n-p-use-read-key nil)
(defvar cursor-in-echo-area nil)
(defvar use-dialog-box nil)
(defvar other-window-scroll-buffer nil)
(defvar text-mode-syntax-table nil)
(defun int-to-string (number) (number-to-string number))
(defun current-time-string (&optional time _zone)
  "Return TIME as in \"Sun Sep 16 01:03:52 1973\"."
  (format-time-string "%a %b %e %H:%M:%S %Y" time))
(defun time-equal-p (a b)
  "Return non-nil if A and B are equal time values."
  (or (eq a b) (and a b (= (float-time a) (float-time b)))))
(defun run-hook-wrapped (hook function &rest args)
  "Call FUNCTION with each function of HOOK and ARGS, until it returns non-nil."
  (let ((value (and (boundp hook) (symbol-value hook))) (result nil))
    (when (or (functionp value) (eq (car-safe value) 'lambda))
      (setq value (list value)))
    (while (and value (not result))
      (setq result
            (if (eq (car value) t)
                (let ((global (default-value hook)) (inner nil))
                  (dolist (f (if (functionp global) (list global) global))
                    (setq inner (or inner (apply function f args))))
                  inner)
              (apply function (car value) args)))
      (setq value (cdr value)))
    result))
(defun hack-connection-local-variables (&rest _) nil)
(defun default-toplevel-value (symbol) (default-value symbol))
(defun set-default-toplevel-value (symbol value) (set-default symbol value))
(defun set-buffer-local-toplevel-value (symbol value &optional buffer)
  "Set SYMBOL's local toplevel value in BUFFER to VALUE."
  (with-current-buffer (or buffer (current-buffer))
    (set (make-local-variable symbol) value)))
(defun indirect-variable (symbol) symbol)
(defun autoload-do-load (definition &rest _) definition)
(defun custom-variable-p (variable)
  "Return non-nil if VARIABLE is a customizable variable."
  (or (get variable 'standard-value) (get variable 'custom-autoload)))
(defun setopt--set-local (variable value)
  "Set VARIABLE to VALUE in this buffer."
  (set (make-local-variable variable) value))
(defun customize-push-and-save (list-var elts)
  "Add ELTS to LIST-VAR."
  (set list-var (append elts (symbol-value list-var))))
(defun obarray-map (function _obarray)
  "Call FUNCTION on all symbols."
  (mapatoms function))
(defun delete-all-overlays (&optional buffer)
  "Delete all overlays of BUFFER."
  (with-current-buffer (or buffer (current-buffer))
    (mapc #'delete-overlay (overlays-in (point-min) (point-max)))))
(defun transpose-regions (start1 end1 start2 end2 &optional _leave)
  "Transpose the region from START1 to END1 with that from START2 to END2."
  (when (< start2 start1)
    (let ((a start1) (b end1))
      (setq start1 start2 end1 end2 start2 a end2 b)))
  (when (> end1 start2) (error "Transposed regions overlap"))
  (let ((one (buffer-substring start1 end1)) (two (buffer-substring start2 end2)))
    (save-excursion
      (goto-char start2) (delete-region start2 end2) (insert one)
      (goto-char start1) (delete-region start1 end1) (insert two)))
  nil)
(defun read-char-choice (prompt chars &rest _)
  "Read and return one of CHARS, prompting with PROMPT."
  (let ((char (read-char prompt)))
    (while (not (memq char chars)) (setq char (read-char prompt)))
    char))
(defun minibuffer-prompt () "Return the prompt of the active minibuffer." nil)
(defun minibuffer-prompt-end ()
  "Return the position where the text of the minibuffer starts."
  (- (point-max) (length (minibuffer-contents))))
(defun minibuffer-contents-no-properties ()
  "Return the text of the minibuffer without properties."
  (substring-no-properties (minibuffer-contents)))
(defun multi-file-replace-as-diff (&rest _) (user-error "Not possible here"))
(defun char-fold-to-regexp (string &rest _) (regexp-quote string))
(defun minibuffer-lazy-highlight-setup (&rest _) #'ignore)
(defun set-buffer-major-mode (buffer)
  "Set the major mode of BUFFER, a new one."
  (with-current-buffer buffer
    (if (equal (buffer-name) "*scratch*") (funcall initial-major-mode)
      (funcall (or (default-value 'major-mode) 'fundamental-mode)))))
(defvar deactivate-mark nil)
(defvar minibuffer-prompt-properties '(read-only t face minibuffer-prompt))
(defvar minibuffer-auto-raise nil)
(defvar minibuffer-allow-text-properties nil)
(defvar recenter-last-op nil)
(defvar search-upper-case 'not-yanks)
(defvar query-replace-read-map nil)
(defvar text-property-default-nonsticky nil)
(defvar prefix-command-echo-keystrokes-functions nil)
(defvar default-text-properties nil)
(defvar warning-inhibit-types nil)
(defvar read-symbol-shorthands nil)
(defvar write-file-functions nil)
(defvar after-load-alist nil)

;; Isearch as query-replace asks for it

(defvar isearch-regexp nil)
(defvar isearch-regexp-function nil)
(defvar isearch-case-fold-search nil)
(defvar isearch-regexp-lax-whitespace nil)
(defvar isearch-lax-whitespace nil)
(defvar isearch-forward t)
(defvar isearch-invisible nil)
(defvar isearch-adjusted nil)
(defvar isearch-lazy-highlight-last-string nil)
(defvar lazy-highlight-cleanup t)
(defvar lazy-highlight-buffer nil)
(defvar isearch--lazy-overlays nil)
(defun isearch-message-prefix (&rest _) "")
(defun isearch-search-fun-default ()
  "Return the function that searches for `isearch-string'."
  (cond (isearch-regexp
         (if isearch-forward 're-search-forward 're-search-backward))
        (isearch-regexp-function
         (lambda (string &optional bound noerror count)
           (funcall (if isearch-forward 're-search-forward 're-search-backward)
                    (concat "\\<" (regexp-quote string) "\\>")
                    bound noerror count)))
        (t (if isearch-forward 'search-forward 'search-backward))))
(defun isearch-filter-visible (beg end)
  "Return non-nil if the text from BEG to END can be seen."
  (not (or (invisible-p beg) (and (> end beg) (invisible-p (1- end))))))
(defun lazy-highlight-cleanup (&optional _force _procrastinate)
  "Stop showing the other matches."
  (interactive)
  (mapc #'delete-overlay isearch--lazy-overlays)
  (setq isearch--lazy-overlays nil))
(defun isearch-lazy-highlight-new-loop (&optional beg end)
  "Show the matches of `isearch-string' between BEG and END in the window."
  (lazy-highlight-cleanup)
  (unless noninteractive
    (let* ((case-fold-search isearch-case-fold-search)
           (from (max (window-start) (or beg (point-min))))
           (to (min (window-end) (or end (point-max))))
           (search (let ((isearch-forward t)) (isearch-search-fun-default))))
      (save-excursion
        (save-match-data
          (goto-char from)
          (while (and (< (point) to) (funcall search isearch-string to t))
            (if (= (match-beginning 0) (match-end 0)) (forward-char 1)
              (let ((overlay (make-overlay (match-beginning 0) (match-end 0))))
                (overlay-put overlay 'face 'lazy-highlight)
                (overlay-put overlay 'priority 1000)
                (push overlay isearch--lazy-overlays)))))))))

(defvar region-extract-function
  (lambda (method)
    (cond ((eq method 'bounds) (list (cons (region-beginning) (region-end))))
          ((eq method 'delete-only) (delete-region (region-beginning) (region-end)))
          (t (let ((text (filter-buffer-substring (region-beginning) (region-end))))
               (when (eq method 'delete)
                 (delete-region (region-beginning) (region-end)))
               text))))
  "Function to get the text or the bounds of the region.")

;;; From emacs-lisp/macroexp.el

;;; From emacs-lisp/macroexp.el

(defun macroexp-progn (exps)
  "Return EXPS (a list of expressions) with `progn' prepended.
If EXPS is a list with a single expression, `progn' is not
prepended, but that expression is returned instead."
  (if (cdr exps) `(progn ,@exps) (car exps)))

(defun macroexp-unprogn (exp)
  "Turn EXP into a list of expressions to execute in sequence.
Never returns an empty list."
  (if (eq (car-safe exp) 'progn) (or (cdr exp) '(nil)) (list exp)))

(defun macroexp-let* (bindings exp)
  "Return an expression equivalent to \\=`(let* ,BINDINGS ,EXP)."
  (cond
   ((null bindings) exp)
   ((eq 'let* (car-safe exp)) `(let* (,@bindings ,@(cadr exp)) ,@(cddr exp)))
   (t `(let* ,bindings ,exp))))

(defun macroexp-if (test then else)
  "Return an expression equivalent to \\=`(if ,TEST ,THEN ,ELSE)."
  (cond
   ((eq (car-safe else) 'if)
    (cond
     ;; Drop this optimization: It's unsafe (it assumes that `test' is
     ;; pure, or at least idempotent), and it's not used even a single
     ;; time while compiling Emacs's sources.
     ;;((equal test (nth 1 else))
     ;; ;; Doing a test a second time: get rid of the redundancy.
     ;; (message "macroexp-if: sharing 'test' %S" test)
     ;; `(if ,test ,then ,@(nthcdr 3 else)))
     ((equal then (nth 2 else))
      ;; (message "macroexp-if: sharing 'then' %S" then)
      `(if (or ,test ,(nth 1 else)) ,then ,@(nthcdr 3 else)))
     ((equal (macroexp-unprogn then) (nthcdr 3 else))
      ;; (message "macroexp-if: sharing 'then' with not %S" then)
      `(if (or ,test (not ,(nth 1 else)))
           ,then ,@(macroexp-unprogn (nth 2 else))))
     (t
      `(cond (,test ,@(macroexp-unprogn then))
             (,(nth 1 else) ,@(macroexp-unprogn (nth 2 else)))
             ,@(let ((def (nthcdr 3 else))) (if def `((t ,@def))))))))
   ((eq (car-safe else) 'cond)
    `(cond (,test ,@(macroexp-unprogn then)) ,@(cdr else)))
   ;; Invert the test if that lets us reduce the depth of the tree.
   ((memq (car-safe then) '(if cond)) (macroexp-if `(not ,test) else then))
   (t `(if ,test ,then ,@(if else (macroexp-unprogn else))))))

(defun macroexp-quote (v)
  "Return an expression E such that `(eval E)' is V.

E is either V or (quote V) depending on whether V evaluates to
itself or not."
  (if (and (not (consp v))
	   (or (keywordp v)
	       (not (symbolp v))
	       (memq v '(nil t))))
      v
    (list 'quote v)))

(defun macroexp-small-p (exp)
  "Return non-nil if EXP can be considered small."
  (> (macroexp--maxsize exp 10) 0))

(defsubst macroexp--const-symbol-p (symbol &optional any-value)
  "Non-nil if SYMBOL is constant.
If ANY-VALUE is nil, only return non-nil if the value of the symbol is the
symbol itself."
  (or (memq symbol '(nil t))
      (keywordp symbol)
      (if any-value
	  (or (memq symbol byte-compile-const-variables)
	      ;; FIXME: We should provide a less intrusive way to find out
	      ;; if a variable is "constant".
	      (and (boundp symbol)
		   (condition-case nil
		       (progn (set symbol (symbol-value symbol)) nil)
		     (setting-constant t)))))))

(defun macroexp-warn-and-return (msg form &optional category compile-only arg)
  "Return code equivalent to FORM labeled with warning MSG.
CATEGORY is the category of the warning, like the categories that
can appear in `byte-compile-warnings'.
COMPILE-ONLY non-nil means no warning should be emitted if the code
is executed without being compiled first.
ARG is a symbol (or a form) giving the source code position for the message.
It should normally be a symbol with position and it defaults to FORM."
  (cond
   ((null msg) form)
   ((macroexp-compiling-p)
    (if (and (consp form) (gethash form macroexp--warned))
        ;; Already wrapped this exp with a warning: avoid inf-looping
        ;; where we keep adding the same warning onto `form' because
        ;; macroexpand-all gets right back to macroexpanding `form'.
        form
      (puthash form form macroexp--warned)
      (macroexp--warn-wrap (or arg form) msg form category)))
   (t
    (unless compile-only
      (message "%sWarning: %s"
               (if (stringp load-file-name)
                   (concat (file-relative-name load-file-name) ": ")
                 "")
               msg))
    form)))

(defun macroexp-file-name ()
  "Return the name of the file from which the code comes.
Returns nil when we do not know.
A non-nil result is expected to be reliable when called from a macro in order
to find the file in which the macro's call was found, and it should be
reliable as well when used at the top-level of a file.
Other uses risk returning non-nil value that point to the wrong file."
  ;; `eval-buffer' binds `current-load-list' but not `load-file-name',
  ;; so prefer using it over using `load-file-name'.
  (let ((file (car (last current-load-list))))
    (or (if (stringp file) file)
        (bound-and-true-p byte-compile-current-file))))


(defmacro macroexp-let2 (test sym exp &rest body)
  "Evaluate BODY with SYM bound to an expression for EXP's value.
The intended usage is that BODY generates an expression that
will refer to EXP's value multiple times, but will evaluate
EXP only once.  As BODY generates that expression, it should
use SYM to stand for the value of EXP.

If EXP is a simple, safe expression, then SYM's value is EXP itself.
Otherwise, SYM's value is a symbol which holds the value produced by
evaluating EXP.  The return value incorporates the value of BODY, plus
additional code to evaluate EXP once and save the result so SYM can
refer to it.

If BODY consists of multiple forms, they are all evaluated
but only the last one's value matters.

TEST is a predicate to determine whether EXP qualifies as simple and
safe; if TEST is nil, only constant expressions qualify.

Example:
 (macroexp-let2 nil foo EXP
   \\=`(* ,foo ,foo))
generates an expression that evaluates EXP once,
then returns the square of that value.
You could do this with
  (let ((foovar EXP))
    (* foovar foovar))
but using `macroexp-let2' produces more efficient code in
cases where EXP is a constant."
  (declare (indent 3) (debug (sexp sexp form body)))
  (let ((bodysym (make-symbol "body"))
        (expsym (make-symbol "exp")))
    `(let* ((,expsym ,exp)
            (,sym (if (funcall #',(or test #'macroexp-const-p) ,expsym)
                      ,expsym (make-symbol ,(symbol-name sym))))
            (,bodysym ,(macroexp-progn body)))
       (if (eq ,sym ,expsym) ,bodysym
         (macroexp-let* (list (list ,sym ,expsym))
                        ,bodysym)))))

(defmacro macroexp-let2* (test bindings &rest body)
  "Multiple binding version of `macroexp-let2'.

BINDINGS is a list of elements of the form (SYM EXP) or just SYM,
which then stands for (SYM SYM).
Each EXP can refer to symbols specified earlier in the binding list.

TEST has to be a symbol, and if it is nil it can be omitted."
  (declare (indent 2) (debug (sexp (&rest (sexp form)) body)))
  (when (consp test) ;; `test' was omitted.
    (push bindings body)
    (setq bindings test)
    (setq test nil))
  (pcase-exhaustive bindings
    ('nil (macroexp-progn body))
    (`(,(or `(,var ,exp) (and (pred symbolp) var (let exp var)))
       . ,tl)
     `(macroexp-let2 ,test ,var ,exp
        (macroexp-let2* ,test ,tl ,@body)))))

(defun macroexp-const-p (exp)
  "Return non-nil if EXP will always evaluate to the same value."
  (cond ((consp exp) (or (eq (car exp) 'quote)
                         (and (eq (car exp) 'function)
                              (symbolp (cadr exp)))))
        ;; It would sometimes make sense to pass `any-value', but it's not
        ;; always safe since a "constant" variable may not actually always have
        ;; the same value.
        ((symbolp exp) (macroexp--const-symbol-p exp))
        (t t)))

(defun macroexp-copyable-p (exp)
  "Return non-nil if EXP can be copied without extra cost."
  (or (symbolp exp) (macroexp-const-p exp)))

;;; From minibuffer.el

(defmacro with-minibuffer-selected-window (&rest body)
  "Execute the forms in BODY from the minibuffer in its original window.
When used in a minibuffer window, select the window selected just before
the minibuffer was activated, and execute the forms."
  (declare (indent 0) (debug t))
  `(let ((window (minibuffer-selected-window)))
     (when window
       (with-selected-window window
         ,@body))))

;;; From simple.el

(defmacro save-mark-and-excursion (&rest body)
  "Like `save-excursion', but also save and restore the mark state.
This macro does what `save-excursion' did before Emacs 25.1."
  (declare (indent 0) (debug t))
  (let ((saved-marker-sym (make-symbol "saved-marker")))
    `(let ((,saved-marker-sym (save-mark-and-excursion--save)))
       (unwind-protect
            (save-excursion ,@body)
         (save-mark-and-excursion--restore ,saved-marker-sym)))))

(defun save-mark-and-excursion--save ()
  (cons
   (let ((mark (mark-marker)))
     (and (marker-position mark) (copy-marker mark)))
   mark-active))

(defun save-mark-and-excursion--restore (saved-mark-info)
  (let ((saved-mark (car saved-mark-info))
        (omark (marker-position (mark-marker)))
        (nmark nil)
        (saved-mark-active (cdr saved-mark-info)))
    ;; Mark marker
    (if (null saved-mark)
        (set-marker (mark-marker) nil)
      (setf nmark (marker-position saved-mark))
      (set-marker (mark-marker) nmark)
      (set-marker saved-mark nil))
    ;; Mark active
    (let ((cur-mark-active mark-active))
      (setq mark-active saved-mark-active)
      ;; If mark is active now, and either was not active or was at a
      ;; different place, run the activate hook.
      (if saved-mark-active
          (when (or (not cur-mark-active)
                    (not (eq omark nmark)))
            (run-hooks 'activate-mark-hook))
        ;; If mark has ceased to be active, run deactivate hook.
        (when cur-mark-active
          (run-hooks 'deactivate-mark-hook))))))

;;; From subr.el

(defun match-substitute-replacement (replacement
				     &optional fixedcase literal string subexp)
  "Return REPLACEMENT as it will be inserted by `replace-match'.
In other words, all back-references in the form `\\&' and `\\N'
are substituted with actual strings matched by the last search.
Optional FIXEDCASE, LITERAL, STRING and SUBEXP have the same
meaning as for `replace-match'."
  (declare (side-effect-free t))
  (let ((match (match-string 0 string)))
    (save-match-data
      (match-data--translate (- (match-beginning 0)))
      (replace-match replacement fixedcase literal match subexp))))

;;; From simple.el

(defun use-region-beginning ()
  "Return the start of the region if `use-region-p' returns non-nil.
This is a convenience function to use in `interactive' forms of
commands that need to act on the region when it is active.
See also the `R' code letter for `interactive'."
  (and (use-region-p) (region-beginning)))

(defun use-region-end ()
  "Return the end of the region if `use-region-p' returns non-nil.
This is a convenience function to use in `interactive' forms of
commands that need to act on the region when it is active.
See also the `R' code letter for `interactive'."
  (and (use-region-p) (region-end)))

(defun use-region-noncontiguous-p ()
  "Return non-nil for a non-contiguous region if `use-region-p'."
  (and (use-region-p) (region-noncontiguous-p)))

(defun region-bounds ()
  "Return the boundaries of the region.
Value is a list of one or more cons cells of the form (START . END).
It will have more than one cons cell when the region is non-contiguous,
see `region-noncontiguous-p' and `extract-rectangle-bounds'."
  (funcall region-extract-function 'bounds))

(defun region-noncontiguous-p ()
  "Return non-nil if the region contains several pieces.
An example is a rectangular region handled as a list of
separate contiguous regions for each line."
  (let ((bounds (region-bounds))) (and (cdr bounds) bounds)))

;;; From files.el

(defcustom confirm-nonexistent-file-or-buffer 'after-completion
  "Whether confirmation is requested before visiting a new file or buffer.
If nil, confirmation is not requested.
If the value is `after-completion', confirmation is requested
 only if the user called `minibuffer-complete' right before
 `minibuffer-complete-and-exit'.
Any other non-nil value means to request confirmation.

This affects commands like `switch-to-buffer' and `find-file'."
  :group 'find-file
  :version "23.1"
  :type '(choice (const :tag "After completion" after-completion)
		 (const :tag "Never" nil)
		 (other :tag "Always" t)))

;;; From minibuffer.el

(defun internal-complete-buffer-except (&optional buffer)
  "Perform completion on all buffers excluding BUFFER.
BUFFER nil or omitted means use the current buffer.
Like `internal-complete-buffer', but removes BUFFER from the completion list."
  (let ((except (if (stringp buffer) buffer (buffer-name buffer))))
    (apply-partially #'completion-table-with-predicate
		     #'internal-complete-buffer
		     (lambda (name)
		       (not (equal (if (consp name) (car name) name) except)))
		     nil)))

;;; From simple.el

(defun get-scratch-buffer-create ()
  "Return the *scratch* buffer, creating a new one if needed."
  (or (get-buffer "*scratch*")
      (let ((scratch (get-buffer-create "*scratch*")))
        ;; Don't touch the buffer contents or mode unless we know that
        ;; we just created it.
        (with-current-buffer scratch
          (when initial-scratch-message
            (insert (substitute-command-keys initial-scratch-message))
            (set-buffer-modified-p nil))
          (funcall initial-major-mode)
          (when (eq initial-major-mode 'lisp-interaction-mode)
            (setq-local trusted-content :all)))
        scratch)))

;;; From custom.el

(defun custom--standard-value (variable)
  "Return the standard value of VARIABLE."
  (eval (car (get variable 'standard-value)) t))

;;; From simple.el

(defun minibuffer-default-add-completions ()
  "Return a list of all completions without the default value.
This function is used to add all elements of the completion table to
the end of the list of defaults just after the default value.
If you don't want to add initial completions to the default value,
use either `minibuffer-setup-hook' or `minibuffer-with-setup-hook'
to set the value of `minibuffer-default-add-function' to nil."
  (let ((def minibuffer-default)
        ;; Avoid some popular completions with undefined order
        (all (unless (memq minibuffer-completion-table
                           `(help--symbol-completion-table ,obarray))
               (all-completions ""
                                minibuffer-completion-table
                                minibuffer-completion-predicate))))
    (if (listp def)
	(append def all)
      (cons def (delete def all)))))

;;; From replace.el

(defun read-regexp-case-fold-search (regexp)
  "Return the value for `case-fold-search' based on REGEXP and current settings.
REGEXP is a string as returned by `read-regexp'."
  (let ((fold (get-text-property 0 'case-fold regexp)))
    (cond
     ((eq fold 'fold) t)
     ((eq fold 'inhibit-fold) nil)
     (t case-fold-search))))

;;; From simple.el

(defun prefix-command-preserve-state ()
  "Pass the current prefix command state to the next command.
Should be called by all prefix commands.
Runs `prefix-command-preserve-state-hook'."
  (run-hooks 'prefix-command-preserve-state-hook)
  ;; If the current command is a prefix command, we don't want the next (real)
  ;; command to have `last-command' set to, say, `universal-argument'.
  (setq this-command last-command)
  (setq real-this-command real-last-command)
  (prefix-command-update))

;;; From files.el

(defun file-chase-links (filename &optional limit)
  "Chase links in FILENAME until a name that is not a link.
Unlike `file-truename', this does not check whether a parent
directory name is a symbolic link.
If the optional argument LIMIT is a number,
it means chase no more than that many links and then stop."
  (let (tem (newname filename)
	    (count 0))
    (while (and (or (null limit) (< count limit))
		(setq tem (file-symlink-p newname)))
      (save-match-data
	(if (and (null limit) (= count 100))
	    (error "Apparent cycle of symbolic links for %s" filename))
	;; In the context of a link, `//' doesn't mean what Emacs thinks.
	(while (string-match "//+" tem)
	  (setq tem (replace-match "/" nil nil tem)))
	;; Handle `..' by hand, since it needs to work in the
	;; target of any directory symlink.
	;; This code is not quite complete; it does not handle
	;; embedded .. in some cases such as ./../foo and foo/bar/../../../lose.
	(while (string-match "\\`\\.\\./" tem)
	  (setq tem (substring tem 3))
	  (setq newname (expand-file-name newname))
	  ;; Chase links in the default dir of the symlink.
	  (setq newname
		(file-chase-links
		 (directory-file-name (file-name-directory newname))))
	  ;; Now find the parent of that dir.
	  (setq newname (file-name-directory newname)))
	(setq newname (files--splice-dirname-file (file-name-directory newname)
						  tem))
	(setq count (1+ count))))
    newname))

(defcustom major-mode-remap-alist nil
  "Alist mapping file-specified modes to alternative modes.
Each entry is of the form (MODE . FUNCTION) which means that in place
of activating the major mode MODE (specified via something like
`auto-mode-alist', file-local variables, ...) we actually call FUNCTION
instead.
FUNCTION is typically a major mode which \"does the same thing\" as
MODE, but can also be nil to hide other entries (either in this var or
in `major-mode-remap-defaults') and means that we should call MODE."
  :type '(alist
          :tag "Remappings"
          :key-type (symbol :tag "From major mode")
          :value-type (function :tag "To mode (or function)")))

(defvar major-mode-remap-defaults nil
  "Alist mapping file-specified modes to alternative modes.
This works like `major-mode-remap-alist' except it has lower priority
and it is meant to be modified by packages rather than users.")

(defun major-mode-remap (mode)
  "Return the function to use to enable MODE."
  (or (cdr (or (assq mode major-mode-remap-alist)
               (assq mode major-mode-remap-defaults)))
      mode))

(defun set-auto-mode-0 (mode &optional keep-mode-if-same)
  "Apply MODE and return it.
If optional arg KEEP-MODE-IF-SAME is non-nil, MODE is chased of
any aliases and compared to current major mode.  If they are the
same, do nothing and return `:keep'.
Return nil if MODE could not be applied."
  (when mode
    (if (and keep-mode-if-same
	     (or (eq (indirect-function mode)
		     (indirect-function major-mode))
		 (and set-auto-mode--last
		      (eq mode (car set-auto-mode--last))
		      (eq major-mode (cdr set-auto-mode--last)))))
	:keep
      (let ((modefun (major-mode-remap mode)))
        (if (not (functionp modefun))
            (progn
              (message "Ignoring unknown mode `%s'%s" mode
                       (if (eq mode modefun) ""
                         (format " (remapped to `%S')" modefun)))
              nil)
          (funcall modefun)
          (unless (or (eq mode major-mode) ;`set-auto-mode--last' is overkill.
                      ;; `modefun' is something like a minor mode.
                      (local-variable-p 'set-auto-mode--last))
            (setq set-auto-mode--last (cons mode major-mode)))
          mode)))))

(defun set-auto-mode-1 ()
  "Find the -*- spec in the buffer.
Call with point at the place to start searching from.
If one is found, set point to the beginning and return the position
of the end.  Otherwise, return nil; may change point.
The variable `inhibit-local-variables-regexps' can cause a -*- spec to
be ignored; but `enable-local-variables' and `local-enable-local-variables'
have no effect."
  (let (beg end)
    (and
     ;; Don't look for -*- if this file name matches any
     ;; of the regexps in inhibit-local-variables-regexps.
     (not (inhibit-local-variables-p))
     (search-forward "-*-" (line-end-position
                            ;; If the file begins with "#!"  (exec
                            ;; interpreter magic), look for mode frobs
                            ;; in the first two lines.  You cannot
                            ;; necessarily put them in the first line
                            ;; of such a file without screwing up the
                            ;; interpreter invocation.  The same holds
                            ;; for '\" in man pages (preprocessor
                            ;; magic for the `man' program).
                            (and (looking-at file-auto-mode-skip) 2))
                     t)
     (progn
       (skip-chars-forward " \t")
       (setq beg (point))
       (search-forward "-*-" (line-end-position) t))
     (progn
       (forward-char -3)
       (skip-chars-backward " \t")
       (setq end (point))
       (setq beg (min beg end))
       (goto-char beg)
       end))))

(defun file-name-sans-versions (name &optional keep-backup-version)
  "Return file NAME sans backup versions or strings.
This is a separate procedure so your site-init or startup file can
redefine it.
If the optional argument KEEP-BACKUP-VERSION is non-nil,
we do not remove backup version numbers, only true file version numbers.
See `file-name-version-regexp' for what constitutes backup versions
and version strings."
  (let ((handler (find-file-name-handler name 'file-name-sans-versions)))
    (if handler
	(funcall handler 'file-name-sans-versions name keep-backup-version)
      (substring name 0
		 (unless keep-backup-version
                   (string-match (concat file-name-version-regexp "\\'")
                                 name))))))

(defvar file-auto-mode-skip "^\\(#!\\|'\\\\\"\\)"
  "Regexp of lines to skip when looking for file-local settings.
If the first line matches this regular expression, then the -*-...-*- file-
local settings will be consulted on the second line instead of the first.")

(defvar-local set-auto-mode--last nil
  "Remember the mode we have set via `set-auto-mode-0'.")


;;; From files.el

(defun files--buffers-needing-to-be-saved (pred)
  "Return a list of buffers to save according to PRED.
See `save-some-buffers' for PRED values."
  (let ((buffers
         (mapcar (lambda (buffer)
                   (if
                       ;; Note that killing some buffers may kill others via
                       ;; hooks (e.g. Rmail and its viewing buffer).
                       (and (buffer-live-p buffer)
	                    (buffer-modified-p buffer)
                            (not (buffer-base-buffer buffer))
                            (or
                             (buffer-file-name buffer)
                             (with-current-buffer buffer
                               (or (eq buffer-offer-save 'always)
                                   (and pred buffer-offer-save
                                        (> (buffer-size) 0)))))
                            (or (not (functionp pred))
                                (with-current-buffer buffer
                                  (funcall pred))))
                       buffer))
                 (buffer-list))))
    (delq nil buffers)))

(defun files--message (format &rest args)
  "Like `message', except sometimes don't show the message text.
If the variable `save-silently' is non-nil, the message will not
be visible in the echo area."
  (apply #'message format args)
  (when save-silently (message nil)))

;;; From minibuffer.el

(defun delete-minibuffer-contents ()
  "Delete all user input in a minibuffer.
If the current buffer is not a minibuffer, erase its entire contents."
  (interactive)
  ;; We used to do `delete-field' here, but when file name shadowing
  ;; is on, the field doesn't cover the entire minibuffer contents.
  (delete-region (minibuffer-prompt-end) (point-max)))

;;; From subr.el

(defun always (&rest _arguments)
  "Ignore ARGUMENTS, do nothing, and return t.
This function accepts any number of arguments in ARGUMENTS.
Also see `ignore'."
  (declare (pure t) (side-effect-free error-free))
  t)


;;; More that is written in C in Emacs

(defun scroll-up (&optional arg)
  "Scroll text of selected window upward ARG lines, or a screenful."
  (interactive "^P")
  (scroll-up-command arg))
(defun scroll-down (&optional arg)
  "Scroll text of selected window down ARG lines, or a screenful."
  (interactive "^P")
  (scroll-down-command arg))
(defun debug (&rest args)
  "Stop with a backtrace."
  (error "Entering debugger: %S" args))
(defun help () (interactive) (help-for-help))
(defun minibuffer-message (message &rest args)
  "Display MESSAGE, formatted with ARGS, in the echo area."
  (message "%s" (if args (apply #'format-message message args) message)))
(defun substitute-in-file-name (filename)
  "Substitute environment variables referred to in FILENAME.
Text up to the last `//' or `/~' is dropped."
  (let ((name (replace-regexp-in-string
               "\\$\\(\\$\\|{\\([^}]+\\)}\\|\\([A-Za-z0-9_]+\\)\\)"
               (lambda (text)
                 (if (equal text "$$") "$"
                   (let ((variable (string-trim text "\\${?" "}")))
                     (or (getenv variable)
                         (error "Substituting nonexistent environment variable: %s"
                                variable)))))
               filename t t)))
    (while (string-match "\\`.*/\\(/\\|~\\)" name)
      (setq name (substring name (match-beginning 1))))
    name))
(defun time-convert (time &optional form)
  "Convert TIME to FORM: `integer', `list' or a number of ticks per second."
  (let ((seconds (float-time time)))
    (cond ((eq form 'integer) (floor seconds))
          ((eq form 'list) (let ((whole (floor seconds)))
                             (list (/ whole 65536) (mod whole 65536)
                                   (floor (* 1000000 (- seconds whole))) 0)))
          ((integerp form) (cons (floor (* seconds form)) form))
          (t (cons (floor (* seconds 1000000)) 1000000)))))
(defun byte-to-string (byte) "Return a string of the single BYTE." (string byte))
(defun class-name (class) class)
(defun system-users () "Return the names of the users." (list (user-login-name)))
(defun locate-file-internal (filename path &optional suffixes predicate)
  "Search for FILENAME through PATH, with each of SUFFIXES."
  (let ((found nil))
    (dolist (directory path)
      (dolist (suffix (or suffixes '("")))
        (let ((file (expand-file-name (concat filename suffix) directory)))
          (when (and (not found)
                     (cond ((integerp predicate)
                            (and (file-exists-p file) (not (file-directory-p file))
                                 (or (/= predicate 1) (file-executable-p file))))
                           (predicate (funcall predicate file))
                           (t (and (file-readable-p file)
                                   (not (file-directory-p file))))))
            (setq found file)))))
    found))
(defun replace-region-contents (beg end source &rest _)
  "Replace the text from BEG to END with SOURCE, a string, buffer or function."
  (let ((text (cond ((stringp source) source)
                    ((bufferp source) (with-current-buffer source (buffer-string)))
                    (t (save-restriction (narrow-to-region beg end) (funcall source))))))
    (unless (equal text (buffer-substring beg end))
      (save-excursion (goto-char beg) (delete-region beg end) (insert text)))))
(defun command-line-normalize-file-name (file)
  "Collapse multiple slashes to one, to handle non-Emacs file names."
  (replace-regexp-in-string "//+" "/" file))
(defun window-pixel-edges (&optional window) (window--edges window))
(defun window-font-width (&optional _window _face)
  "Return the width of a character in pixels."
  (/ (frame-pixel-width) (max 1 (frame-width))))
(defun window-font-height (&optional _window _face)
  "Return the height of a line in pixels."
  (/ (frame-pixel-height) (max 1 (frame-height))))
(defun line-number-display-width (&optional _pixelwise) 0)
(defun window-indirect-buffer-p (&rest _) nil)
(defun make-indirect-buffer (&rest _) (error "There are no indirect buffers here"))
(defun font-lock-defontify () nil)
(defun prefix-command-update () nil)
(defun shorthands-to-longhand (name &rest _) name)
(defun match-data--translate (n)
  "Add N to the positions of the match data."
  (set-match-data (mapcar (lambda (at) (and at (+ at n))) (match-data))))
(defun open-network-stream (&rest _) (error "There are no network connections here"))
(defun time-stamp () nil)
(defun change-log-mode () (interactive) (text-mode))
(defun customize-dirlocals (&rest _)
  (find-file (expand-file-name ".dir-locals.el" default-directory)))
(defun custom-initialize-reset (symbol exp) (set-default symbol (eval exp t)))
(defun custom-initialize-delay (symbol exp) (set-default symbol (eval exp t)))
(defun custom-autoload (&rest _) nil)
(defun pulse-momentary-highlight-region (start end &optional face)
  "Highlight between START and END for a moment."
  (unless noninteractive
    (let ((overlay (make-overlay start end)))
      (overlay-put overlay 'face (or face 'next-error))
      (run-with-timer 0.5 nil #'delete-overlay overlay))))
(defun pulse-momentary-highlight-one-line (&optional point face)
  "Highlight the line of POINT for a moment."
  (save-excursion
    (when point (goto-char point))
    (pulse-momentary-highlight-region (line-beginning-position)
                                      (min (point-max) (1+ (line-end-position)))
                                      face)))
(defun read-passwd (prompt &optional confirm default)
  "Read a password, prompting with PROMPT, and return it."
  (let ((password "") (done nil))
    (while (not done)
      (let ((char (read-char (concat prompt (make-string (length password) ?*)))))
        (cond ((memq char '(?\r ?\n)) (setq done t))
              ((memq char '(?\b 127))
               (setq password (substring password 0 (max 0 (1- (length password))))))
              ((eq char ?\C-u) (setq password ""))
              (t (setq password (concat password (string char)))))))
    (cond ((and (equal password "") default) default)
          ((and confirm (not (equal password (read-passwd
                                              (if (stringp confirm) confirm
                                                "Confirm password: ")))))
           (message "Password not repeated accurately; please start over")
           (sit-for 1)
           (read-passwd prompt confirm default))
          (t password))))
(defvar help-form nil)
(defvar small-temporary-file-directory nil)
(defvar completion-regexp-list nil)
(defvar bidi-paragraph-direction 'left-to-right)
(defvar bidi-display-reordering nil)
(defvar inhibit-compacting-font-caches t)
(defvar max-lisp-eval-depth 1600)
(defvar icon-title-format nil)
(defvar debugger 'debug)
(defvar read-circle t)
(defvar print-escape-newlines nil)
(defvar write-file-hooks nil)
(defvar real-this-command nil)
(defvar real-last-command nil)
(defvar quit-flag nil)
(defvar overflow-newline-into-fringe t)
(defvar locale-coding-system 'utf-8-unix)
(defvar enable-multibyte-characters t)
(defvar parse-sexp-lookup-properties nil)
(defvar path-separator ":")
(defvar history-delete-duplicates nil)
(defvar prefix-command-preserve-state-hook nil)
(defvar obarray t)
(defvar trusted-content nil)
(defvar initial-scratch-message nil)
(defvar deactivate-mark-hook nil)
(defvar activate-mark-hook nil)
(defvar current-load-list nil)
(defvar macroexp--warned nil)
(defvar buffer-file-truename nil)
(defvar minibuffer-history-variable 'minibuffer-history)

;;; From files.el

(defun locate-file (filename path &optional suffixes predicate)
  "Search for FILENAME through PATH.
If found, return the absolute file name of FILENAME; otherwise
return nil.
PATH should be a list of directories to look in, like the lists in
`exec-path' or `load-path'.
If SUFFIXES is non-nil, it should be a list of suffixes to append to
file name when searching.  If SUFFIXES is nil, it is equivalent to (\"\").
Use (\"/\") to disable PATH search, but still try the suffixes in SUFFIXES.
If non-nil, PREDICATE is used instead of `file-readable-p'.

This function will normally skip directories, so if you want it to find
directories, make sure the PREDICATE function returns `dir-ok' for them.

PREDICATE can also be an integer to pass to the `access' system call,
in which case file name handlers are ignored.  This usage is deprecated.
For compatibility, PREDICATE can also be one of the symbols
`executable', `readable', `writable', or `exists', or a list of
one or more of those symbols."
  (if (and predicate (symbolp predicate) (not (functionp predicate)))
      (setq predicate (list predicate)))
  (when (and (consp predicate) (not (functionp predicate)))
    (setq predicate
	  (logior (if (memq 'executable predicate) 1 0)
		  (if (memq 'writable predicate) 2 0)
		  (if (memq 'readable predicate) 4 0))))
  (locate-file-internal filename path suffixes predicate))

(defun locate-file-completion-table (dirs suffixes string pred action)
  "Do completion for file names passed to `locate-file'."
  (cond
   ((file-name-absolute-p string)
    ;; FIXME: maybe we should use completion-file-name-table instead,
    ;; tho at least for `load', the arg is passed through
    ;; substitute-in-file-name for historical reasons.
    (read-file-name-internal string pred action))
   ((eq (car-safe action) 'boundaries)
    (let ((suffix (cdr action)))
      `(boundaries
        ,(length (file-name-directory string))
        ,@(let ((x (file-name-directory suffix)))
            (if x (1- (length x)) (length suffix))))))
   (t
    (let ((names '())
          ;; If we have files like "foo.el" and "foo.elc", we could load one of
          ;; them with "foo.el", "foo.elc", or "foo", where just "foo" is the
          ;; preferred way.  So if we list all 3, that gives a lot of redundant
          ;; entries for the poor soul looking just for "foo".  OTOH, sometimes
          ;; the user does want to pay attention to the extension.  We try to
          ;; diffuse this tension by stripping the suffix, except when the
          ;; result is a single element (i.e. usually we list only "foo" unless
          ;; it's the only remaining element in the list, in which case we do
          ;; list "foo", "foo.elc" and "foo.el").
          (fullnames '())
	  (suffix (concat (regexp-opt suffixes t) "\\'"))
	  (string-dir (file-name-directory string))
          (string-file (file-name-nondirectory string)))
      (dolist (dir dirs)
        (unless dir
          (setq dir default-directory))
        (if string-dir (setq dir (expand-file-name string-dir dir)))
        (when (file-directory-p dir)
          (dolist (file (file-name-all-completions
                         string-file dir))
            (if (not (string-match suffix file))
                (push file names)
              (push file fullnames)
              (push (substring file 0 (match-beginning 0)) names)))))
      ;; Switching from names to names+fullnames creates a non-monotonicity
      ;; which can cause problems with things like partial-completion.
      ;; To minimize the problem, filter out completion-regexp-list, so that
      ;; M-x load-library RET t/x.e TAB finds some files.  Also remove elements
      ;; from `names' that matched `string' only when they still had
      ;; their suffix.
      (setq names (all-completions string-file names))
      ;; Remove duplicates of the first element, so that we can easily check
      ;; if `names' really contains only a single element.
      (when (cdr names) (setcdr names (delete (car names) (cdr names))))
      (unless (cdr names)
        ;; There's no more than one matching non-suffixed element, so expand
        ;; the list by adding the suffixed elements as well.
        (setq names (nconc names fullnames)))
      (completion-table-with-context
       string-dir names string-file pred action)))))

;;; From subr.el

(defsubst string-equal-ignore-case (string1 string2)
  "Compare STRING1 and STRING2 case-insensitively.
Upper-case and lower-case letters are treated as equal.
Unibyte strings are converted to multibyte for comparison.

See also `string-equal'."
  (declare (side-effect-free t))
  (eq t (compare-strings string1 0 nil string2 0 nil t)))

;;; From international/mule-cmds.el

(defun char-to-name (char)
  "Return the Unicode name for CHAR, if it has one, else nil.
Return nil if CHAR is not a character."
  (and (characterp char)
       (or (get-char-code-property char 'name)
           (get-char-code-property char 'old-name))))

;;; From help.el

(defun help--key-description-fontified (keys &optional prefix)
  "Like `key-description' but add face for \"*Help*\" buffers.
KEYS is the return value of `(where-is-internal \\='foo-cmd nil t)'.
Return nil if KEYS is nil."
  (when keys
    ;; We add both the `font-lock-face' and `face' properties here, as this
    ;; seems to be the only way to get this to work reliably in any
    ;; buffer.
    (propertize (key-description keys prefix)
                'font-lock-face 'help-key-binding
                'face 'help-key-binding)))

;;; From files.el

(defun files--splice-dirname-file (dirname file)
  "Splice DIRNAME to FILE like the operating system would.
If FILE is relative, return DIRNAME concatenated to FILE.
Otherwise return FILE, quoted as needed if DIRNAME and FILE have
different file name handlers; although this quoting is dubious if
DIRNAME is magic, it is not clear what would be better.  This
function differs from `expand-file-name' in that DIRNAME must be
a directory name and leading `~' and `/:' are not special in
FILE."
  (let ((unquoted (if (files--name-absolute-system-p file)
		      file
		    (concat dirname file))))
    (if (eq (find-file-name-handler dirname 'file-symlink-p)
	    (find-file-name-handler unquoted 'file-symlink-p))
	unquoted
      (let (file-name-handler-alist) (file-name-quote unquoted)))))

(defcustom buffer-offer-save nil
  "Non-nil in a buffer means always offer to save buffer on exiting Emacs.
Do so even if the buffer is not visiting a file.
Automatically local in all buffers.

Set to the symbol `always' to offer to save buffer whenever
`save-some-buffers' is called.

Note that this option has no effect on `kill-buffer';
if you want to control what happens when a buffer is killed,
use `kill-buffer-query-functions'."
  :type '(choice (const :tag "Never" nil)
                 (const :tag "On Emacs exit" t)
                 (const :tag "Whenever save-some-buffers is called" always))
  :local 'permanent
  :group 'backup)

(defvar file-name-version-regexp
  "\\(?:~\\|\\.~[-[:alnum:]:#@^._]+\\(?:~[[:digit:]]+\\)?~\\)"
  ;; The last ~[[:digit:]]+ matches relative versions in git,
  ;; e.g. `foo.js.~HEAD~1~'.
  "Regular expression matching the backup/version part of a file name.
Used by `file-name-sans-versions'.")

(defvar save-silently nil
  "If non-nil, avoid messages when saving files.
Error-related messages will still be printed, but all other
messages will not.")

;;; From simple.el

(defvar region-insert-function
  (lambda (lines)
    (let ((first t))
      (while lines
        (or first
            (insert ?\n))
        (insert-for-yank (car lines))
        (setq lines (cdr lines)
              first nil))))
  "Function to insert the region's content.
Called with one argument LINES.
Insert the region as a list of lines.")

;;; From env.el

(defvar read-envvar-name-history nil)

(defconst env--substitute-vars-regexp
  "\\$\\(?:\\(?1:[[:alnum:]_]+\\)\\|{\\(?1:[^{}]+\\)}\\|\\$\\)")

;;; From emacs-lisp/macroexp.el

(defun macroexp-compiling-p ()
  "Return non-nil if we're macroexpanding for the compiler."
  ;; FIXME: ¡¡Major Ugly Hack!! To determine whether the output of this
  ;; macro-expansion will be processed by the byte-compiler, we check
  ;; circumstantial evidence.
  (member '(declare-function . byte-compile-macroexpand-declare-function)
          macroexpand-all-environment))

(defun macroexp--maxsize (exp size)
  (cond ((< size 0) size)
        ((symbolp exp) (1- size))
        ((stringp exp) (- size (/ (length exp) 16)))
        ((vectorp exp)
         (dotimes (i (length exp))
           (setq size (macroexp--maxsize (aref exp i) size)))
         (1- size))
        ((consp exp)
         ;; We could try to be more clever with quote&function,
         ;; but it is difficult to do so correctly, and it's not obvious that
         ;; it would be worth the effort.
         (dolist (e exp)
           (setq size (macroexp--maxsize e size)))
         (1- size))
        (t -1)))

(defun macroexp--warn-wrap (arg msg form category)
  (let ((when-compiled
	 (lambda ()
           (when (if (consp category)
                     (apply #'byte-compile-warning-enabled-p category)
                   (byte-compile-warning-enabled-p category))
             (byte-compile-warn-x arg "%s" msg)))))
    `(progn
       (macroexp--funcall-if-compiled ',when-compiled)
       ,form)))


;;; Version control, which is always Git

(defun vc-responsible-backend (file &optional no-error)
  "Return the name of a backend system that is responsible for FILE."
  (cond ((vc--git-root file) 'Git)
        ((not no-error) (error "No VC backend is responsible for %s" file))))
(defun vc-backend (file) (and file (vc-responsible-backend file t)))
(defun vc-registered (file) (vc-backend file))
(defun vc-root-dir (&optional _backend) (vc--git-root))
(defun vc-git-root (file) (vc--git-root file))
(defun vc-call-backend (backend function &rest args)
  "Call for BACKEND the implementation of FUNCTION with ARGS."
  (let ((own (intern-soft (format "vc-%s-%s" (downcase (symbol-name backend))
                                  function)))
        (default (intern-soft (format "vc-default-%s" function))))
    (cond ((and own (fboundp own)) (apply own args))
          ((and default (fboundp default)) (apply default backend args))
          (t (error "Sorry, %s is not implemented for %s" function backend)))))
(defun vc-git-mode-line-string (_file) "Git")
(defun vc-git-command (buffer okstatus file-or-list &rest flags)
  "Run git with FLAGS and the files FILE-OR-LIST; its output goes to BUFFER.
A status above OKSTATUS is an error, unless that is t."
  (let* ((files (if (listp file-or-list) file-or-list (list file-or-list)))
         (status nil)
         (text (with-temp-buffer
                 (setq status (apply #'call-process vc-git-program nil t nil
                                     "--no-pager" (append flags files)))
                 (buffer-string))))
    (when (and (integerp okstatus) (not (and (integerp status) (<= status okstatus))))
      (error "Failed (status %s): git %s: %s" status (string-join flags " ") text))
    (if (or (bufferp buffer) (stringp buffer))
        (with-current-buffer (get-buffer-create buffer) (insert text))
      (princ text))
    status))
(defvar vc-git-program "git")
(defun vc-git--program-version () "2.40")
(defvar vc--file-properties (make-hash-table :test 'equal))
(defun vc-file-setprop (file property value)
  "Set per-file VC PROPERTY for FILE to VALUE."
  (puthash (cons (expand-file-name file) property) value vc--file-properties)
  value)
(defun vc-file-getprop (file property)
  "Get per-file VC PROPERTY for FILE."
  (gethash (cons (expand-file-name file) property) vc--file-properties))
(defun vc-file-clearprops (_file) nil)

;;; Keymaps

(defvar minor-mode-map-alist nil
  "Alist of keymaps to use for minor modes: (VARIABLE . KEYMAP).
Keys typed are checked against KEYMAP if VARIABLE's value is non-nil.")
(defvar minor-mode-overriding-map-alist nil
  "Alist of keymaps to use for minor modes, in current major mode.")
(make-variable-buffer-local 'minor-mode-overriding-map-alist)
(defvar emulation-mode-map-alists nil
  "List of keymap alists to use for emulation modes.")
(defvar overriding-local-map nil "Keymap that comes before the others.")
(defvar overriding-terminal-local-map nil
  "Keymap, or list of keymaps, that come before all others.")
(defvar overriding-local-map-menu-flag nil)
(defvar minibuffer-local-map (make-sparse-keymap)
  "Keymap to use when reading from the minibuffer, before its usual keys.")
(defvar minibuffer-local-completion-map (make-sparse-keymap))
(defvar minibuffer-local-must-match-map (make-sparse-keymap))
(defvar minibuffer-local-filename-completion-map (make-sparse-keymap))
(defvar minibuffer-local-ns-map (make-sparse-keymap))
(defvar minibuffer-local-isearch-map (make-sparse-keymap))
(defvar read-expression-map (make-sparse-keymap))
(defvar minibuffer--keymap nil
  "The keymap given to `read-from-minibuffer' for the reading that goes on.")

(defun minibuffer--keymaps ()
  "Return the keymaps to look at first in the minibuffer."
  (if (and minibuffer--keymap (not (eq minibuffer--keymap minibuffer-local-map)))
      (list minibuffer--keymap minibuffer-local-map)
    (list minibuffer-local-map)))

(defun elisp--read-from-minibuffer (prompt &optional initial keymap read hist
                                           default inherit)
  "Read a string from the minibuffer, prompting with string PROMPT.
The arguments are those of `read-from-minibuffer' in Emacs."
  (let* ((minibuffer--keymap keymap)
         (minibuffer-default default)
         (text (minibuffer--read prompt (if (consp initial) (car initial) initial)
                                 (if (consp hist) (car hist) hist))))
    (if (not read) text
      (car (read-from-string
            (if (and (equal text "") default)
                (if (consp default) (car default) default)
              text))))))
(defvar minibuffer-default nil
  "Default value(s) for the minibuffer: what \\[next-history-element] gives.")

(defun elisp--with-setup-hook (function body)
  "Call BODY with FUNCTION in `minibuffer-setup-hook' for the next reading."
  (let* ((append (eq (car-safe function) :append))
         (function (if append (cadr function) function))
         (hook nil))
    (setq hook (lambda ()
                 (remove-hook 'minibuffer-setup-hook hook)
                 (funcall function)))
    (unwind-protect
        (progn (add-hook 'minibuffer-setup-hook hook append)
               (funcall body))
      (remove-hook 'minibuffer-setup-hook hook))))

(defun set-transient-map (map &optional keep-pred on-exit message timeout)
  "Set MAP as a temporary keymap taking precedence over other keymaps.
It is used for one key, or while KEEP-PRED, t for the keys in MAP or a
function, says so; then ON-EXIT is called.  MESSAGE is shown meanwhile, and
TIMEOUT is a number of idle seconds after which it ends."
  (let ((check nil) (exit nil) (timer nil))
    (setq exit
          (lambda ()
            (setq overriding-terminal-local-map
                  (delq map overriding-terminal-local-map))
            (remove-hook 'pre-command-hook check)
            (when timer (cancel-timer timer))
            (when message (message ""))
            (when on-exit (funcall on-exit))))
    (setq check
          (lambda ()
            (unless (cond ((null keep-pred) nil)
                          ((eq keep-pred t)
                           (let ((bound (lookup-key map (this-command-keys))))
                             (and bound (eq bound this-command))))
                          (t (funcall keep-pred)))
              (funcall exit))))
    (when message (message "%s" (if (stringp message) message "Repeat")))
    (add-hook 'pre-command-hook check)
    (setq overriding-terminal-local-map
          (cons map (delq map (if (listp overriding-terminal-local-map)
                                  overriding-terminal-local-map
                                (list overriding-terminal-local-map)))))
    (when timeout (setq timer (run-with-idle-timer timeout nil exit)))
    exit))

;;; Events and commands

(defvar unread-command-events nil)
(defvar enable-recursive-minibuffers nil)
(defvar inhibit-message nil "Non-nil means calls to `message' are not displayed.")
(defun read-key--event (name)
  "Return the event that the key NAME, as `kbd' writes it, is in Emacs."
  (let ((special (assoc name '(("SPC" . 32) ("RET" . 13) ("TAB" . 9) ("DEL" . 127)
                               ("ESC" . 27) ("<return>" . 13) ("<tab>" . 9)
                               ("<escape>" . 27) ("<backspace>" . 127)))))
    (cond (special (cdr special))
          ((= (length name) 1) (aref name 0))
          ((string-match "\\`<\\(.*\\)>\\'" name) (intern (match-string 1 name)))
          ((string-match "\\`C-\\([a-z@_^\\\\]\\|]\\|\\[\\)\\'" name)
           (logand (aref (match-string 1 name) 0) 31))
          ((string-match "\\`C-\\(.\\)\\'" name)
           (+ (aref (match-string 1 name) 0) 67108864))
          ((string-match "\\`M-\\(.+\\)\\'" name)
           (let ((key (read-key--event (match-string 1 name))))
             (if (integerp key) (+ key 134217728) (intern (concat "M-" (symbol-name key))))))
          (t (intern (replace-regexp-in-string "[<>]" "" name))))))
(defun read-key (&optional prompt _disable-fallbacks)
  "Read a key from the keyboard, and return it as an event."
  (read-key--event (read-key--notation prompt)))
(defun read-event (&optional prompt _inherit _seconds)
  "Read an event from the input stream."
  (read-key prompt))
(defun read-key-sequence-vector (prompt &rest _)
  "Like `read-key-sequence' but always return a vector."
  (vconcat (read-key-sequence prompt)))
(defun this-command-keys-vector () (vconcat (this-command-keys)))
(defun posn-at-point (&optional pos window) (list window pos))
(defun keymap-read-only-bind (binding) binding)
(defun tool-bar-local-item (&rest _) nil)
(defun tool-bar-local-item-from-menu (&rest _) nil)
(defvar tool-bar-map nil "There is no tool bar.")
(defun defvaralias (new-alias base-variable &optional _docstring)
  "Make NEW-ALIAS a variable with the present value of BASE-VARIABLE."
  (when (and (boundp base-variable) (not (boundp new-alias)))
    (set new-alias (symbol-value base-variable)))
  base-variable)
(defun send-string (process string) (process-send-string process string))
(defun lwarn (type level message &rest args)
  "Display a warning message made from (format-message MESSAGE ARGS...)."
  (message "%s (%s): %s" (capitalize (format "%s" (or level 'warning))) type
           (apply #'format-message message args)))
(defun display-warning (type message &optional level _buffer-name)
  "Display a warning message, MESSAGE."
  (lwarn type level "%s" message))
(defun connection-local-value (value &optional _application) value)

;;; Wrapper hooks

(defun elisp--run-wrappers (functions global arguments body)
  "Call the first of FUNCTIONS, giving it a function that runs the rest.
At the end that calls BODY with ARGUMENTS."
  (cond ((null functions) (apply body arguments))
        ((eq (car functions) t)
         (elisp--run-wrappers (append global (cdr functions)) nil arguments body))
        (t (apply (car functions)
                  (lambda (&rest arguments)
                    (elisp--run-wrappers (cdr functions) global arguments body))
                  arguments))))
(defmacro subr--with-wrapper-hook-no-warnings (hook args &rest body)
  "Run BODY, using wrapper functions from HOOK with additional ARGS."
  `(elisp--run-wrappers ,hook
                        (and (local-variable-p ',hook) (default-value ',hook))
                        (list ,@args) (lambda ,args ,@body)))
(defmacro with-wrapper-hook (hook args &rest body)
  "Run BODY, using wrapper functions from HOOK with additional ARGS."
  `(subr--with-wrapper-hook-no-warnings ,hook ,args ,@body))

;;; Generators
;;
;; The body runs once, up to the end, when the first value is wanted.

(defvar iter--values nil "What the running generator has yielded, reversed.")
(define-error 'iter-end-of-sequence "Iteration terminated"
              '(error))
(defmacro iter-lambda (arglist &rest body)
  "Return a lambda generator, with ARGLIST and BODY."
  `(lambda ,arglist (iter--make (lambda () ,@body))))
(defmacro iter-defun (name arglist &rest body)
  "Creates a generator NAME, a function that returns an iterator."
  `(defun ,name ,arglist (iter--make (lambda () ,@body))))
(defun iter-yield (value)
  "When used inside a generator, yield control to caller, giving VALUE."
  (setq iter--values (cons value iter--values))
  nil)
(defun iter--make (function)
  (let ((values nil) (started nil))
    (lambda (operation _)
      (unless started
        (setq started t)
        (let ((iter--values nil))
          (funcall function)
          (setq values (nreverse iter--values))))
      (cond ((eq operation :close) (setq values nil))
            ((null values) (signal 'iter-end-of-sequence nil))
            (t (prog1 (car values) (setq values (cdr values))))))))
(defun iter-yield-from (iterator)
  "Yield the values of ITERATOR."
  (condition-case nil
      (while t (iter-yield (iter-next iterator)))
    (iter-end-of-sequence nil)))
(defun iter-next (iterator &optional yield-result)
  "Extract a value from an iterator."
  (funcall iterator :next yield-result))
(defun iter-close (iterator)
  "Terminate an iterator early."
  (funcall iterator :close nil))
(defmacro iter-do (binding &rest body)
  "Loop over values from an iterator: BINDING is (VAR ITERATOR)."
  `(let ((iterator-- ,(nth 1 binding)) (more-- t) (,(car binding) nil))
     (while more--
       (condition-case nil
           (setq ,(car binding) (iter-next iterator--))
         (iter-end-of-sequence (setq more-- nil)))
       (when more-- ,@body))))

;;; From subr.el

(defun version-to-list (ver)
  "Convert version string VER into a list of integers.

The version syntax is given by the following EBNF:

   VERSION ::= NUMBER ( SEPARATOR NUMBER )*.

   NUMBER ::= (0|1|2|3|4|5|6|7|8|9)+.

   SEPARATOR ::= `version-separator' (which see)
	       | `version-regexp-alist' (which see).

The NUMBER part is optional if SEPARATOR is a match for an element
in `version-regexp-alist'.

Examples of valid version syntax:

   1.0pre2   1.0.7.5   22.8beta3   0.9alpha1   6.9.30Beta   2.4.snapshot   .5

Examples of invalid version syntax:

   1.0prepre2   1.0..7.5   22.8X3   alpha3.2

Examples of version conversion:

   Version String    Version as a List of Integers
   \".5\"              (0 5)
   \"0.9 alpha\"       (0  9 -3)
   \"0.9AlphA1\"       (0  9 -3 1)
   \"0.9snapshot\"     (0  9 -4)
   \"1.0-git\"         (1  0 -4)
   \"1.0.7.5\"         (1  0  7 5)
   \"1.0.cvs\"         (1  0 -4)
   \"1.0PRE2\"         (1  0 -1 2)
   \"1.0pre2\"         (1  0 -1 2)
   \"22.8 Beta3\"      (22 8 -2 3)
   \"22.8beta3\"       (22 8 -2 3)

See documentation for `version-separator' and `version-regexp-alist'."
  (declare (side-effect-free t))
  (unless (stringp ver)
    (error "Version must be a string"))
  ;; Change .x.y to 0.x.y
  (if (and (>= (length ver) (length version-separator))
	   (string-equal (substring ver 0 (length version-separator))
			 version-separator))
      (setq ver (concat "0" ver)))
  (unless (string-match-p "^[0-9]" ver)
    (error "Invalid version syntax: `%s' (must start with a number)" ver))

  (save-match-data
    (let ((i 0)
	  (case-fold-search t)		; ignore case in matching
	  lst s al)
      ;; Parse the version-string up to a separator until there are none left
      (while (and (setq s (string-match "[0-9]+" ver i))
		  (= s i))
        ;; Add the numeric part to the beginning of the version list;
        ;; lst gets reversed at the end
	(setq lst (cons (string-to-number (substring ver i (match-end 0)))
			lst)
	      i   (match-end 0))
	;; handle non-numeric part
	(when (and (setq s (string-match "[^0-9]+" ver i))
		   (= s i))
	  (setq s (substring ver i (match-end 0))
		i (match-end 0))
	  ;; handle alpha, beta, pre, etc. separator
	  (unless (string= s version-separator)
	    (setq al version-regexp-alist)
	    (while (and al (not (string-match (caar al) s)))
	      (setq al (cdr al)))
	    (cond (al
		   (push (cdar al) lst))
                  ;; Convert 22.3a to 22.3.1, 22.3b to 22.3.2, etc., but only if
                  ;; the letter is the end of the version-string, to avoid
                  ;; 22.8X3 being valid
                  ((and (string-match "^[-._+ ]?\\([a-zA-Z]\\)$" s)
                        (= i (length ver)))
		   (push (- (aref (downcase (match-string 1 s)) 0) ?a -1)
			 lst))
		  (t (error "Invalid version syntax: `%s'" ver))))))
      (nreverse lst))))

(defconst version-regexp-alist
  '(("^[-._+ ]?snapshot$"                                 . -4)
    ;; treat "1.2.3-20050920" and "1.2-3" as snapshot releases
    ("^[-._+]$"                                           . -4)
    ;; treat "1.2.3-CVS" as snapshot release
    ("^[-._+ ]?\\(cvs\\|git\\|bzr\\|svn\\|hg\\|darcs\\)$" . -4)
    ;; treat "-unknown" the same as snapshots.
    ("^[-._+ ]?unknown$"                                  . -4)
    ("^[-._+ ]?alpha$"                                    . -3)
    ("^[-._+ ]?beta$"                                     . -2)
    ("^[-._+ ]?\\(pre\\|rc\\)$"                           . -1))
  "Specify association between non-numeric version and its priority.

This association is used to handle version string like \"1.0pre2\",
\"0.9alpha1\", etc.  It's used by `version-to-list' (which see) to convert the
non-numeric part of a version string to an integer.  For example:

   String Version    Integer List Version
   \"0.9snapshot\"     (0  9 -4)
   \"1.0-git\"         (1  0 -4)
   \"1.0.cvs\"         (1  0 -4)
   \"1.0pre2\"         (1  0 -1 2)
   \"1.0PRE2\"         (1  0 -1 2)
   \"22.8beta3\"       (22 8 -2 3)
   \"22.8 Beta3\"      (22 8 -2 3)
   \"0.9alpha1\"       (0  9 -3 1)
   \"0.9AlphA1\"       (0  9 -3 1)
   \"0.9 alpha\"       (0  9 -3)

Each element has the following form:

   (REGEXP . PRIORITY)

Where:

REGEXP		regexp used to match non-numeric part of a version string.
		It should begin with the `^' anchor and end with a `$' to
		prevent false hits.  Letter-case is ignored while matching
		REGEXP.

PRIORITY	a negative integer specifying non-numeric priority of REGEXP.")

(defconst version-separator "."
  "Specify the string used to separate the version elements.

Usually the separator is \".\", but it can be any other string.")

(defun version-list-< (l1 l2)
  "Return t if L1, a list specification of a version, is lower than L2.

Note that a version specified by the list (1) is equal to (1 0),
\(1 0 0), (1 0 0 0), etc.  That is, the trailing zeros are insignificant.
Also, a version given by the list (1) is higher than (1 -1), which in
turn is higher than (1 -2), which is higher than (1 -3)."
  (declare (pure t) (side-effect-free t))
  (while (and l1 l2 (= (car l1) (car l2)))
    (setq l1 (cdr l1)
	  l2 (cdr l2)))
  (cond
   ;; l1 not null and l2 not null
   ((and l1 l2) (< (car l1) (car l2)))
   ;; l1 null and l2 null         ==> l1 length = l2 length
   ((and (null l1) (null l2)) nil)
   ;; l1 not null and l2 null     ==> l1 length > l2 length
   (l1 (minusp (version-list-not-zero l1)))
   ;; l1 null and l2 not null     ==> l2 length > l1 length
   (t  (plusp (version-list-not-zero l2)))))

(defun version-list-= (l1 l2)
  "Return t if L1, a list specification of a version, is equal to L2.

Note that a version specified by the list (1) is equal to (1 0),
\(1 0 0), (1 0 0 0), etc.  That is, the trailing zeros are insignificant.
Also, a version given by the list (1) is higher than (1 -1), which in
turn is higher than (1 -2), which is higher than (1 -3)."
  (declare (pure t) (side-effect-free t))
  (while (and l1 l2 (= (car l1) (car l2)))
    (setq l1 (cdr l1)
	  l2 (cdr l2)))
  (cond
   ;; l1 not null and l2 not null
   ((and l1 l2) nil)
   ;; l1 null and l2 null     ==> l1 length = l2 length
   ((and (null l1) (null l2)))
   ;; l1 not null and l2 null ==> l1 length > l2 length
   (l1 (zerop (version-list-not-zero l1)))
   ;; l1 null and l2 not null ==> l2 length > l1 length
   (t  (zerop (version-list-not-zero l2)))))

(defun version-list-<= (l1 l2)
  "Return t if L1, a list specification of a version, is lower or equal to L2.

Note that integer list (1) is equal to (1 0), (1 0 0), (1 0 0 0),
etc.  That is, the trailing zeroes are insignificant.  Also, integer
list (1) is greater than (1 -1) which is greater than (1 -2)
which is greater than (1 -3)."
  (declare (pure t) (side-effect-free t))
  (while (and l1 l2 (= (car l1) (car l2)))
    (setq l1 (cdr l1)
	  l2 (cdr l2)))
  (cond
   ;; l1 not null and l2 not null
   ((and l1 l2) (< (car l1) (car l2)))
   ;; l1 null and l2 null     ==> l1 length = l2 length
   ((and (null l1) (null l2)))
   ;; l1 not null and l2 null ==> l1 length > l2 length
   (l1 (<= (version-list-not-zero l1) 0))
   ;; l1 null and l2 not null ==> l2 length > l1 length
   (t  (<= 0 (version-list-not-zero l2)))))

(defun version-list-not-zero (lst)
  "Return the first non-zero element of LST, which is a list of integers.

If all LST elements are zeros or LST is nil, return zero."
  (declare (pure t) (side-effect-free t))
  (while (and lst (zerop (car lst)))
    (setq lst (cdr lst)))
  (if lst
      (car lst)
    ;; there is no element different of zero
    0))

(defun version< (v1 v2)
  "Return t if version V1 is lower (older) than V2.

Note that version string \"1\" is equal to \"1.0\", \"1.0.0\", \"1.0.0.0\",
etc.  That is, the trailing \".0\"s are insignificant.  Also, version
string \"1\" is higher (newer) than \"1pre\", which is higher than \"1beta\",
which is higher than \"1alpha\", which is higher than \"1snapshot\".
Also, \"-GIT\", \"-CVS\" and \"-NNN\" are treated as snapshot versions."
  (declare (side-effect-free t))
  (version-list-< (version-to-list v1) (version-to-list v2)))

(defun version<= (v1 v2)
  "Return t if version V1 is lower (older) than or equal to V2.

Note that version string \"1\" is equal to \"1.0\", \"1.0.0\", \"1.0.0.0\",
etc.  That is, the trailing \".0\"s are insignificant.  Also, version
string \"1\" is higher (newer) than \"1pre\", which is higher than \"1beta\",
which is higher than \"1alpha\", which is higher than \"1snapshot\".
Also, \"-GIT\", \"-CVS\" and \"-NNN\" are treated as snapshot versions."
  (declare (side-effect-free t))
  (version-list-<= (version-to-list v1) (version-to-list v2)))

(defun version= (v1 v2)
  "Return t if version V1 is equal to V2.

Note that version string \"1\" is equal to \"1.0\", \"1.0.0\", \"1.0.0.0\",
etc.  That is, the trailing \".0\"s are insignificant.  Also, version
string \"1\" is higher (newer) than \"1pre\", which is higher than \"1beta\",
which is higher than \"1alpha\", which is higher than \"1snapshot\".
Also, \"-GIT\", \"-CVS\" and \"-NNN\" are treated as snapshot versions."
  (declare (side-effect-free t))
  (version-list-= (version-to-list v1) (version-to-list v2)))

;;; From simple.el

(defun forward-to-indentation (&optional arg)
  "Move forward ARG lines and position at first nonblank character."
  (interactive "^p")
  (forward-line (or arg 1))
  (skip-chars-forward " \t"))

;;; From subr.el

(defun listify-key-sequence (key)
  "Convert a key sequence to a list of events."
  (declare (side-effect-free t))
  (if (or (vectorp key) (multibyte-string-p key))
      (append key nil)
    (mapcar (lambda (c)
              (if (> c 127)
                  (logxor c listify-key-sequence-1)
                c))
	    key)))

;;; From env.el

(defun substitute-env-vars (string &optional when-undefined)
  "Substitute environment variables referred to in STRING.
`$FOO' where FOO is an environment variable name means to substitute
the value of that variable.  The variable name should be terminated
with a character not a letter, digit or underscore; otherwise, enclose
the entire variable name in braces.  For instance, in `ab$cd-x',
`$cd' is treated as an environment variable.

If WHEN-UNDEFINED is omitted or nil, references to undefined environment
variables are replaced by the empty string; if it is a function, the
function is called with the variable's name as argument, and should return
the text with which to replace it, or nil to leave it unchanged.
If it is non-nil and not a function, references to undefined variables are
left unchanged.

Use `$$' to insert a single dollar sign."
  (declare (important-return-value t))
  (let ((start 0))
    (while (string-match env--substitute-vars-regexp string start)
      (cond ((match-beginning 1)
	     (let* ((var (match-string 1 string))
                    (value (getenv var)))
               (if (and (null value)
                        (if (functionp when-undefined)
                            (null (setq value (funcall when-undefined var)))
                          when-undefined))
                   (setq start (match-end 0))
                 (setq string (replace-match (or value "") t t string)
                       start (+ (match-beginning 0) (length value))))))
	    (t
	     (setq string (replace-match "$" t t string)
		   start (+ (match-beginning 0) 1)))))
    string))

;;; From subr.el

(defun add-to-history (history-var newelt &optional maxelt keep-all)
  "Add NEWELT to the history list stored in the variable HISTORY-VAR.
Return the new history list.
If MAXELT is non-nil, it specifies the maximum length of the history.
Otherwise, the maximum history length is the value of the `history-length'
property on symbol HISTORY-VAR, if set, or the value of the `history-length'
variable.  The possible values of maximum length have the same meaning as
the values of `history-length'.
Remove duplicates of NEWELT if `history-delete-duplicates' is non-nil.
If optional fourth arg KEEP-ALL is non-nil, add NEWELT to history even
if it is empty or duplicates the most recent entry in the history.
HISTORY-VAR cannot refer to a lexical variable."
  (unless maxelt
    (setq maxelt (or (get history-var 'history-length)
		     history-length)))
  (let ((history (symbol-value history-var))
	tail)
    (when (and (listp history)
	       (or keep-all
		   (not (stringp newelt))
		   (plusp (length newelt)))
	       (or keep-all
		   (not (equal (car history) newelt))))
      (if history-delete-duplicates
	  (setq history (delete newelt history)))
      (setq history (cons newelt history))
      (when (integerp maxelt)
        (if (>= 0 maxelt)
	    (setq history nil)
	  (setq tail (nthcdr (1- maxelt) history))
	  (when (consp tail)
            (setcdr tail nil))))
      (set history-var history))))

;;; From files.el

(defsubst file-name-quoted-p (name &optional top)
  "Whether NAME is quoted with prefix \"/:\".
If NAME is a remote file name and TOP is nil, check the local part of NAME."
  (let ((file-name-handler-alist (unless top file-name-handler-alist)))
    (string-prefix-p "/:" (file-local-name name))))

(defsubst file-name-quote (name &optional top)
  "Add the quotation prefix \"/:\" to file NAME.
If NAME is a remote file name and TOP is nil, the local part of
NAME is quoted.  If NAME is already a quoted file name, NAME is
returned unchanged."
  (let ((file-name-handler-alist (unless top file-name-handler-alist)))
    (if (file-name-quoted-p name top)
        name
      (concat (file-remote-p name) "/:" (file-local-name name)))))

(defsubst file-name-unquote (name &optional top)
  "Remove quotation prefix \"/:\" from file NAME, if any.
If NAME is a remote file name and TOP is nil, the local part of
NAME is unquoted."
  (let* ((file-name-handler-alist (unless top file-name-handler-alist))
         (localname (file-local-name name)))
    (when (file-name-quoted-p localname top)
      (setq
       localname (if (= (length localname) 2) "/" (substring localname 2))))
    (concat (file-remote-p name) localname)))

(defun file-local-name (file)
  "Return the local name component of FILE.
This function removes from FILE the specification of the remote host
and the method of accessing the host, leaving only the part that
identifies FILE locally on the remote system.
The returned file name can be used directly as argument of
`process-file', `start-file-process', or `shell-command'."
  (or (file-remote-p file 'localname) file))

(defun file-equal-p (file1 file2)
  "Return non-nil if files FILE1 and FILE2 name the same file.
If FILE1 or FILE2 does not exist, the return value is unspecified."
  (let ((handler (or (find-file-name-handler file1 'file-equal-p)
                     (find-file-name-handler file2 'file-equal-p))))
    (if handler
        (funcall handler 'file-equal-p file1 file2)
      (let (f1-attr f2-attr)
        (and (setq f1-attr (file-attributes (file-truename file1)))
	     (setq f2-attr (file-attributes (file-truename file2)))
             (progn
               ;; Haiku systems change the file's last access timestamp
               ;; every time `stat' is called.  Make sure to not compare
               ;; the timestamps in that case.
               (or (equal f1-attr f2-attr)
                   (when (and (eq system-type 'haiku)
                              (consp (nthcdr 4 f1-attr))
                              (consp (nthcdr 4 f2-attr)))
                     (ignore-errors
                       (setcar (nthcdr 4 f1-attr) nil)
                       (setcar (nthcdr 4 f2-attr) nil))
	             (equal f1-attr f2-attr)))))))))

(defun file-in-directory-p (file dir)
  "Return non-nil if DIR is a parent directory of FILE.
Value is non-nil if FILE is inside DIR or inside a subdirectory of DIR.
A directory is considered to be a \"parent\" of itself.
DIR must be an existing directory, otherwise the function returns nil."
  (let ((handler (or (find-file-name-handler file 'file-in-directory-p)
                     (find-file-name-handler dir  'file-in-directory-p))))
    (if handler
        (funcall handler 'file-in-directory-p file dir)
      (when (file-directory-p dir) ; DIR must exist.
	(setq file (file-truename file)
	      dir  (file-truename dir))
	(let ((ls1 (split-string file "/" t))
	      (ls2 (split-string dir  "/" t))
	      (root
               (cond
                ;; A UNC on Windows systems, or a "super-root" on Apollo.
                ((string-match "\\`//" file) "//")
                ((string-match "\\`/" file) "/")
                (t "")))
	      (mismatch nil))
	  (while (and ls1 ls2 (not mismatch))
	    (if (string-equal (car ls1) (car ls2))
		(setq root (concat root (car ls1) "/"))
	      (setq mismatch t))
	    (setq ls1 (cdr ls1)
		  ls2 (cdr ls2)))
	  (unless mismatch
	    (file-equal-p root dir)))))))

(defun file-name-parent-directory (filename)
  "Return the directory name of the parent directory of FILENAME.
If FILENAME is at the root of the filesystem, return nil.
If FILENAME is relative, it is interpreted to be relative
to `default-directory', and the result will also be relative."
  (let* ((expanded-filename (expand-file-name filename))
         (parent (file-name-directory (directory-file-name expanded-filename))))
    (cond
     ;; filename is at top-level, therefore no parent
     ((or (null parent)
          ;; `equal' is enough, we don't need to resolve symlinks here
          ;; with `file-equal-p', also for performance
          (equal parent expanded-filename))
      nil)
     ;; filename is relative, return relative parent
     ((not (file-name-absolute-p filename))
      (file-relative-name parent))
     (t
      parent))))

(defun file-expand-wildcards (pattern &optional full regexp)
  "Expand (a.k.a. \"glob\") file-name wildcard pattern PATTERN.
This returns a list of file names that match PATTERN.
The returned list of file names is sorted in the `string<' order.

PATTERN is, by default, a \"glob\"/wildcard string, e.g.,
\"/tmp/*.png\" or \"/*/*/foo.png\", but can also be a regular
expression if the optional REGEXP parameter is non-nil.  In any
case, the matches are applied per sub-directory, so a match can't
span a parent/sub directory, which means that a regexp bit can't
contain the \"/\" character.

The returned list of file names is sorted in the `string<' order.

If PATTERN is written as an absolute file name, the expansions in
the returned list are also absolute.

If PATTERN is written as a relative file name, it is interpreted
relative to the current `default-directory'.
The file names returned are normally also relative to the current
default directory.  However, if FULL is non-nil, they are absolute."
  (save-match-data
    (let* ((nondir (file-name-nondirectory pattern))
	   (dirpart (file-name-directory pattern))
	   ;; A list of all dirs that DIRPART specifies.
	   ;; This can be more than one dir
	   ;; if DIRPART contains wildcards.
	   (dirs (if (and dirpart
			  (string-match "[[*?]" (file-local-name dirpart)))
		     (mapcar #'file-name-as-directory
			     (file-expand-wildcards
                              (directory-file-name dirpart) nil regexp))
		   (list dirpart)))
	   contents)
      (dolist (dir (nreverse dirs))
	(when (or (null dir)	; Possible if DIRPART is not wild.
		  (file-accessible-directory-p dir))
          (if (equal "" nondir)
              ;; `nondir' is "" when the pattern ends in "/".  Basically ""
              ;; refers to the directory itself, like ".", but it's not
              ;; among the names returned by `directory-files', so we have
              ;; to special-case it.
              (push (or dir nondir) contents)
	    (let ((this-dir-contents
		   ;; Filter out "." and ".."
		   (delq nil
                         (mapcar (lambda (name)
                                   (unless (string-match "\\`\\.\\.?\\'"
                                                         (file-name-nondirectory
                                                          name))
                                     name))
			         (directory-files
                                  (or dir ".") full
                                  (if regexp
                                      ;; We're matching each file name
                                      ;; element separately.
                                      (concat "\\`" nondir "\\'")
				   (wildcard-to-regexp nondir)))))))
	      (setq contents
		    (nconc
		     (if (and dir (not full))
			 (mapcar (lambda (name) (concat dir name))
			         this-dir-contents)
		       this-dir-contents)
		     contents))))))
      contents)))

(defun directory-files-recursively (dir regexp
                                        &optional include-directories predicate
                                        follow-symlinks)
  "Return list of all files under directory DIR whose names match REGEXP.
This function works recursively.  Files are returned in \"depth
first\" order, and files from each directory are sorted in
alphabetical order.  Each file name appears in the returned list
in its absolute form.

By default, the returned list excludes directories, but if
optional argument INCLUDE-DIRECTORIES is non-nil, they are
included.

PREDICATE can be either nil (which means that all subdirectories
of DIR are descended into), t (which means that subdirectories that
can't be read are ignored), or a function (which is called with
the name of each subdirectory, and should return non-nil if the
subdirectory is to be descended into).

If FOLLOW-SYMLINKS is non-nil, symbolic links that point to
directories are followed.  Note that this can lead to infinite
recursion."
  (let* ((result nil)
	 (files nil)
         (dir (directory-file-name dir))
	 ;; When DIR is "/", remote file names like "/method:" could
	 ;; also be offered.  We shall suppress them.
	 (tramp-mode (and tramp-mode (file-remote-p (expand-file-name dir)))))
    (dolist (file (sort (file-name-all-completions "" dir)
			'string<))
      (unless (member file '("./" "../"))
	(if (directory-name-p file)
	    (let* ((leaf (substring file 0 (1- (length file))))
		   (full-file (concat dir "/" leaf)))
	      ;; Don't follow symlinks to other directories.
	      (when (and (or (not (file-symlink-p full-file))
                             (and (file-symlink-p full-file)
                                  follow-symlinks))
                         ;; Allow filtering subdirectories.
                         (or (eq predicate nil)
                             (eq predicate t)
                             (funcall predicate full-file)))
                (let ((sub-files
                       (if (eq predicate t)
                           (ignore-error file-error
                             (directory-files-recursively
			      full-file regexp include-directories
                              predicate follow-symlinks))
                         (directory-files-recursively
			  full-file regexp include-directories
                          predicate follow-symlinks))))
		  (setq result (nconc result sub-files))))
	      (when (and include-directories
			 (string-match regexp leaf))
		(setq result (nconc result (list full-file)))))
	  (when (string-match regexp file)
	    (push (concat dir "/" file) files)))))
    (nconc result (nreverse files))))

(defun wildcard-to-regexp (wildcard)
  "Given a shell file name pattern WILDCARD, return an equivalent regexp.
The generated regexp will match a file name only if the file name
matches that wildcard according to shell rules.  Only wildcards known
by `sh' are supported."
  (let* ((i (string-match "[[.*+\\^$?]" wildcard))
	 ;; Copy the initial run of non-special characters.
	 (result (substring wildcard 0 i))
	 (len (length wildcard)))
    ;; If no special characters, we're almost done.
    (if i
	(while (< i len)
	  (let ((ch (aref wildcard i))
		j)
	    (setq
	     result
	     (concat result
		     (cond
		      ((and (eq ch ?\[)
			    (< (1+ i) len)
			    (eq (aref wildcard (1+ i)) ?\]))
		       "\\[")
		      ((eq ch ?\[)	; [...] maps to regexp char class
		       (progn
			 (setq i (1+ i))
			 (concat
			  (cond
			   ((eq (aref wildcard i) ?!) ; [!...] -> [^...]
			    (progn
			      (setq i (1+ i))
			      (if (eq (aref wildcard i) ?\])
				  (progn
				    (setq i (1+ i))
				    "[^]")
				"[^")))
			   ((eq (aref wildcard i) ?^)
			    ;; Found "[^".  Insert a `\0' character
			    ;; (which cannot happen in a filename)
			    ;; into the character class, so that `^'
			    ;; is not the first character after `[',
			    ;; and thus non-special in a regexp.
			    (progn
			      (setq i (1+ i))
			      "[\000^"))
			   ((eq (aref wildcard i) ?\])
			    ;; I don't think `]' can appear in a
			    ;; character class in a wildcard, but
			    ;; let's be general here.
			    (progn
			      (setq i (1+ i))
			      "[]"))
			   (t "["))
			  (prog1	; copy everything up to next `]'.
			      (substring wildcard
					 i
					 (setq j (string-search
						  "]" wildcard i)))
			    (setq i (if j (1- j) (1- len)))))))
		      ((eq ch ?.)  "\\.")
		      ((eq ch ?*)  "[^\000]*")
		      ((eq ch ?+)  "\\+")
		      ((eq ch ?^)  "\\^")
		      ((eq ch ?$)  "\\$")
		      ((eq ch ?\\) "\\\\") ; probably cannot happen...
		      ((eq ch ??)  "[^\000]")
		      (t (char-to-string ch)))))
	    (setq i (1+ i)))))
    ;; Shell wildcards should match the entire filename,
    ;; not its part.  Make the regexp say so.
    (concat "\\`" result "\\'")))

;;; From window.el

(defun get-buffer-window-list (&optional buffer-or-name minibuf all-frames indirect)
  "Return list of all windows displaying BUFFER-OR-NAME, or nil if none.
BUFFER-OR-NAME may be a buffer or the name of an existing buffer
and defaults to the current buffer.  If the selected window displays
BUFFER-OR-NAME, it will be the first in the resulting list.

MINIBUF t means include the minibuffer window even if the
minibuffer is not active.  MINIBUF nil or omitted means include
the minibuffer window only if the minibuffer is active.  Any
other value means do not include the minibuffer window even if
the minibuffer is active.

ALL-FRAMES nil or omitted means consider all windows on the
selected frame, plus the minibuffer window if specified by the
MINIBUF argument.  If the minibuffer counts, consider all windows
on all frames that share that minibuffer too.  The following
non-nil values of ALL-FRAMES have special meanings:

- t means consider all windows on all existing frames.

- `visible' means consider all windows on all visible frames on
  the current terminal.

- 0 (the number zero) means consider all windows on all visible
  and iconified frames on the current terminal.

- A frame means consider all windows on that frame only.

Anything else means consider all windows on the selected frame
and no others.

INDIRECT non-nil means to append to the list of windows showing
BUFFER-OR-NAME a list of all windows that are indirectly related to
BUFFER-OR-NAME, that is, windows for which `window-indirect-buffer-p'
with the window and the buffer specified by BUFFER-OR-NAME as arguments
returns non-nil."
  (let ((buffer (window-normalize-buffer buffer-or-name))
	(window-list (window-list-1 (selected-window) minibuf all-frames))
	windows)
    (dolist (window window-list)
      (when (eq (window-buffer window) buffer)
	(setq windows (cons window windows))))
    (when indirect
      (dolist (window window-list)
	(when (window-indirect-buffer-p window buffer)
	  (setq windows (cons window windows)))))
    (nreverse windows)))

(defun window-full-width-p (&optional window)
  "Return t if WINDOW is as wide as its containing frame.
More precisely, return t if and only if the total width of WINDOW
equals the total width of the root window of WINDOW's frame.
WINDOW must be a valid window and defaults to the selected one."
  (setq window (window-normalize-window window))
  (= (window-pixel-width window)
     (window-pixel-width (frame-root-window window))))

;;; From files.el

(defsubst file-attribute-type (attributes)
  "The type field in ATTRIBUTES returned by `file-attributes'.
The value is either t for directory, string (name linked to) for
symbolic link, or nil."
  (nth 0 attributes))

(defsubst file-attribute-link-number (attributes)
  "Return the number of links in ATTRIBUTES returned by `file-attributes'."
  (nth 1 attributes))

(defsubst file-attribute-user-id (attributes)
  "The UID field in ATTRIBUTES returned by `file-attributes'.
This is either a string or a number.  If a string value cannot be
looked up, a numeric value, either an integer or a float, is
returned."
  (nth 2 attributes))

(defsubst file-attribute-group-id (attributes)
  "The GID field in ATTRIBUTES returned by `file-attributes'.
This is either a string or a number.  If a string value cannot be
looked up, a numeric value, either an integer or a float, is
returned."
  (nth 3 attributes))

(defsubst file-attribute-access-time (attributes)
  "The last access time in ATTRIBUTES returned by `file-attributes'.
This a Lisp timestamp in the style of `current-time'."
  (nth 4 attributes))

(defsubst file-attribute-status-change-time (attributes)
  "The status modification time in ATTRIBUTES returned by `file-attributes'.
This is the time of last change to the file's attributes: owner
and group, access mode bits, etc., and is a Lisp timestamp in the
style of `current-time'."
  (nth 6 attributes))

(defsubst file-attribute-inode-number (attributes)
  "The inode number in ATTRIBUTES returned by `file-attributes'.
It is a nonnegative integer."
  (nth 10 attributes))

(defvar cd-path nil
  "Value of the CDPATH environment variable, as a list.
Not actually set up until the first time you use it.")

(defun cd-absolute (dir)
  "Change current directory to given absolute file name DIR."
  ;; Put the name into directory syntax now,
  ;; because otherwise expand-file-name may give some bad results.
  (setq dir (file-name-as-directory dir))
  ;; We used to additionally call abbreviate-file-name here, for an
  ;; unknown reason.  Problem is that most buffers are setup
  ;; without going through cd-absolute and don't call
  ;; abbreviate-file-name on their default-directory, so the few that
  ;; do end up using a superficially different directory.
  (setq dir (expand-file-name dir))
  (if (not (file-directory-p dir))
      (error (if (file-exists-p dir)
	         "%s is not a directory"
               "%s: no such directory")
             dir)
    (unless (file-accessible-directory-p dir)
      (error "Cannot cd to %s:  Permission denied" dir))
    (setq default-directory dir)
    (setq list-buffers-directory dir)))

(defun cd (dir)
  "Make DIR become the current buffer's default directory.
If your environment includes a `CDPATH' variable, try each one of
that list of directories (separated by occurrences of
`path-separator') when resolving a relative directory name.
The path separator is colon in GNU and GNU-like systems."
  (interactive
   (list
    ;; FIXME: There's a subtle bug in the completion below.  Seems linked
    ;; to a fundamental difficulty of implementing `predicate' correctly.
    ;; The manifestation is that TAB may list non-directories in the case where
    ;; those files also correspond to valid directories (if your cd-path is (A/
    ;; B/) and you have A/a a file and B/a a directory, then both `a' and `a/'
    ;; will be listed as valid completions).
    ;; This is because `a' (listed because of A/a) is indeed a valid choice
    ;; (which will lead to the use of B/a).
    (minibuffer-with-setup-hook
        (lambda ()
          (setq-local minibuffer-completion-table
		      (apply-partially #'locate-file-completion-table
				       cd-path nil))
          (setq-local minibuffer-completion-predicate
		      (lambda (dir)
			(locate-file dir cd-path nil
				     (lambda (f) (and (file-directory-p f) 'dir-ok))))))
      (unless cd-path
        (setq cd-path (or (parse-colon-path (getenv "CDPATH"))
                          (list "./"))))
      (read-directory-name "Change default directory: "
                           default-directory default-directory
                           t))))
  (unless cd-path
    (setq cd-path (or (parse-colon-path (getenv "CDPATH"))
                      (list "./"))))
  (cd-absolute
   (or
    ;; locate-file doesn't support remote file names, so detect them
    ;; and support them here by hand.
    (and (file-remote-p (expand-file-name dir))
         (file-accessible-directory-p (expand-file-name dir))
         (expand-file-name dir))
    (locate-file dir cd-path nil
                 (lambda (f) (and (file-directory-p f) 'dir-ok)))
    (if (getenv "CDPATH")
        (error "No such directory found via CDPATH environment variable: %s" dir)
      (error "No such directory: %s" dir)))))

(defun parse-colon-path (search-path)
  "Explode a search path into a list of directory names.
Directories are separated by `path-separator' (which is colon in
GNU and Unix systems).  Substitute environment variables into the
resulting list of directory names.  For an empty path element (i.e.,
a leading or trailing separator, or two adjacent separators), return
nil (meaning `default-directory') as the associated list element."
  (declare (ftype (function (string) list)))
  (when (stringp search-path)
    (let ((spath (substitute-env-vars search-path))
          (double-slash-special-p
           (memq system-type '(windows-nt cygwin ms-dos))))
      (mapcar (lambda (f)
                (if (equal "" f) nil
                  (let ((dir (file-name-as-directory f)))
                    ;; Previous implementation used `substitute-in-file-name'
                    ;; which collapses multiple "/" in front, while
                    ;; preserving double slash where it matters.  Do
                    ;; the same for backward compatibility.
                    (if (string-match "\\`//+" dir)
                        (substring dir (- (match-end 0)
                                          (if double-slash-special-p 2 1)))
                      dir))))
              (split-string spath path-separator)))))

;;; From subr.el

(defun syntax-after (pos)
  "Return the raw syntax descriptor for the char after POS.
If POS is outside the buffer's accessible portion, return nil."
  (declare (important-return-value t))
  (unless (or (< pos (point-min)) (>= pos (point-max)))
    (let ((st (if parse-sexp-lookup-properties
		  (get-char-property pos 'syntax-table))))
      (if (consp st) st
	(let ((c (char-after pos)))
	  (aref (or st (syntax-table))
	        (if enable-multibyte-characters
	            c (unibyte-char-to-multibyte c))))))))

(defun syntax-class (syntax)
  "Return the code for the syntax class described by SYNTAX.

SYNTAX should be a raw syntax descriptor; the return value is a
integer that encodes the corresponding syntax class.  See Info
node `(elisp)Syntax Table Internals' for a list of codes.

If SYNTAX is nil, return nil."
  (declare (pure t) (side-effect-free t))
  (and syntax (logand (car syntax) 65535)))

(defun oddp (integer)
  "Return t if INTEGER is odd."
  (declare (ftype (function (integer) boolean))
           (pure t) (side-effect-free t)
           (compiler-macro (lambda (_) `(not (eq (% ,integer 2) 0)))))
  (not (eq (% integer 2) 0)))

(defun evenp (integer)
  "Return t if INTEGER is even."
  (declare (ftype (function (integer) boolean))
           (pure t) (side-effect-free t)
           (compiler-macro (lambda (_) `(eq (% ,integer 2) 0))))
  (eq (% integer 2) 0))

;;; From emacs-lisp/cl-lib.el

(defalias 'cl-oddp #'oddp
  "Return t if INTEGER is odd.

This function is deprecated in favor of the built-in function `oddp'
that was added in Emacs 31.1.")

(defalias 'cl-evenp #'evenp
  "Return t if INTEGER is even.

This function is deprecated in favor of the built-in function `evenp'
that was added in Emacs 31.1.")

;;; From subr.el

(defun cadar (x)
  "Return the `car' of the `cdr' of the `car' of X."
  (declare (side-effect-free t)
           (compiler-macro internal--compiler-macro-cXXr))
  (car (cdr (car x))))

(defun split-string-and-unquote (string &optional separator)
  "Split the STRING into a list of strings.
It understands Emacs Lisp quoting within STRING, such that
  (split-string-and-unquote (combine-and-quote-strings strs)) == strs
The SEPARATOR regexp defaults to \"\\s-+\"."
  (declare (important-return-value t))
  (let ((sep (or separator "\\s-+"))
	(i (string-search "\"" string)))
    (if (null i)
	(split-string string sep t)	; no quoting:  easy
      (append (unless (eq i 0) (split-string (substring string 0 i) sep t))
	      (let ((rfs (read-from-string string i)))
		(cons (car rfs)
		      (split-string-and-unquote (substring string (cdr rfs))
						sep)))))))

(defun field-at-pos (pos)
  "Return the field at position POS, taking stickiness etc into account."
  (declare (important-return-value t))
  (let ((raw-field (get-char-property (field-beginning pos) 'field)))
    (if (eq raw-field 'boundary)
	(get-char-property (1- (field-end pos)) 'field)
      raw-field)))

;;; From isearch.el

(defun isearch-no-upper-case-p (string regexp-flag)
  "Return t if there are no upper case chars in STRING.
If REGEXP-FLAG is non-nil, disregard letters preceded by `\\' (but not `\\\\')
since they have special meaning in a regexp."
  (let (quote-flag (i 0) (len (length string)) found)
    (while (and (not found) (< i len))
      (let ((char (aref string i)))
	(if (and regexp-flag (eq char ?\\))
	    (setq quote-flag (not quote-flag))
	  (if (and (not quote-flag) (not (eq char (downcase char))))
	      (setq found t))
	  (setq quote-flag nil)))
      (setq i (1+ i)))
    (not (or found
             ;; Even if there's no uppercase char, we want to detect the use
             ;; of [:upper:] or [:lower:] char-class, which indicates
             ;; clearly that the user cares about case distinction.
             (and regexp-flag (string-match "\\[:\\(upp\\|low\\)er:]" string)
                  (condition-case err
                      (progn
                        (string-match (substring string 0 (match-beginning 0))
                                      "")
                        nil)
                    (invalid-regexp
                     (equal "Unmatched [ or [^" (cadr err)))))))))

;;; From url/url-util.el

(defun url-unhex (x)
  (if (> x ?9)
      (if (>= x ?a)
	  (+ 10 (- x ?a))
	(+ 10 (- x ?A)))
    (- x ?0)))

(defun url-unhex-string (str &optional allow-newlines)
  "Decode %XX sequences in a percent-encoded URL.
If optional second argument ALLOW-NEWLINES is non-nil, then allow the
decoding of carriage returns and line feeds in the string, which is normally
forbidden in URL encoding.

The resulting string in general requires decoding using an
appropriate coding-system; see `decode-coding-string'."
  (setq str (or str ""))
  (let ((tmp "")
	(case-fold-search t))
    (while (string-match "%[0-9a-f][0-9a-f]" str)
      (let* ((start (match-beginning 0))
	     (ch1 (url-unhex (elt str (+ start 1))))
	     (code (+ (* 16 ch1)
		      (url-unhex (elt str (+ start 2))))))
	(setq tmp (concat
		   tmp (substring str 0 start)
		   (cond
		    (allow-newlines
		     (byte-to-string code))
		    ((or (= code ?\n) (= code ?\r))
		     " ")
		    (t (byte-to-string code))))
	      str (substring str (match-end 0)))))
    (concat tmp str)))

;;; From emacs-lisp/regexp-opt.el

(defun regexp-opt-charset (chars)
  "Return a regexp to match a character in CHARS.
CHARS should be a list of characters.
If CHARS is the empty list, the return value is a regexp that
never matches anything."
  (declare (pure t) (side-effect-free t))
  ;; The basic idea is to find character ranges.  Also we take care in the
  ;; position of character set meta characters in the character set regexp.
  ;;
  (let* ((charmap (make-char-table 'regexp-opt-charset))
	 (start -1) (end -2)
	 (charset "")
	 (bracket "") (dash "") (caret ""))
    ;;
    ;; Make a character map but extract character set meta characters.
    (dolist (char chars)
      (cond
       ((eq char ?\])
	(setq bracket "]"))
       ((eq char ?^)
	(setq caret "^"))
       ((eq char ?-)
	(setq dash "-"))
       (t
	(aset charmap char t))))
    ;;
    ;; Make a character set from the map using ranges where applicable.
    (map-char-table
     (lambda (c v)
       (when v
	 (if (consp c)
	     (if (= (1- (car c)) end) (setq end (cdr c))
	       (if (> end (+ start 2))
		   (setq charset (format "%s%c-%c" charset start end))
		 (while (>= end start)
		   (setq charset (format "%s%c" charset start))
		   (setq start (1+ start))))
	       (setq start (car c) end (cdr c)))
	   (if (= (1- c) end) (setq end c)
	     (if (> end (+ start 2))
	       (setq charset (format "%s%c-%c" charset start end))
	     (while (>= end start)
	       (setq charset (format "%s%c" charset start))
	       (setq start (1+ start))))
	     (setq start c end c)))))
     charmap)
    (when (>= end start)
      (if (> end (+ start 2))
	  (setq charset (format "%s%c-%c" charset start end))
	(while (>= end start)
	  (setq charset (format "%s%c" charset start))
	  (setq start (1+ start)))))

    ;; Make sure that ] is first, ^ is not first, - is first or last.
    (let ((all (concat bracket charset caret dash)))
      (pcase (length all)
        (0 regexp-unmatchable)
        (1 (regexp-quote all))
        (_ (if (string-equal all "^-")
               "[-^]"
             (concat "[" all "]")))))))

;;; From subr.el

(defun find-tag-default ()
  "Determine default tag to search for, based on text at point.
If there is no plausible default, return nil."
  (let ((bounds (find-tag-default-bounds)))
    (when bounds
      (buffer-substring-no-properties (car bounds) (cdr bounds)))))

(defun find-tag-default-bounds ()
  "Determine the boundaries of the default tag, based on text at point.
Return a cons cell with the beginning and end of the found tag.
If there is no plausible default, return nil."
  (bounds-of-thing-at-point 'symbol))

(defun find-tag-default-as-regexp ()
  "Return regexp that matches the default tag at point.
If there is no tag at point, return nil.

When in a major mode that does not provide its own
`find-tag-default-function', return a regexp that matches the
symbol at point exactly."
  (let ((tag (funcall (or find-tag-default-function
			  (get major-mode 'find-tag-default-function)
			  #'find-tag-default))))
    (if tag (regexp-quote tag))))

(defun find-tag-default-as-symbol-regexp ()
  "Return regexp that matches the default tag at point as symbol.
If there is no tag at point, return nil.

When in a major mode that does not provide its own
`find-tag-default-function', return a regexp that matches the
symbol at point exactly."
  (let ((tag-regexp (find-tag-default-as-regexp)))
    (if (and tag-regexp
	     (eq (or find-tag-default-function
		     (get major-mode 'find-tag-default-function)
		     #'find-tag-default)
		 #'find-tag-default))
	(format "\\_<%s\\_>" tag-regexp)
      tag-regexp)))

;;; From help.el

(defun help-key-description (key untranslated)
  (let ((string (help--key-description-fontified key)))
    (if (or (not untranslated)
	    (and (eq (aref untranslated 0) ?\e) (not (eq (aref key 0) ?\e))))
	string
      (let ((otherstring (help--key-description-fontified untranslated)))
	(if (equal string otherstring)
	    string
          (if-let* ((char-name (and (length= string 1)
                                    (char-to-name (aref string 0)))))
              (format "%s '%s' (translated from %s)" string char-name otherstring)
            (format "%s (translated from %s)" string otherstring)))))))

;;; From font-lock.el

(defun font-lock-append-text-property (start end prop value &optional object)
  "Append to one property of the text from START to END.
Arguments PROP and VALUE specify the property and value to append to the value
already in place.  The resulting property values are always lists.
Optional argument OBJECT is the string or buffer containing the text."
  (font-lock--add-text-property start end prop value object t))

(defun font-lock--add-text-property (start end prop value object append)
  "Add an element to a property of the text from START to END.
Arguments PROP and VALUE specify the property and value to add to
the value already in place.  The resulting property values are
always lists.  Argument OBJECT is the string or buffer containing
the text.  If argument APPEND is non-nil, VALUE will be appended,
otherwise it will be prepended."
  (let ((val (if (and (listp value) (not (keywordp (car value))))
                 ;; Already a list of faces.
                 value
               ;; A single face (e.g. a plist of face properties).
               (list value)))
        next prev)
    (while (/= start end)
      (setq next (next-single-property-change start prop object end)
	    prev (get-text-property start prop object))
      ;; Canonicalize old forms of face property.
      (and (memq prop '(face font-lock-face))
	   (listp prev)
	   (or (keywordp (car prev))
	       (memq (car prev) '(foreground-color background-color)))
	   (setq prev (list prev)))
      (let* ((list-prev (if (listp prev) prev (list prev)))
             (new-value (if append
                           (append list-prev val)
                         (append val list-prev))))
        (put-text-property start next prop new-value object))
      (setq start next))))

(defun font-lock-prepend-text-property (start end prop value &optional object)
  "Prepend to one property of the text from START to END.
Arguments PROP and VALUE specify the property and value to prepend to the value
already in place.  The resulting property values are always lists.
Optional argument OBJECT is the string or buffer containing the text."
  (font-lock--add-text-property start end prop value object nil))

;;; From calendar/time-date.el

(defun format-seconds (string seconds)
  "Use format control STRING to format the time value SECONDS.
The valid format specifiers are:
%y is the number of (365-day) years.
%d is the number of days.
%h is the number of hours.
%m is the number of minutes.
%s is the number of seconds.
%z is a non-printing control flag (see below).
%% is a literal \"%\".

Upper-case specifiers are followed by the unit-name (e.g. \"years\").
Lower-case specifiers return only the unit.

\"%\" may be followed by a number specifying a width, with an
optional leading \".\" for zero-padding.  For example, \"%.3Y\" will
return something of the form \"001 year\".

The \"%s\" spec takes an additional optional parameter,
introduced by the \",\" character, to say how many decimals to
use.  \"%,1s\" means \"use one decimal\".

The \"%z\" specifier does not print anything.  When it is used, specifiers
must be given in order of decreasing size.  To the left of \"%z\", nothing
is output until the first non-zero unit is encountered.

The \"%x\" specifier does not print anything.  When it is used,
specifiers must be given in order of decreasing size.  To the
right of \"%x\", trailing zero units are not output."
  (let ((start 0)
        (units '(("y" "year"   31536000)
                 ("d" "day"       86400)
                 ("h" "hour"       3600)
                 ("m" "minute"       60)
                 ("s" "second"        1)
                 ("z")
                 ("x")))
        (case-fold-search t)
        spec match usedunits zeroflag larger prev name unit num
	leading-zeropos trailing-zeropos fraction minus
        chop-leading chop-trailing)
    (while (string-match "%\\.?[0-9]*\\(,[0-9]\\)?\\(.\\)" string start)
      (setq start (match-end 0)
            spec (match-string 2 string))
      (unless (string-equal spec "%")
        (or (setq match (assoc (downcase spec) units))
            (error "Bad format specifier: `%s'" spec))
        (if (assoc (downcase spec) usedunits)
            (error "Multiple instances of specifier: `%s'" spec))
        (if (or (string-equal (car match) "z")
                (string-equal (car match) "x"))
            (setq zeroflag t)
          (unless larger
            (setq unit (nth 2 match)
                  larger (and prev (> unit prev))
                  prev unit)))
        (push match usedunits)))
    (when (and zeroflag larger)
      (error "Units are not in decreasing order of size"))
    (unless seconds
      (setq seconds (current-time)))
    (let ((negative (time-less-p seconds 0)))
      (setq minus (when negative "-") ; Treat -0.0 like 0.0.
	    seconds (if negative (time-subtract 0 seconds) seconds)
	    seconds (let ((s (time-convert seconds 'integer)))
		      (setq fraction (time-subtract seconds s))
		      s)))
    (dolist (u units)
      (setq spec (car u)
            name (cadr u)
            unit (nth 2 u))
      (when (string-match
             (format "%%\\(\\.?[0-9]+\\)?\\(,[0-9]+\\)?\\(%s\\)" spec)
             string)
        (cond
         ((string-equal spec "z")
          (setq chop-leading
                (if leading-zeropos
                    (min leading-zeropos (match-beginning 0))
                  ;; The entire spec is zero, get past "%z" to last 0.
                  (+ 2 (match-beginning 0)))))
         ((string-equal spec "x")
          (setq chop-trailing t))
         (t
          ;; Cf article-make-date-line in gnus-art.
          (setq num (floor seconds unit)
                seconds (- seconds (* num unit)))
	  (let ((is-zero (and (zerop num)
			      (or (/= unit 1) (time-equal-p 0 fraction)))))
            ;; Start position of the first non-zero unit.
            (when (and (not leading-zeropos)
                       (not is-zero))
              (setq leading-zeropos (match-beginning 0)))
            (unless is-zero
              (setq trailing-zeropos nil))
            (when (and (not trailing-zeropos)
                       is-zero)
              (setq trailing-zeropos (match-beginning 0))))
          (setq string
                (replace-match
                 (format (if (match-string 2 string)
                             (concat
                              "%"
                              (and (match-string 1 string)
                                   (if (= (elt (match-string 1 string) 0) ?.)
                                       (concat "0" (substring
                                                    (match-string 1 string) 1))
                                     (match-string 1 string)))
                              (concat "." (substring
                                           (match-string 2 string) 1))
                              "f%s")
                           (concat "%" (match-string 1 string) "d%s"))
                         (if (= unit 1)
			     ;; 'float-time' rounds, then 'format' rounds.
			     ;; Oh well.
			     (float-time (time-add num fraction))
                           num)
                         (if (string-equal (match-string 3 string) spec)
                             ""         ; lower-case, no unit-name
                           (format " %s%s" name
                                   (if (= num 1) "" "s"))))
                 t t string))))))
    (let ((pre string))
      (when (and chop-trailing trailing-zeropos)
        (setq string (substring string 0 trailing-zeropos)))
      (when chop-leading
        (setq string (substring string chop-leading)))
      ;; If we ended up removing everything, return the formatted
      ;; string in full.
      (when (equal string "")
        (setq string pre)))
    (setq string (replace-regexp-in-string "%[zx]" "" string))
    (concat minus (string-trim (string-replace "%%" "%" string)))))

;;; From subr.el

(defun define-key-after (keymap key definition &optional after)
  "Add binding in KEYMAP for KEY => DEFINITION, right after AFTER's binding.
This is a legacy function; see `keymap-set-after' for the
recommended function to use instead.

This is like `define-key' except that the binding for KEY is placed
just after the binding for the event AFTER, instead of at the beginning
of the map.  Note that AFTER must be an event type (like KEY), NOT a command
\(like DEFINITION).

If AFTER is t or omitted, the new binding goes at the end of the keymap.
AFTER should be a single event type--a symbol or a character, not a sequence.

Bindings are always added before any inherited map.

The order of bindings in a keymap matters only when it is used as
a menu, so this function is not useful for non-menu keymaps."
  (declare (indent defun))
  (unless after (setq after t))
  (or (keymapp keymap)
      (signal 'wrong-type-argument (list 'keymapp keymap)))
  (setq key
	(if (<= (length key) 1) (aref key 0)
	  (setq keymap (lookup-key keymap
				   (apply #'vector
					  (butlast (mapcar #'identity key)))))
	  (aref key (1- (length key)))))
  (let ((tail keymap) done inserted)
    (while (and (not done) tail)
      ;; Delete any earlier bindings for the same key.
      (if (eq (car-safe (car (cdr tail))) key)
	  (setcdr tail (cdr (cdr tail))))
      ;; If we hit an included map, go down that one.
      (if (keymapp (car tail)) (setq tail (car tail)))
      ;; When we reach AFTER's binding, insert the new binding after.
      ;; If we reach an inherited keymap, insert just before that.
      ;; If we reach the end of this keymap, insert at the end.
      (if (or (and (eq (car-safe (car tail)) after)
		   (not (eq after t)))
	      (eq (car (cdr tail)) 'keymap)
	      (null (cdr tail)))
	  (progn
	    ;; Stop the scan only if we find a parent keymap.
	    ;; Keep going past the inserted element
	    ;; so we can delete any duplications that come later.
	    (if (eq (car (cdr tail)) 'keymap)
		(setq done t))
	    ;; Don't insert more than once.
	    (or inserted
		(setcdr tail (cons (cons key definition) (cdr tail))))
	    (setq inserted t)))
      (setq tail (cdr tail)))))

;;; From env.el

(defun read-envvar-name (prompt &optional mustmatch)
  "Read and return an environment variable name string, prompting with PROMPT.
Optional second arg MUSTMATCH, if non-nil, means require existing envvar name.
If it is also not t, RET does not exit if it does non-null completion."
  (completing-read prompt
		   (mapcar (lambda (enventry)
                             (let ((str (substring enventry 0
                                             (string-search "=" enventry))))
                               (if (multibyte-string-p str)
                                   (decode-coding-string
                                    str locale-coding-system t)
                                 str)))
			   (append process-environment
				   ;;(frame-environment)
				   ))
		   nil mustmatch nil 'read-envvar-name-history))

;;; From emacs-lisp/subr-x.el

(defsubst hash-table-keys (hash-table)
  "Return a list of keys in HASH-TABLE."
  (declare (side-effect-free t))
  (let ((keys nil))
    (maphash (lambda (k _) (push k keys)) hash-table)
    keys))

(defsubst hash-table-values (hash-table)
  "Return a list of values in HASH-TABLE."
  (declare (side-effect-free t))
  (let ((values nil))
    (maphash (lambda (_ v) (push v values)) hash-table)
    values))

;;; From window.el

(defun window-max-chars-per-line (&optional window face)
  "Return the number of characters that can be displayed on one line in WINDOW.
WINDOW must be a live window and defaults to the selected one.

The character width of FACE is used for the calculation.  If FACE
is nil or omitted, the default face is used.  If FACE is
remapped (see `face-remapping-alist'), the function uses the
remapped face.

This function is different from `window-body-width' in two
ways.  First, it accounts for the portions of the line reserved
for the continuation glyph.  Second, it accounts for the size of
the font."
  (with-selected-window (window-normalize-window window t)
    (let* ((window-width (window-body-width window t))
	   (font-width (window-font-width window face))
	   (ncols (- (/ window-width font-width)
                     (ceiling (line-number-display-width 'columns))))
           (fringes (window-fringes window))
           (lfringe (car fringes))
           (rfringe (nth 1 fringes)))
      (if (and (display-graphic-p)
	       overflow-newline-into-fringe
               (not (eq lfringe 0))
               (not (eq rfringe 0)))
	  ncols
        ;; FIXME: This should remove 1 more column when there are no
        ;; fringes, lines are truncated, and the window is hscrolled,
        ;; but EOL is not in the view, because then there are 2
        ;; truncation glyphs, not one.
	(1- ncols)))))

;;; From subr.el

;;; From files.el

;;; From subr.el

;;; From window.el

(defun get-lru-window (&optional all-frames dedicated not-selected no-other)
  "Return the least recently used window on frames specified by ALL-FRAMES.
Return a full-width window if possible.  A minibuffer window is never a
candidate.  A dedicated window is never a candidate unless DEDICATED is
non-nil, so if all windows are dedicated, the value is nil.  Avoid
returning the selected window if possible.  Optional argument
NOT-SELECTED non-nil means never return the selected window.  Optional
argument NO-OTHER non-nil means to never return a window for which
`window-no-other-p' returns non-nil.

The following non-nil values of the optional argument ALL-FRAMES
have special meanings:

- t means consider all windows on all existing frames.

- `visible' means consider all windows on all visible frames on
  the current terminal.

- 0 (the number zero) means consider all windows on all visible
  and iconified frames on the current terminal.

- A frame means consider all windows on that frame only.

Any other value of ALL-FRAMES means consider all windows on the
selected frame and no others."
  (declare (ftype (function (&optional t t t t) (or window null)))
           (side-effect-free error-free))
  (let ((windows (window-list-1 nil 'nomini all-frames))
        best-window best-time second-best-window second-best-time time)
    (dolist (window windows)
      (when (and (or dedicated (not (window-dedicated-p window)))
		 (or (not not-selected) (not (eq window (selected-window))))
                 (or (not no-other) (not (window-no-other-p window))))
	(setq time (window-use-time window))
	(if (or (eq window (selected-window))
		(not (window-full-width-p window)))
	    (when (or (not second-best-time) (< time second-best-time))
	      (setq second-best-time time)
	      (setq second-best-window window))
	  (when (or (not best-time) (< time best-time))
	    (setq best-time time)
	    (setq best-window window)))))
    (or best-window second-best-window)))

(defun get-mru-window (&optional all-frames dedicated not-selected no-other)
   "Return the most recently used window on frames specified by ALL-FRAMES.
A minibuffer window is never a candidate.  A dedicated window is never a
candidate unless DEDICATED is non-nil, so if all windows are dedicated,
the value is nil.  Optional argument NOT-SELECTED non-nil means never
return the selected window.  Optional argument NO-OTHER non-nil means to
never return a window for which `window-no-other-p' returns non-nil.

The following non-nil values of the optional argument ALL-FRAMES
have special meanings:

- t means consider all windows on all existing frames.

- `visible' means consider all windows on all visible frames on
  the current terminal.

- 0 (the number zero) means consider all windows on all visible
  and iconified frames on the current terminal.

- A frame means consider all windows on that frame only.

Any other value of ALL-FRAMES means consider all windows on the
selected frame and no others."
   (let (best-window best-time time)
    (dolist (window (window-list-1 nil 'nomini all-frames))
      (setq time (window-use-time window))
      (when (and (or dedicated (not (window-dedicated-p window)))
		 (or (not not-selected) (not (eq window (selected-window))))
                 (or (not no-other) (not (window-no-other-p window)))
                 (or (not best-time) (> time best-time)))
	(setq best-time time)
	(setq best-window window)))
    best-window))

(defun get-largest-window (&optional all-frames dedicated not-selected no-other)
  "Return the largest window on frames specified by ALL-FRAMES.
A minibuffer window is never a candidate.  A dedicated window is never a
candidate unless DEDICATED is non-nil, so if all windows are dedicated,
the value is nil.  Optional argument NOT-SELECTED non-nil means never
return the selected window.  Optional argument NO-OTHER non-nil means to
never return a window for which `window-no-other-p' returns non-nil.

The following non-nil values of the optional argument ALL-FRAMES
have special meanings:

- t means consider all windows on all existing frames.

- `visible' means consider all windows on all visible frames on
  the current terminal.

- 0 (the number zero) means consider all windows on all visible
  and iconified frames on the current terminal.

- A frame means consider all windows on that frame only.

Any other value of ALL-FRAMES means consider all windows on the
selected frame and no others."
  (declare (ftype (function (&optional t t t t) (or window null)))
           (side-effect-free error-free))
  (let ((best-size 0)
	best-window size)
    (dolist (window (window-list-1 nil 'nomini all-frames))
      (when (and (or dedicated (not (window-dedicated-p window)))
		 (or (not not-selected) (not (eq window (selected-window))))
                 (or (not no-other) (window-no-other-p window)))
	(setq size (* (window-pixel-height window)
		      (window-pixel-width window)))
	(when (> size best-size)
	  (setq best-size size)
	  (setq best-window window))))
    best-window))

(defun window-at-side-p (&optional window side)
  "Return t if WINDOW is at SIDE of its containing frame.
WINDOW must be a valid window and defaults to the selected one.
SIDE can be any of the symbols `left', `top', `right' or
`bottom'.  The default value nil is handled like `bottom'."
  (setq window (window-normalize-window window))
  (let ((edge
	 (cond
	  ((eq side 'left) 0)
	  ((eq side 'top) 1)
	  ((eq side 'right) 2)
	  ((memq side '(bottom nil)) 3))))
    (= (nth edge (window-pixel-edges window))
       (nth edge (window-pixel-edges (frame-root-window window))))))

(provide 'vc-git)
(provide 'vc)
(provide 'emacs)
;;; emacs.el ends here
