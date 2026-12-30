;;; helpful.el --- A better *help* buffer            -*- lexical-binding: t; -*-

;; Copyright (C) 2017-2022  Wilfred Hughes

;; Author: Wilfred Hughes <me@wilfred.me.uk>
;; URL: https://github.com/Wilfred/helpful
;; Keywords: help, lisp
;; Package-Version: 20250408.334
;; Package-Revision: 03756fa6ad4d

;; This program is free software; you can redistribute it and/or modify
;; it under the terms of the GNU General Public License as published by
;; the Free Software Foundation, either version 3 of the License, or
;; (at your option) any later version.

;; This program is distributed in the hope that it will be useful,
;; but WITHOUT ANY WARRANTY; without even the implied warranty of
;; MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
;; GNU General Public License for more details.

;; You should have received a copy of the GNU General Public License
;; along with this program.  If not, see <http://www.gnu.org/licenses/>.

;;; Commentary:

;; This is helpful.el by Wilfred Hughes, for Glemax.  What it says comes from
;; the sources themselves: `source-definition' finds the function of C behind
;; a primitive or the form of Lisp, and `source-references' everything that
;; uses it, in milliseconds.  So there is always source code to show and to
;; jump to, and the references are those of the whole editor.
;;
;; Edebug, tracing, advice, bytecode, shortdoc and the links of Org, which
;; Glemax does not have, are left out.

;;; Code:

(require 'helpful-lib)
(require 'button)
(require 'rx)

(defvar-local helpful--sym nil)
(defvar-local helpful--callable-p nil)
(defvar-local helpful--associated-buffer nil
  "The buffer being used when showing inspecting
buffer-local variables.")
(defvar-local helpful--start-buffer nil
  "The buffer we were originally called from.")
(defvar-local helpful--view-literal nil
  "Whether to show a value as a literal, or a pretty interactive
view.")
(defvar-local helpful--first-display t
  "Whether this is the first time this results buffer has been
displayed.

Nil means that we're refreshing, so we don't want to clobber any
settings changed by the user.")

(defgroup helpful nil
  "A rich help system with contextual information."
  :link '(url-link "https://github.com/Wilfred/helpful")
  :group 'help)

(defcustom helpful-max-buffers
  5
  "Helpful will kill the least recently used Helpful buffer
if there are more than this many.

To disable cleanup entirely, set this variable to nil. See also
`helpful-kill-buffers' for a one-off cleanup."
  :type '(choice (const nil) number)
  :group 'helpful)

(defcustom helpful-switch-buffer-function
  #'pop-to-buffer
  "Function called to display the *Helpful* buffer."
  :type 'function
  :group 'helpful)

(defcustom helpful-body-width 80
  "Helpful buffers are centred in their window and this many columns wide.
If it is nil, they take all of the window."
  :type '(choice integer (const nil))
  :group 'helpful)

(defcustom helpful-set-variable-function 'setq
  "Function used by `helpful--set' to interactively set variables."
  :type 'function
  :group 'helpful)

;; TODO: explore whether more basic highlighting is fast enough to
;; handle larger functions. See `c-font-lock-init' and its use of
;; font-lock-keywords-1.
(defconst helpful-max-highlight 30000
  "Don't highlight code with more than this many characters.")

(defun helpful--kind-name (symbol callable-p)
  "Describe what kind of symbol this is."
  (cond
   ((not callable-p) "variable")
   ((commandp symbol) "command")
   ((macrop symbol) "macro")
   ((special-form-p symbol) "special form")
   ;; One that is only in the sources so far, too
   (t "function")))

(defun helpful--buffer (symbol callable-p)
  "Return a buffer to show help for SYMBOL in."
  (let* ((current-buffer (current-buffer))
         (buf-name
          (format "*helpful %s*"
                  (if (symbolp symbol)
                      (format "%s: %s"
                              (helpful--kind-name symbol callable-p)
                              symbol)
                    "lambda")))
         (buf (get-buffer buf-name)))
    (unless buf
      ;; If we need to create the buffer, ensure we don't exceed
      ;; `helpful-max-buffers' by killing the least recently used.
      (when (numberp helpful-max-buffers)
        (let* ((buffers (buffer-list))
               (helpful-bufs (--filter (with-current-buffer it
                                         (eq major-mode 'helpful-mode))
                                       buffers))
               ;; `buffer-list' seems to be ordered by most recently
               ;; visited first, so keep those.
               (excess-buffers (-drop (1- helpful-max-buffers) helpful-bufs)))
          ;; Kill buffers so we have one buffer less than the maximum
          ;; before we create a new one.
          (-each excess-buffers #'kill-buffer)))

      (setq buf (get-buffer-create buf-name)))

    ;; Initialise the buffer with the symbol and associated data.
    (with-current-buffer buf
      (helpful-mode)
      (setq helpful--sym symbol)
      (setq helpful--callable-p callable-p)
      (setq helpful--start-buffer current-buffer)
      (setq helpful--associated-buffer current-buffer)
      (setq list-buffers-directory
        (if (symbolp symbol) (format "%s: %s" (helpful--kind-name symbol callable-p) symbol) "lambda"))
      (if (helpful--primitive-p symbol callable-p)
          (setq-local comment-start "//")
        (setq-local comment-start ";")))
    buf))

(defface helpful-heading
  '((t (:weight bold)))
  "Face used for headings in Helpful buffers.")

(defun helpful--heading (text)
  "Propertize TEXT as a heading."
  (propertize (concat text "\n") 'face 'helpful-heading))

(defun helpful--pretty-print (value)
  "Pretty-print VALUE.

If VALUE is very big, the user may press \\[keyboard-quit] to
gracefully stop the printing. If VALUE is self-referential, the
error will be caught and displayed."
  ;; Inspired by `ielm-eval-input'.
  (condition-case err
      (s-trim-right (pp-to-string value))
    (error
     (propertize (format "(Display error: %s)" (cadr err))
                 'face 'font-lock-comment-face))
    (quit
     (propertize "(User quit during pretty-printing.)"
                 'face 'font-lock-comment-face))))

(defun helpful--sort-symbols (sym-list)
  "Sort symbols in SYM-LIST alphabetically."
  (--sort
   (string< (symbol-name it) (symbol-name other))
   sym-list))

(defun helpful--button (text type &rest properties)
  ;; `make-text-button' mutates our string to add properties. Copy
  ;; TEXT to prevent mutating our arguments, and to support 'pure'
  ;; strings, which are read-only.
  (setq text (substring-no-properties text))
  (apply #'make-text-button
         text nil
         :type type
         properties))

(defun helpful--canonical-symbol (sym callable-p)
  "If SYM is an alias, return the underlying symbol.
Return SYM otherwise."
  (let ((depth 0) (next t))
    (while (and next callable-p (symbolp sym) (< depth 10))
      (setq next (or (get sym 'definition-name)
                     (cdr (assq sym (helpful--alias-pairs sym)))))
      (if (and next (symbolp next) (not (eq next sym)) (fboundp next))
          (setq sym next)
        (setq next nil))
      (setq depth (1+ depth))))
  sym)

(defvar helpful--pairs nil
  "What `source-aliases' found during this command.")

(defun helpful--alias-pairs (sym)
  "Return (ALIAS . FUNCTION) for the aliases with SYM in one of the places."
  (cdr (or (assq sym helpful--pairs)
           (car (push (cons sym (source-aliases sym)) helpful--pairs)))))

(defun helpful--aliases (sym callable-p)
  "Return all the aliases for SYM."
  (when (and callable-p (symbolp sym))
    (let* ((canonical (helpful--canonical-symbol sym t))
           (names (--map (car it)
                         (--filter (eq (cdr it) canonical)
                                   (helpful--alias-pairs canonical)))))
      (unless (eq canonical sym) (push canonical names))
      (helpful--sort-symbols
       (--filter (and (not (eq it sym)) (fboundp it)
                      (not (s-starts-with-p "elisp--" (symbol-name it))))
                 (-distinct names))))))

(defun helpful--obsolete-info (sym callable-p)
  (when (symbolp sym)
    (get sym (if callable-p 'byte-obsolete-info 'byte-obsolete-variable))))

(defun helpful--format-alias (sym callable-p)
  (let ((obsolete-info (helpful--obsolete-info sym callable-p))
        (sym-button (helpful--button
                     (symbol-name sym)
                     'helpful-describe-exactly-button
                     'symbol sym
                     'callable-p callable-p)))
    (cond
     (obsolete-info
      (-if-let (version (-last-item obsolete-info))
          (format "%s (obsolete since %s)" sym-button version)
        (format "%s (obsolete)" sym-button)))
     (t
      sym-button))))

(defun helpful--indent-rigidly (s amount)
  "Indent string S by adding AMOUNT spaces to each line."
  (with-temp-buffer
    (insert s)
    (indent-rigidly (point-min) (point-max) amount)
    (buffer-string)))

(defconst helpful--internal-properties
  '(documentation variable-documentation function-documentation
    interactive-spec definition-name elisp--plist)
  "Properties whose value is already shown somewhere else.")

(defun helpful--format-properties (symbol)
  "Return a string describing all the properties of SYMBOL."
  (let (lines)
    (dolist (pair (-partition 2 (and (symbolp symbol) (symbol-plist symbol))))
      (unless (memq (car pair) helpful--internal-properties)
        (push (format "%s\n%s"
                      (propertize (symbol-name (car pair))
                                  'face 'font-lock-constant-face)
                      (helpful--indent-rigidly
                       (helpful--syntax-highlight
                        (helpful--pretty-print (cadr pair)))
                       2))
              lines)))
    (when lines
      (s-join "\n" (-sort #'string< lines)))))

(defun helpful--kbd-macro-p (sym)
  "Is SYM a keyboard macro?"
  (let ((value (and (symbolp sym) (boundp sym) (symbol-value sym))))
    (and (not (functionp value)) (or (stringp value) (vectorp value))
         (commandp sym))))

(define-button-type 'helpful-navigate-button
  'action #'helpful--navigate
  'path nil
  'position nil
  'follow-link t
  'help-echo "Navigate to definition")

(defun helpful--goto-char-widen (pos)
  "Move point to POS in the current buffer.
If narrowing is in effect, widen if POS isn't in the narrowed area."
  (when (or (< pos (point-min))
            (> pos (point-max)))
    (widen))
  (push-mark (point) t)
  (goto-char pos))

(defun helpful--show-place (pos sym)
  "Go to POS, put it near the top of the window and point out SYM there."
  (helpful--goto-char-widen pos)
  (recenter 2)
  (when sym
    (save-excursion
      (when (re-search-forward (regexp-quote (format "%s" sym))
                               (line-end-position 12) t)
        (helpful--flash-region (match-beginning 0) (match-end 0))))))

(defun helpful--navigate (button)
  "Navigate to the path this BUTTON represents."
  (let ((path (substring-no-properties (button-get button 'path)))
        (pos (button-get button 'position))
        (sym (button-get button 'symbol)))
    (helpful--visit path pos sym)))

(defun helpful--visit (path pos sym)
  "Visit PATH in this window, at POS if that is not nil, and point out SYM."
  (switch-to-buffer (find-function--buffer path))
  (when pos
    (helpful--show-place pos sym)))

(defun helpful-visit-source ()
  "Go to the definition of what this buffer describes."
  (interactive)
  (let ((definition (helpful--definition helpful--sym helpful--callable-p)))
    (if definition
        (helpful--visit (nth 0 definition)
                        (or (helpful--code-start definition) (nth 1 definition))
                        (or (nth 3 definition) helpful--sym))
      (user-error "Could not find the source of %s" helpful--sym))))

(defun helpful--navigate-button (text path &optional pos sym)
  "Return a button that opens PATH and puts point at POS."
  (helpful--button
   text
   'helpful-navigate-button
   'path path
   'position pos
   'symbol sym))

(define-button-type 'helpful-buffer-button
  'action #'helpful--switch-to-buffer
  'buffer nil
  'position nil
  'follow-link t
  'help-echo "Switch to this buffer")

(defun helpful--switch-to-buffer (button)
  "Navigate to the buffer this BUTTON represents."
  (let ((buf (button-get button 'buffer))
        (pos (button-get button 'position)))
    (switch-to-buffer buf)
    (when pos
      (helpful--goto-char-widen pos))))

(defun helpful--buffer-button (buffer &optional pos)
  "Return a button that switches to BUFFER and puts point at POS."
  (helpful--button
   (buffer-name buffer)
   'helpful-buffer-button
   'buffer buffer
   'position pos))

(define-button-type 'helpful-customize-button
  'action #'helpful--customize
  'symbol nil
  'follow-link t
  'help-echo "Open Customize for this symbol")

(defun helpful--customize (button)
  "Ask for a new value for this option."
  (helpful--set button))

(define-button-type 'helpful-associated-buffer-button
  'action #'helpful--associated-buffer
  'symbol nil
  'prompt-p nil
  'follow-link t
  'help-echo "Change associated buffer")

(defun helpful--read-live-buffer (prompt predicate)
  "Read a live buffer name, and return the buffer object.

This is largely equivalent to `read-buffer', but counsel.el
overrides that to include previously opened buffers."
  (let* ((names (-map #'buffer-name (buffer-list)))
         (default
           (cond
            ;; If we're already looking at a buffer-local value, start
            ;; the prompt from the relevant buffer.
            ((and helpful--associated-buffer
                  (buffer-live-p helpful--associated-buffer))
             (buffer-name helpful--associated-buffer))
            ;; If we're looking at the global value, offer the initial
            ;; buffer.
            ((and helpful--start-buffer
                  (buffer-live-p helpful--start-buffer))
             (buffer-name helpful--start-buffer))
            ;; If we're looking at the global value and have no initial
            ;; buffer, choose the first normal buffer.
            (t
             (--first (and (not (s-starts-with-p " " it))
                           (not (s-starts-with-p "*" it)))
                      names))
            )))
    (get-buffer
     (completing-read
      prompt
      names
      predicate
      t
      nil
      nil
      default))))

(defun helpful--associated-buffer (button)
  "Change the associated buffer, so we can see buffer-local values."
  (let ((sym (button-get button 'symbol))
        (prompt-p (button-get button 'prompt-p)))
    (if prompt-p
        (setq helpful--associated-buffer
              (helpful--read-live-buffer
               "View variable in: "
               (lambda (buf-name)
                 (local-variable-p sym (get-buffer buf-name)))))
      (setq helpful--associated-buffer nil)))
  (helpful-update))

(define-button-type 'helpful-toggle-button
  'action #'helpful--toggle
  'symbol nil
  'buffer nil
  'follow-link t
  'help-echo "Toggle this symbol between t and nil")

(defun helpful--toggle (button)
  "Toggle the symbol between nil and t."
  (let ((sym (button-get button 'symbol))
        (buf (button-get button 'buffer)))
    (save-current-buffer
      ;; If this is a buffer-local variable, ensure we're in the right
      ;; buffer.
      (when buf
        (set-buffer buf))
      (set sym (not (symbol-value sym))))
    (helpful-update)))

(define-button-type 'helpful-set-button
  'action #'helpful--set
  'symbol nil
  'buffer nil
  'follow-link t
  'help-echo "Set the value of this symbol")

(defun helpful--set (button)
  "Set the value of this symbol."
  (let* ((sym (button-get button 'symbol))
         (buf (button-get button 'buffer))
         (sym-value (helpful--sym-value sym buf))
         (expr
          (read-from-minibuffer
           "Eval: "
           (format
            (if (or (consp sym-value)
                    (and (symbolp sym-value)
                         (not (null sym-value))
                         (not (eq sym-value t))
                         (not (keywordp sym-value))))
                "(%s %s '%S)"
              "(%s %s %S)")
            helpful-set-variable-function sym sym-value)
           nil nil 'read-expression-history)))
    (save-current-buffer
      (when buf
        (set-buffer buf))
      (eval (read expr)))
    (helpful-update)))

(define-button-type 'helpful-view-literal-button
  'action #'helpful--view-literal
  'help-echo "Toggle viewing as a literal")

(defun helpful--view-literal (_button)
  "Set the value of this symbol."
  (setq helpful--view-literal
        (not helpful--view-literal))
  (helpful-update))

(define-button-type 'helpful-all-references-button
  'action #'helpful--all-references
  'symbol nil
  'callable-p nil
  'follow-link t
  'help-echo "Find all references to this symbol")

(defvar-local helpful--references-of nil
  "The arguments of `helpful--show-references' for this buffer.")

(defun helpful--all-references (button)
  "Find all the references to the symbol that this BUTTON represents."
  (helpful--show-references (button-get button 'symbol)))

(defun helpful--show-references (sym)
  "Show everything that refers to SYM in a buffer of its own."
  (let ((references (source-references sym))
        (buffer (get-buffer-create (format "*refs: %s*" sym))))
    (with-current-buffer buffer
      (helpful-mode)
      (setq helpful--sym sym)
      (setq helpful--references-of sym)
      (let ((inhibit-read-only t))
        (erase-buffer)
        (insert (helpful--heading (format "References to %s" sym))
                (helpful--reference-count references) "\n\n"
                (helpful--format-references references nil))
        (goto-char (point-min))
        (set-buffer-modified-p nil)))
    (pop-to-buffer buffer)))

(define-button-type 'helpful-callees-button
  'action #'helpful--show-callees
  'symbol nil
  'source nil
  'follow-link t
  'help-echo "Find the functions called by this function/macro")

(defun helpful--display-callee-group (callees)
  "Insert every entry in CALLEES."
  (dolist (sym (helpful--sort-symbols callees))
    (insert "  "
            (helpful--button
             (symbol-name sym)
             'helpful-describe-exactly-button
             'symbol sym
             'callable-p t)
            "\n")))

(defun helpful--show-callees (button)
  "Show the functions that the one this BUTTON represents calls."
  (let* ((buf (get-buffer-create "*helpful callees*"))
         (sym (button-get button 'symbol))
         (syms (helpful--callees (button-get button 'source) sym))
         (primitives (-filter (lambda (sym) (helpful--primitive-p sym t)) syms))
         (compounds (-difference syms primitives)))
    (with-current-buffer buf
      (helpful-mode)
      (setq helpful--sym sym)
      (setq helpful--callable-p t)
      (let ((inhibit-read-only t))
        (erase-buffer)
        (when compounds
          (insert (helpful--heading (format "Functions called by %s" sym)))
          (helpful--display-callee-group compounds))
        (when primitives
          (when compounds (insert "\n"))
          (insert (helpful--heading (format "Primitives called by %s" sym)))
          (helpful--display-callee-group primitives))
        (goto-char (point-min))
        (set-buffer-modified-p nil)))
    (pop-to-buffer buf)))

(define-button-type 'helpful-describe-button
  'action #'helpful--describe
  'symbol nil
  'follow-link t
  'help-echo "Describe this symbol")

(defun helpful--describe (button)
  "Describe the symbol that this BUTTON represents."
  (let ((sym (button-get button 'symbol)))
    (helpful-symbol sym)))

(define-button-type 'helpful-describe-exactly-button
  'action #'helpful--describe-exactly
  'symbol nil
  'callable-p nil
  'follow-link t
  'help-echo "Describe this symbol")

(defun helpful--describe-exactly (button)
  "Describe the symbol that this BUTTON represents.
This differs from `helpful--describe' because here we know
whether the symbol represents a variable or a callable."
  (let ((sym (button-get button 'symbol))
        (callable-p (button-get button 'callable-p)))
    (if callable-p
        (helpful-callable sym)
      (helpful-variable sym))))

(define-button-type 'helpful-info-button
  'action #'helpful--info
  'info-node nil
  'follow-link t
  'help-echo "View this Info node")

(defun helpful--info (button)
  "Describe the symbol that this BUTTON represents."
  (info (button-get button 'info-node)))

(defun helpful--split-first-line (docstring)
  "If the first line is a standalone sentence, ensure we have a
blank line afterwards."
  (let* ((lines (s-lines docstring))
         (first-line (-first-item lines))
         (second-line (when (> (length lines) 1) (nth 1 lines))))
    (if (and (s-ends-with-p "." first-line)
             (stringp second-line)
             (not (equal second-line "")))
        (s-join "\n"
                (-cons* first-line "" (cdr lines)))
      docstring)))

(defun helpful--propertize-sym-ref (sym-name before-txt after-txt)
  "Given a symbol name from a docstring, convert to a button (if
bound) or else highlight."
  (let* ((sym (intern sym-name)))
    (cond
     ;; Highlight keywords.
     ((s-matches-p
       (rx ":"
           symbol-start
           (+? (or (syntax word) (syntax symbol)))
           symbol-end)
       sym-name)
      (propertize sym-name
                  'face 'font-lock-builtin-face))
     ((and (boundp sym) (s-ends-with-p "variable " (downcase before-txt)))
      (helpful--button
       sym-name
       'helpful-describe-exactly-button
       'symbol sym
       'callable-p nil))
     ((and (fboundp sym)
           (or
            (s-starts-with-p " command" (downcase after-txt))
            (s-ends-with-p "command " (downcase before-txt))
            (s-ends-with-p "function " (downcase before-txt))))
      (helpful--button
       sym-name
       'helpful-describe-exactly-button
       'symbol sym
       'callable-p t))
     ;; Only create a link if this is a symbol that is bound as a
     ;; variable or callable.
     ((or (boundp sym) (fboundp sym))
      (helpful--button
       sym-name
       'helpful-describe-button
       'symbol sym))
     ;; If this is already a button, don't modify it.
     ((get-text-property 0 'button sym-name)
      sym-name)
     ;; Highlight the quoted string.
     (t
      (propertize sym-name
                  'face 'font-lock-constant-face)))))

(defun helpful--propertize-info (docstring)
  "Convert info references in DOCSTRING to buttons."
  (replace-regexp-in-string
   ;; Replace all text that looks like a link to an Info page.
   (rx (seq (group
             bow
             (any "Ii")
             "nfo"
             (one-or-more whitespace))
            (group
             (or "node" "anchor")
             (one-or-more whitespace))
            (any "'`‘")
            (group
             (one-or-more
              (not (any "'’"))))
            (any "'’")))
   (lambda (it)
     ;; info-name matches "[Ii]nfo ".
     ;; space matches "node " or "anchor ".
     ;; info-node has the form "(cl)Loop Facility".
     (let ((info-name (match-string 1 it))
           (space (match-string 2 it))
           (info-node (match-string 3 it)))
       ;; If the docstring doesn't specify a manual, assume the Emacs manual.
       (save-match-data
         (unless (string-match "^([^)]+)" info-node)
           (setq info-node (concat "(emacs)" info-node))))
       (concat
        info-name
        space
        (helpful--button
         info-node
         'helpful-info-button
         'info-node info-node))))
   docstring
   t t))

(defun helpful--keymap-keys (keymap)
  "Return a list of (KEY COMMAND) for what KEYMAP binds."
  (--map (list (nth 0 it) (nth 1 it)) (keymap-bindings keymap)))

(defun helpful--format-hook (hook-val)
  "Given a list value assigned to a hook, format it with links to functions."
  (let ((lines
         (--map
          (if (and (symbolp it) (fboundp it))
              (helpful--button
               (symbol-name it)
               'helpful-describe-exactly-button
               'symbol it
               'callable-p t)
            (helpful--syntax-highlight (helpful--pretty-print it)))
          hook-val)))
    (format "(%s)"
            (s-join "\n " lines))))

;; TODO: unlike `substitute-command-keys', this shows keybindings
;; which are currently shadowed (e.g. a global minor mode map).
(defun helpful--format-keymap (keymap)
  "Format KEYMAP."
  (let* ((keys-and-commands (helpful--keymap-keys keymap))
         ;; Convert keycodes [27 i] to "C-M-i".
         (keys (-map #'-first-item keys-and-commands))
         ;; Add padding so all our strings are the same length.
         (formatted-keys (--map (propertize it 'face 'help-key-binding) keys))
         (max-formatted-length (-max (cons 0 (-map #'length formatted-keys))))
         (aligned-keys (--map (s-pad-right (1+ max-formatted-length)
                                           " " it)
                              formatted-keys))
         ;; Format commands as buttons.
         (commands (-map (-lambda ((_ command)) command)
                         keys-and-commands))
         (formatted-commands
          (--map
           (cond
            ((and it (symbolp it))
             (helpful--button
              (symbol-name it)
              'helpful-describe-button
              'symbol it))
            ((or (stringp it) (vectorp it))
             "Keyboard Macro")
            (t
             "#<anonymous-function>"))
           commands))
         ;; Build lines for display.
         (lines
          (-map (-lambda ((key . command)) (format "%s %s" key command))
                (-zip-pair aligned-keys formatted-commands))))
    ;; The flattened keymap will have normal bindings first, and
    ;; inherited bindings last. Sort so that we group by prefix.
    (s-join "\n" (-sort #'string< lines))))

(defun helpful--format-commands (str keymap)
  "Replace all the \\[ references in STR with buttons."
  (replace-regexp-in-string
   ;; Text of the form \\[foo-command]
   (rx "\\[" (group (+ (not (in "]")))) "]")
   (lambda (it)
     (let* ((button-face 'help-key-binding)
            (symbol-name (match-string 1 it))
            (symbol (intern symbol-name))
            (key-description
             (or (car (where-is-internal symbol keymap))
                 (format "M-x %s" symbol-name))))
       (helpful--button
        key-description
        'helpful-describe-exactly-button
        'symbol symbol
        'callable-p t
        'face button-face)))
   str
   t
   t))

(defun helpful--chars-before (pos n)
  "Return up to N chars before POS in the current buffer.
The string may be shorter than N or empty if out-of-range."
  (buffer-substring
   (max (point-min) (- pos n))
   pos))

(defun helpful--chars-after (pos n)
  "Return up to N chars after POS in the current buffer.
The string may be shorter than N or empty if out-of-range."
  (buffer-substring
   pos
   (min (point-max) (+ pos n))))

(defun helpful--format-command-keys (docstring)
  "Convert command key references and keymap references
in DOCSTRING to buttons.

Emacs uses \\= to escape \\[ references, so replace that
unescaping too."
  ;; Loosely based on `substitute-command-keys', but converts
  ;; references to buttons.
  (let ((keymap nil))
    (with-temp-buffer
      (insert docstring)
      (goto-char (point-min))
      (while (not (eobp))
        (cond
         ((looking-at
           ;; Text of the form "foo"
           (rx "\""))
          ;; For literal strings, escape backslashes so our output
          ;; shows copy-pasteable literals.
          (let* ((start-pos (point))
                 (end-pos (progn (forward-char) (search-forward "\"" nil t)))
                 contents)
            (if end-pos
                (progn
                  (setq contents (buffer-substring start-pos end-pos))
                  (delete-region start-pos end-pos)
                  (insert (s-replace "\\" "\\\\" contents)))
              (forward-char 1))))
         ((looking-at
           ;; Text of the form \=X
           (rx "\\="))
          ;; Remove the escaping, then step over the escaped char.
          ;; Step over the escaped character.
          (delete-region (point) (+ (point) 2))
          (forward-char 1))
         ((looking-at
           ;; Text of the form `foo'
           (rx "`"))
          (let* ((start-pos (point))
                 (end-pos (search-forward "'" nil t))
                 (contents
                  (when end-pos
                    (buffer-substring (1+ start-pos) (1- end-pos)))))
            (cond
             ((null contents)
              ;; If there's no closing ' to match the opening `, just
              ;; leave it.
              (goto-char (1+ start-pos)))
             ((s-contains-p "`" contents)
              ;; If we have repeated backticks `foo `bar', leave the
              ;; first one.
              (goto-char (1+ start-pos)))
             ((s-contains-p "\\[" contents)
              (delete-region start-pos end-pos)
              (insert (helpful--format-commands contents keymap)))
             ;; Highlight a normal `foo', extracting the surrounding
             ;; text so we can detect e.g. "function `foo'".
             (t
              (let ((before (helpful--chars-before start-pos 10))
                    (after (helpful--chars-after end-pos 10)))
                (delete-region start-pos end-pos)
                (insert (helpful--propertize-sym-ref contents before after)))))))
         ((looking-at
           ;; Text of the form \\<foo-keymap>
           (rx "\\<" (group (+ (not (in ">")))) ">"
               (? "\n")))
          (let* ((symbol-with-parens (match-string 0))
                 (symbol-name (match-string 1)))
            ;; Remove the original string.
            (delete-region (point)
                           (+ (point) (length symbol-with-parens)))
            ;; Set the new keymap.
            (setq keymap (symbol-value (intern symbol-name)))))
         ((looking-at
           ;; Text of the form \\{foo-mode-map}
           (rx "\\{" (group (+ (not (in "}")))) "}"))
          (let* ((symbol-with-parens (match-string 0))
                 (symbol-name (match-string 1))
                 (keymap
                  ;; Gracefully handle variables not being defined.
                  (ignore-errors
                    (symbol-value (intern symbol-name)))))
            ;; Remove the original string.
            (delete-region (point)
                           (+ (point) (length symbol-with-parens)))
            (if keymap
                (insert (helpful--format-keymap keymap))
              (insert (format "Keymap %s is not currently defined."
                              symbol-name)))))
         ((looking-at
           ;; Text of the form \\[foo-command]
           (rx "\\[" (group (+ (not (in "]")))) "]"))
          (let* ((symbol-with-parens (match-string 0)))
            ;; Remove the original string.
            (delete-region (point)
                           (+ (point) (length symbol-with-parens)))
            ;; Add a button.
            (insert (helpful--format-commands symbol-with-parens keymap))))
         ;; Don't modify other characters.
         (t
          (forward-char 1)
          (skip-chars-forward "^\"`\\\\"))))
      (buffer-string))))

;; TODO: fix upstream Emacs bug that means `-map' is not highlighted
;; in the docstring for `--map'.
(defun helpful--format-docstring (docstring)
  "Replace cross-references with links in DOCSTRING."
  (-> docstring
      (helpful--split-first-line)
      (helpful--propertize-info)
      (helpful--propertize-links)
      (helpful--propertize-bare-links)
      (helpful--format-command-keys)
      (s-trim)))

(define-button-type 'helpful-link-button
  'action #'helpful--follow-link
  'follow-link t
  'help-echo "Follow this link")

(defun helpful--propertize-links (docstring)
  "Convert URL links in docstrings to buttons."
  (replace-regexp-in-string
   (rx "URL `" (group (*? any)) "'")
   (lambda (match)
     (let ((url (match-string 1 match)))
       (concat "URL "
               (helpful--button
                url
                'helpful-link-button
                'url url))))
   docstring))

(defun helpful--propertize-bare-links (docstring)
  "Convert URL links in docstrings to buttons."
  (replace-regexp-in-string
   (rx (group (or string-start space "<"))
       (group "http" (? "s") "://" (+? (not (any space))))
       (group (? (any "." ">" ")"))
              (or space string-end ">")))
   (lambda (match)
     (let ((space-before (match-string 1 match))
           (url (match-string 2 match))
           (after (match-string 3 match)))
       (concat
        space-before
        (helpful--button
         url
         'helpful-link-button
         'url url)
        after)))
   docstring))

(defun helpful--follow-link (button)
  "Follow the URL specified by BUTTON."
  (browse-url (button-get button 'url)))

;; TODO: crashes on `backtrace-frame' on a recent checkout.

(defun helpful--syntax-highlight (source &optional mode)
  "Return a propertized version of SOURCE in MODE."
  (if (> (length source) helpful-max-highlight)
      source
    (with-temp-buffer
      (insert source)
      (let ((prog-mode-hook nil) (after-change-major-mode-hook nil))
        (funcall (or mode 'emacs-lisp-mode)))
      (font-lock-ensure)
      (buffer-string))))

(defun helpful--source (definition)
  "Return the source code of DEFINITION, which can be followed."
  (when definition
    (let ((path (nth 0 definition)) (start (nth 1 definition)))
      (propertize
       (helpful--syntax-highlight
        (s-trim-right (source-text path start (nth 2 definition)))
        (helpful--source-mode path))
       'helpful-path path
       'helpful-pos start
       'helpful-pos-is-start t))))

(defun helpful--source-mode (path)
  "Return the major mode for the code of PATH."
  (cond ((s-ends-with-p ".c" path) 'c-mode)
        ((or (s-ends-with-p ".mon" path) (not (string-prefix-p "/" path)))
         'monad-mode)
        (t 'emacs-lisp-mode)))

(defun helpful--code-start (definition)
  "Return where the code of DEFINITION starts, after its comment."
  (nth 4 definition))

(defun helpful--version-info (sym)
  "If SYM has version information, format and return it.
Return nil otherwise."
  (when (symbolp sym)
    (let ((package-version
           (get sym 'custom-package-version))
          (emacs-version
           (get sym 'custom-version)))
      (cond
       (package-version
        (format
         "This variable was added, or its default value changed, in %s version %s."
         (or (car-safe package-version) "unknown")
         (or (cdr-safe package-version) "unknown")))
       (emacs-version
        (format
         "This variable was added, or its default value changed, in Emacs %s."
         emacs-version))))))

(defvar helpful--found nil
  "What `helpful--definition' found during this command: ((SYM . KIND) . VALUE).")

(defun helpful--definition (sym callable-p)
  "Return where SYM is defined as (PATH START END C-NAME CODE), or nil.
C-NAME is the name of its function in C, if it is one."
  (when (symbolp sym)
    (let* ((kind (if callable-p 'function 'variable))
           (known (--first (and (eq (caar it) sym) (eq (cdar it) kind))
                           helpful--found)))
      (unless known
        (setq known (cons (cons sym kind)
                          (source-definition
                           (helpful--canonical-symbol sym callable-p) kind
                           load-path)))
        (push known helpful--found))
      (cdr known))))

(defconst helpful--unnamed-maps '(helpful--keymap map keymap)
  "Variables that only happen to hold a keymap for a while.")

(defun helpful--keymaps-containing (commands)
  "Return ((NAME KEY...)...) for the keymaps where a key runs one of COMMANDS.
`global-map' comes first."
  (let (others)
    (dolist (sym (%find-variable-completion-candidates))
      (let ((name (symbol-name sym)))
        (when (and (or (string-suffix-p "-map" name) (string-suffix-p "-keymap" name))
                   (not (memq sym '(global-map widget-global-map)))
                   (not (memq sym helpful--unnamed-maps))
                   (boundp sym) (keymapp (symbol-value sym)))
          (let ((keys (helpful--keys-in commands (symbol-value sym))))
            (when keys (push (cons name keys) others))))))
    (let ((global (helpful--keys-in commands (current-global-map))))
      (append (and global (list (cons "global-map" global)))
              (--sort (string< (car it) (car other)) others)))))

(defun helpful--keys-in (commands keymap)
  "Return the keys that run one of COMMANDS in KEYMAP."
  (let (keys)
    (dolist (binding (keymap-bindings keymap))
      (when (memq (nth 1 binding) commands)
        (push (nth 0 binding) keys)))
    (nreverse keys)))

(defun helpful--format-keys (command-sym aliases)
  "Describe all the keys that call COMMAND-SYM."
  (let* ((maps (helpful--keymaps-containing (cons command-sym aliases)))
         (width (-max (cons 0 (--map (length (car it)) maps)))))
    (if maps
        (mapconcat
         (lambda (map)
           (concat
            (helpful--button (car map) 'helpful-describe-exactly-button
                             'symbol (intern (car map)) 'callable-p nil
                             'face 'font-lock-variable-name-face)
            (make-string (- (+ width 2) (length (car map))) ?\s)
            (mapconcat (lambda (key) (propertize key 'face 'help-key-binding))
                       (-distinct (cdr map)) "  ")))
         maps "\n")
      (format "This command is not in any keymap.  %s"
              (propertize (format "M-x %s" command-sym)
                          'face 'help-key-binding)))))

(defcustom helpful-max-references 12
  "How many references a Helpful buffer shows itself.
\"Find all references\" shows the others too."
  :type 'natnum
  :group 'helpful)

(defun helpful--reference-count (references)
  "Say how many REFERENCES there are."
  (let ((count 0) (files (length references)))
    (dolist (file references)
      (dolist (reference (cdr file))
        (setq count (+ count (nth 1 reference)))))
    (format "%d reference%s in %d file%s"
            count (if (= count 1) "" "s") files (if (= files 1) "" "s"))))

(defun helpful--format-reference (reference width path)
  "Return a line for REFERENCE in PATH, with its count at column WIDTH."
  (let* ((head (nth 2 reference))
         (space (string-match " " head))
         (name (if space (substring head (1+ space)) head)))
    (concat
     "  "
     (propertize
      (concat (if space (propertize (concat (substring head 0 (1+ space)))
                                    'face 'font-lock-keyword-face)
                "")
              (propertize name 'face 'font-lock-function-name-face))
      'helpful-path path
      'helpful-pos (nth 0 reference))
     (if (= (nth 1 reference) 1) ""
       (concat (make-string (max 1 (- width (length head))) ?\s)
               (propertize (format "%d times" (nth 1 reference))
                           'face 'font-lock-comment-face))))))

(defun helpful--format-references (references most)
  "Return a string that shows REFERENCES, but not more than MOST if not nil."
  (let ((left (or most 1000000)) (hidden 0) (lines nil)
        (width (+ 2 (-max (cons 0 (--mapcat (--map (length (nth 2 it)) (cdr it))
                                            references))))))
    (dolist (file references)
      (if (<= left 0)
          (setq hidden (+ hidden (length (cdr file))))
        (push (helpful--navigate-button (f-abbrev-project (car file)) (car file)
                                        (nth 0 (cadr file)) helpful--sym)
              lines)
        (dolist (reference (cdr file))
          (if (<= left 0)
              (setq hidden (1+ hidden))
            (push (helpful--format-reference reference width (car file)) lines)
            (setq left (1- left))))))
    (when (> hidden 0)
      (push (propertize (format "... and %d more" hidden)
                        'face 'font-lock-comment-face)
            lines))
    (s-join "\n" (nreverse lines))))

(defun f-abbrev-project (path)
  "Return PATH from the directory of the editor's sources, or abbreviated."
  (if (string-match "/\\(\\(?:lisp\\|src\\)/[^/]+\\(?:/[^/]+\\)?\\)\\'" path)
      (match-string 1 path)
    (f-abbrev path)))

(defun helpful--primitive-p (sym callable-p)
  "Return t if SYM is defined in C."
  (let ((definition (helpful--definition sym callable-p)))
    (if definition
        (s-ends-with-p ".c" (nth 0 definition))
      (and callable-p (helpful--runtime-p sym)))))

(defun helpful--runtime-p (sym)
  "Is the function SYM part of the runtime of Monad?"
  (let ((function (and (symbolp sym) (fboundp sym) (symbol-function sym))))
    (and (procedure? function)
         (s-starts-with-p "builtin-" (format "%s" (procedure-name function))))))

(defun helpful--sym-value (sym buf)
  "Return the value of SYM in BUF."
  (cond
   ;; If we're given a buffer, look up the variable in that buffer.
   (buf
    (with-current-buffer buf
      (symbol-value sym)))
   ;; If we don't have a buffer, and this is a buffer-local variable,
   ;; ensure we return the default value.
   ((local-variable-if-set-p sym)
    (default-value sym))
   ;; Otherwise, just return the value in the current buffer, which is
   ;; the global value.
   (t
    (symbol-value sym))))

(defun helpful--insert-section-break ()
  "Insert section break into helpful buffer."
  (insert "\n\n"))

(defun helpful--make-source-button (definition)
  "Return a button that goes to DEFINITION."
  (helpful--navigate-button (file-name-nondirectory (nth 0 definition))
                            (nth 0 definition)
                            (helpful--code-start definition)
                            (or (nth 3 definition) helpful--sym)))

(defun helpful--make-toggle-button (sym buffer)
  "Make toggle button for SYM in BUFFER."
  (helpful--button
   "Toggle"
   'helpful-toggle-button
   'symbol sym
   'buffer buffer))

(defun helpful--make-set-button (sym buffer)
  "Make set button for SYM in BUFFER."
  (helpful--button
   "Set"
   'helpful-set-button
   'symbol sym
   'buffer buffer))

(defun helpful--make-toggle-literal-button ()
  "Make set button for SYM in BUFFER."
  (helpful--button
   (if helpful--view-literal
       ;; TODO: only offer for strings that have newlines, tabs or
       ;; properties.
       "Pretty view"
     "View as literal")
   'helpful-view-literal-button))

(defun helpful--make-customize-button (sym)
  "Make customize button for SYM."
  (helpful--button
   "Customize"
   'helpful-customize-button
   'symbol sym))

(defun helpful--make-references-button (sym callable-p)
  "Make references button for SYM."
  (helpful--button
   "Find all references"
   'helpful-all-references-button
   'symbol sym
   'callable-p callable-p))

(defun helpful--make-callees-button (sym source)
  (helpful--button
   "Functions it uses"
   'helpful-callees-button
   'symbol sym
   'source source))

(defun helpful--join-and (items)
  "Join a list of strings with commas and \"and\"."
  (cond
   ((= (length items) 0)
    "")
   ((= (length items) 1)
    (car items))
   (t
    (format "%s and %s"
            (s-join ", " (-drop-last 1 items))
            (-last-item items)))))

(defun helpful--summary (sym callable-p definition)
  "Return a one sentence summary for SYM."
  (let* ((canonical-sym (helpful--canonical-symbol sym callable-p))
         (alias-p (not (eq canonical-sym sym)))
         (words
          (-non-nil
           (list
            (if (and callable-p (commandp sym)) "interactive")
            (if (and (not callable-p) (helpful--option-p sym definition))
                "customizable")
            (if (and (not callable-p) (local-variable-if-set-p sym))
                "buffer-local"))))
         (kind
          (cond
           (alias-p
            (concat (if callable-p "function alias for " "alias for ")
                    (helpful--button
                     (symbol-name canonical-sym)
                     'helpful-describe-exactly-button
                     'symbol canonical-sym
                     'callable-p callable-p)
                    ","))
           ((not callable-p) "variable")
           ((special-form-p sym) "special form")
           ((macrop sym) "macro")
           ((helpful--kbd-macro-p sym) "keyboard macro")
           (t "function")))
         (first (or (car words) kind)))
    (s-word-wrap
     70
     (concat (propertize (helpful--format-symbol sym) 'face 'bold)
             (if (string-match "\\`[aeiou]" first) " is an " " is a ")
             (if words (concat (helpful--join-and words) " ") "")
             kind
             (cond (definition
                    (concat " defined in "
                            (helpful--make-source-button definition)))
                   ((helpful--primitive-p sym callable-p)
                    " built into Monad")
                   (t " without a source file"))
             "."))))

(defun helpful--option-p (sym definition)
  "Is SYM, which has DEFINITION, made with `defcustom'?"
  (or (get sym 'custom-type)
      (and definition
           (s-starts-with-p "(defcustom"
                            (source-text (nth 0 definition) (nth 1 definition)
                                         (nth 2 definition))))))

(defun helpful--callees (source sym)
  "Return the functions that SOURCE, the text of SYM's definition, calls."
  (let (functions)
    (with-temp-buffer
      (insert source)
      (goto-char (point-min))
      (while (re-search-forward "\\(?:(\\|#'\\)\\([^][ \t\n()\"'`,;]+\\)" nil t)
        (let ((name (intern (match-string 1))))
          (when (and (not (eq name sym)) (functionp name)
                     (not (memq name functions)))
            (push name functions)))))
    functions))

(defun helpful--hook-p (symbol value)
  "Does SYMBOL look like a hook?"
  (and
   (or
    (s-ends-with-p "-hook" (symbol-name symbol))
    ;; E.g. `after-change-functions', which can be used with
    ;; `add-hook'.
    (s-ends-with-p "-functions" (symbol-name symbol)))
   (consp value)))

(defun helpful--format-value (sym value)
  "Format VALUE as a string."
  (cond
   (helpful--view-literal
    (helpful--syntax-highlight (helpful--pretty-print value)))
   ;; Allow strings to be viewed with properties rendered in
   ;; Emacs, rather than as a literal.
   ((stringp value)
    value)
   ;; Allow keymaps to be viewed with keybindings shown and
   ;; links to the commands bound.
   ((keymapp value)
    (helpful--format-keymap value))
   ((helpful--hook-p sym value)
    (helpful--format-hook value))
   (t
    (helpful--pretty-print value))))

(defun helpful--original-value (sym)
  "Return the original value for SYM, if any.

If SYM has an original value, return it in a list. Return nil
otherwise."
  (let ((definition (helpful--definition sym nil)))
    (when (and definition (helpful--option-p sym definition))
      (ignore-errors
        (list (eval (nth 2 (read (source-text (nth 0 definition)
                                              (nth 1 definition)
                                              (nth 2 definition))))))))))

(defun helpful--original-value-differs-p (sym)
  "Return t if SYM has an original value, and its current
value is different."
  (let ((orig-val-list (helpful--original-value sym)))
    (and (consp orig-val-list)
         (not (equal (car orig-val-list)
                     (symbol-value sym))))))

(defun helpful-update ()
  "Update the current *Helpful* buffer to the latest
state of the current symbol."
  (interactive)
  (if helpful--references-of
      (helpful--show-references helpful--references-of)
    (helpful--update)))

(defun helpful--update ()
  (unless (buffer-live-p helpful--associated-buffer)
    (setq helpful--associated-buffer nil))
  (setq helpful--found nil helpful--pairs nil)
  (let* ((sym helpful--sym)
         (callable-p helpful--callable-p)
         (val (unless callable-p
                (helpful--sym-value sym helpful--associated-buffer)))
         (inhibit-read-only t)
         (start-line (line-number-at-pos))
         (start-column (current-column))
         (definition (helpful--definition sym callable-p))
         (aliases (helpful--aliases sym callable-p)))
    (erase-buffer)

    (insert (helpful--summary sym callable-p definition))

    (when (helpful--obsolete-info sym callable-p)
      (insert
       "\n\n"
       (helpful--format-obsolete-info sym callable-p)))

    (when (and callable-p (not (helpful--kbd-macro-p sym)))
      (helpful--insert-section-break)
      (insert
       (helpful--heading "Signature")
       (helpful--highlight-signature (helpful--signature sym definition)))
      (let ((type (and (symbolp sym) (definition-type sym))))
        ;; Say nothing if Monad could not tell either.
        (when (and type (not (string-match "[_?]" type)))
          (insert "\n" (propertize type 'face 'font-lock-type-face)))))

    (when (not callable-p)
      (helpful--insert-section-break)
      (helpful--insert-value sym val))

    (let ((docstring (helpful--docstring sym callable-p definition))
          (version-info (unless callable-p
                          (helpful--version-info sym))))
      (when (or docstring version-info)
        (helpful--insert-section-break)
        (insert
         (helpful--heading "Documentation"))
        (when docstring
          (insert (helpful--format-docstring docstring)))
        (when version-info
          (insert "\n\n" (s-word-wrap 70 version-info)))))

    ;; Show keybindings.
    ;; TODO: allow users to conveniently add and remove keybindings.
    (when (and callable-p (commandp sym))
      (helpful--insert-section-break)
      (insert
       (helpful--heading "Key Bindings")
       (helpful--format-keys sym aliases)))

    (helpful--insert-section-break)
    (insert (helpful--heading "References"))
    (let ((references (source-references sym)))
      (insert
       (if references
           (concat (helpful--reference-count references) "\n"
                   (helpful--format-references references
                                               helpful-max-references))
         (format "Nothing refers to %s." sym))
       "\n\n")
      (when references
        (insert (helpful--make-references-button sym callable-p) " "))
      (when (and definition callable-p
                 (not (helpful--primitive-p sym t)))
        (insert (helpful--make-callees-button
                 sym (source-text (nth 0 definition) (nth 1 definition)
                                  (nth 2 definition))))))

    (when aliases
      (helpful--insert-section-break)
      (insert
       (helpful--heading "Aliases")
       (s-join "\n" (--map (helpful--format-alias it callable-p)
                           aliases))))

    (helpful--insert-section-break)
    (insert (helpful--heading "Source Code"))
    (if definition
        (let ((c (s-ends-with-p ".c" (nth 0 definition))))
          (insert
           (propertize (if c "// Defined in " ";; Defined in ")
                       'face 'font-lock-comment-face)
           (helpful--navigate-button (f-abbrev (nth 0 definition))
                                     (nth 0 definition)
                                     (helpful--code-start definition)
                                     (or (nth 3 definition) sym))
           "\n"
           (helpful--source definition)))
      (insert (propertize
               (if (helpful--primitive-p sym callable-p)
                   ";; Its compiler and runtime have this function themselves."
                 ";; It was not defined in a file.")
               'face 'font-lock-comment-face)))

    (-when-let (formatted-props (helpful--format-properties sym))
      (helpful--insert-section-break)
      (insert
       (helpful--heading "Symbol Properties")
       formatted-props))
    (insert "\n")

    (goto-char (point-min))
    (forward-line (1- start-line))
    (move-to-column start-column)
    (setq helpful--first-display nil)
    (setq helpful--found nil helpful--pairs nil)
    (set-buffer-modified-p nil)))

(defun helpful--insert-value (sym val)
  "Insert the section about VAL, the value of the variable SYM."
  (let* ((multiple-views-p
          (or (stringp val)
              (keymapp val)
              (helpful--hook-p sym val))))
    (when helpful--first-display
      (if (stringp val)
          ;; For strings, it's more intuitive to display them as
          ;; literals, so "1" and 1 are distinct.
          (setq helpful--view-literal t)
        ;; For everything else, prefer the pretty view if available.
        (setq helpful--view-literal nil)))
    (insert
     (helpful--heading
      (cond
       ;; Buffer-local variable and we're looking at the value in
       ;; a specific buffer.
       ((and
         helpful--associated-buffer
         (local-variable-p sym helpful--associated-buffer))
        (format "Value in %s"
                (helpful--button
                 (format "#<buffer %s>" (buffer-name helpful--associated-buffer))
                 'helpful-buffer-button
                 'buffer helpful--associated-buffer
                 'position nil)))
       ;; Buffer-local variable but default/global value.
       ((local-variable-if-set-p sym)
        "Global Value")
       ;; This variable is not buffer-local.
       (t "Value")))
     (helpful--format-value sym val)
     "\n\n")
    (when (helpful--original-value-differs-p sym)
      (insert
       (helpful--heading "Original Value")
       (helpful--format-value
        sym
        (car (helpful--original-value sym)))
       "\n\n"))
    (when multiple-views-p
      (insert (helpful--make-toggle-literal-button) " "))

    (when (local-variable-if-set-p sym)
      (insert
       (helpful--button
        "Buffer values"
        'helpful-associated-buffer-button
        'symbol sym
        'prompt-p t)
       " "
       (helpful--button
        "Global value"
        'helpful-associated-buffer-button
        'symbol sym
        'prompt-p nil)
       " "))
    (when (memq (helpful--sym-value helpful--sym helpful--associated-buffer) '(nil t))
      (insert (helpful--make-toggle-button helpful--sym helpful--associated-buffer) " "))
    (insert (helpful--make-set-button helpful--sym helpful--associated-buffer))
    (when (helpful--option-p helpful--sym (helpful--definition helpful--sym nil))
      (insert " " (helpful--make-customize-button helpful--sym)))))

(defun helpful--format-argument (arg)
  "Format ARG (a symbol) according to Emacs help conventions."
  (let ((arg-str (symbol-name arg)))
    (if (s-starts-with-p "&" arg-str)
        arg-str
      (s-upcase arg-str))))

(defun helpful--format-symbol (sym)
  "Format symbol as a string, escaping as necessary."
  ;; Arguably this is an Emacs bug. We should be able to use
  ;; (format "%S" sym)
  ;; but that converts foo? to "foo\\?". You can see this in other
  ;; parts of the Emacs UI, such as ERT.
  (s-replace " " "\\ " (format "%s" sym)))

;; TODO: this is broken for -any?.
(defun helpful--signature (sym definition)
  "Get the signature for function SYM, as a string.
For example, \"(some-func FOO &optional BAR)\"."
  (let* ((docstring (and (symbolp sym) (documentation sym)))
         (split (and docstring (help-split-fundoc docstring sym)))
         (arguments (helpful--arguments sym definition)))
    (cond
     ((car split)
      (replace-regexp-in-string "\\\\=\\(['\\`‘’]\\)" "\\1" (car split) t))
     ((null arguments)
      (format "(%s)" (helpful--format-symbol sym)))
     (t
      (format "(%s %s)" (helpful--format-symbol sym)
              (s-join " " (-map #'helpful--format-argument arguments)))))))

(defun helpful--arguments (sym definition)
  "Return the parameters of the function SYM, which has DEFINITION."
  (let ((text (and definition
                   (source-text (nth 0 definition) (nth 1 definition)
                                (nth 2 definition)))))
    (cond
     ((null text) (helpful--arity-arguments sym nil))
     ((s-ends-with-p ".c" (nth 0 definition))
      (helpful--arity-arguments sym (helpful--c-parameters text (nth 3 definition))))
     (t (helpful--lisp-parameters text)))))

(defun helpful--lisp-parameters (text)
  "Return the parameters in TEXT, the source of a Lisp function."
  (let ((form (ignore-errors (read text))))
    (cond
     ((not (consp form)) nil)
     ;; (define (NAME PARAMETER...) ...), with [NAME :: TYPE] and . REST
     ((and (eq (car form) 'define) (consp (nth 1 form)))
      (helpful--plain-parameters (cdr (nth 1 form))))
     ((and (eq (car form) 'define) (eq (car-safe (nth 2 form)) 'lambda))
      (helpful--plain-parameters (nth 1 (nth 2 form))))
     ((memq (car form) '(define-minor-mode define-globalized-minor-mode))
      '(&optional arg))
     ((memq (car form) '(define-derived-mode defalias define)) nil)
     (t (helpful--plain-parameters (nth 2 form))))))

(defun helpful--plain-parameters (list)
  "Return the names in LIST, which can have types and a tail."
  (let (names)
    (while (consp list)
      (let ((item (car list)))
        (push (cond ((vectorp item) (aref item 0))
                    ((consp item) (car item))
                    (t item))
              names))
      (setq list (cdr list)))
    (when list
      (push '&rest names)
      (push list names))
    (-map (lambda (name) (if (symbolp name) name (intern (format "%s" name))))
          (nreverse names))))

(defun helpful--c-parameters (text name)
  "Return the names of the parameters of the function NAME of C in TEXT."
  (when (and name
             (string-match (concat "\\_<" (regexp-quote name) "(\\([^)]*\\))") text))
    (let (names)
      (dolist (parameter (split-string (match-string 1 text) "," t "[ \t\n]+"))
        (when (string-match "\\([A-Za-z0-9_]+\\)\\'" parameter)
          (let ((word (match-string 1 parameter)))
            (unless (equal word "void")
              (push (intern (s-replace "_" "-" word)) names)))))
      (nreverse names))))

(defun helpful--arity-arguments (sym names)
  "Return parameters for SYM with NAMES, or made up ones, from its arity."
  (let* ((arity (and (functionp sym) (ignore-errors (func-arity sym))))
         (least (or (car-safe arity) 0))
         (most (cdr-safe arity))
         (count (cond ((integerp most) most) (t (1+ least))))
         (arguments nil) (i 0)
         ;; The documentation may name the only one.
         (mentioned (and (= count 1) (null names)
                         (helpful--mentioned-argument sym))))
    (while (< i count)
      (cond ((and (= i least) (integerp most)) (push '&optional arguments))
            ((and (= i least) most) (push '&rest arguments)))
      (push (or (nth i names)
                (if (and (= i least) (not (integerp most))) 'arguments
                  mentioned)
                (intern (format "arg%d" (1+ i))))
            arguments)
      (setq i (1+ i)))
    (nreverse arguments)))

(defun helpful--mentioned-argument (sym)
  "Return the first word in capitals in the documentation of SYM."
  (let ((docstring (or (documentation sym) "")) (case-fold-search nil))
    (when (string-match "\\_<[A-Z][A-Z-]+\\_>" docstring)
      (intern (downcase (match-string 0 docstring))))))

(defun helpful--highlight-signature (signature)
  "Return SIGNATURE with faces."
  (let ((result (copy-sequence signature)))
    (when (string-match "\\`(\\([^ )]+\\)" result)
      (put-text-property (match-beginning 1) (match-end 1)
                         'face 'font-lock-function-name-face result))
    (let ((start 0))
      (while (string-match "\\(&[a-z]+\\)" result start)
        (setq start (match-end 0))
        (put-text-property (match-beginning 0) start
                           'face 'font-lock-type-face result)))
    result))

(defun helpful--format-obsolete-info (sym callable-p)
  (-let [(use _ date) (helpful--obsolete-info sym callable-p)]
    (helpful--format-docstring
     (s-word-wrap
      70
      (format "This %s is obsolete%s%s"
              (helpful--kind-name sym callable-p)
              (if date (format " since %s" date)
                "")
              (cond ((stringp use) (concat "; " use))
                    (use (format "; use `%s' instead." use))
                    (t ".")))))))

(defun helpful--docstring (sym callable-p definition)
  "Get the docstring for SYM.
Note that this returns the raw docstring, including \\=\\=
escapes that are used by `substitute-command-keys'.
What C has no docstring for is described by the comment above it."
  (let ((docstring (if callable-p (documentation sym t)
                     (documentation-property sym 'variable-documentation t))))
    (when (and docstring callable-p)
      (setq docstring (or (cdr-safe (help-split-fundoc docstring sym))
                          docstring)))
    (when (or (null docstring) (equal docstring ""))
      (setq docstring (helpful--source-comment definition)))
    docstring))

(defun helpful--source-comment (definition)
  "Return the text of the comment above DEFINITION in C, or nil."
  (let ((start (and definition (nth 3 definition)
                    (helpful--code-start definition))))
    (when (and start (> start (nth 1 definition)))
      (let ((text (source-text (nth 0 definition) (nth 1 definition) start)))
        (s-trim (replace-regexp-in-string
                 "\\`/\\*+[ \t]*\\|[ \t]*\\*+/[ \t\n]*\\'\\|^[ \t]*\\(?:\\*\\|//\\)[ \t]?\\|^[ \t]+"
                 "" text))))))

(defun helpful--read-symbol (prompt default-val kind)
  "Read the name of a KIND of thing from the minibuffer, with completion.
KIND is `function', `command' or `variable'.  Returns the symbol."
  (intern (read-symbol-name
           (if default-val
               (format "%s (default %s): "
                       (replace-regexp-in-string ": *\\'" "" prompt) default-val)
             prompt)
           kind (if default-val (symbol-name default-val)))))

(defun helpful--update-and-switch-buffer (symbol callable-p)
  "Update and switch to help buffer for SYMBOL."
  (setq helpful--found nil helpful--pairs nil)
  (let ((buf (helpful--buffer symbol callable-p)))
    (with-current-buffer buf
      (helpful--update))
    (funcall helpful-switch-buffer-function buf)))

;;;###autoload
(defun helpful-function (symbol)
  "Show help for function named SYMBOL.

See also `helpful-macro', `helpful-command' and `helpful-callable'."
  (interactive
   (list (helpful--read-symbol
          "Function: "
          (helpful--callable-at-point)
          'function)))
  (helpful--update-and-switch-buffer symbol t))

;;;###autoload
(defun helpful-command (symbol)
  "Show help for interactive function named SYMBOL.

See also `helpful-function'."
  (interactive
   (list (helpful--read-symbol
          "Command: "
          (helpful--callable-at-point)
          'command)))
  (helpful--update-and-switch-buffer symbol t))

;;;###autoload
(defun helpful-key (key-sequence)
  "Show help for interactive command bound to KEY-SEQUENCE."
  (interactive
   (list (read-key-sequence "Press key: ")))
  (let* ((binding (key-binding key-sequence))
         (name (help--command-name binding))
         (sym (and name (intern name))))
    (cond
     ((null binding)
      (user-error "No command is bound to %s" key-sequence))
     ((and sym (fboundp sym))
      (helpful--update-and-switch-buffer sym t))
     (t
      (user-error "%s runs a command without a name" key-sequence)))))

;;;###autoload
(defun helpful-macro (symbol)
  "Show help for macro named SYMBOL."
  (interactive
   (list (helpful--read-symbol
          "Macro: "
          (helpful--callable-at-point)
          'function)))
  (helpful--update-and-switch-buffer symbol t))

;;;###autoload
(defun helpful-callable (symbol)
  "Show help for function, macro or special form named SYMBOL.

See also `helpful-macro', `helpful-function' and `helpful-command'."
  (interactive
   (list (helpful--read-symbol
          "Callable: "
          (helpful--callable-at-point)
          'function)))
  (helpful--update-and-switch-buffer symbol t))

(defun helpful--variable-p (symbol)
  "Return non-nil if SYMBOL is a variable."
  (or (get symbol 'variable-documentation)
      (and (boundp symbol)
           (not (keywordp symbol))
           (not (eq symbol nil))
           (not (eq symbol t)))))

(defun helpful--bound-p (symbol)
  "Return non-nil if SYMBOL is a variable, callable, or face.

This differs from `boundp' because we do not consider nil, t
or :foo."
  (or (fboundp symbol)
      (helpful--variable-p symbol)
      (facep symbol)))

(defun helpful--convert-c-name (symbol var)
  "Convert SYMBOL from a C name to an Elisp name.
E.g. convert `Fmake_string' to `make-string' or
`Vgc_cons_percentage' to `gc-cons-percentage'. Interpret
SYMBOL as variable name if VAR, else a function name. Return
nil if SYMBOL doesn't begin with \"F\" or \"V\"."
  (let ((string (symbol-name symbol))
        (prefix (if var "V" "F")))
    (when (s-starts-with-p prefix string)
      (intern
       (s-chop-prefix
        prefix
        (s-replace "_" "-" string))))))

(defun helpful--disambiguate (sym choices)
  "Ask which of CHOICES is meant with SYM, and call its function.

CHOICES is a list of tuples of the form (FN DESC CHAR), where

  CHAR is the input character associated with the choice
  DESC is a short description of the choice to display in the prompt.
  FN is the function being chosen, which takes SYM as an argument."
  (let* ((prompt (format "%s is ambiguous: describe %s ? " sym
                         (mapconcat (lambda (choice) (nth 1 choice)) choices " / ")))
         (choice nil))
    (while (null choice)
      (let ((input (read-char prompt)))
        (setq choice (--first (eq (nth 2 it) input) choices))))
    (funcall (car choice) sym)))

;;;###autoload
(defun helpful-symbol (symbol)
  "Show help for SYMBOL, a variable, function, macro, or face.

See also `helpful-callable' and `helpful-variable'."
  (interactive
   (list (helpful--read-symbol
          "Symbol: "
          (helpful--symbol-at-point)
          'function)))
  (let (choices)
    (when-let (c-var-sym (helpful--convert-c-name symbol t))
      (push (list (lambda (_) (helpful-variable c-var-sym))
                  "c-style [V]ariable" ?V)
            choices))
    (when-let (c-fn-sym (helpful--convert-c-name symbol nil))
      (push (list (lambda (_) (helpful-callable c-fn-sym))
                  "c-style [F]unction" ?F)
            choices))
    (when (fboundp symbol)
      (push (list #'helpful-callable "[c]allable" ?c) choices))
    (when (boundp symbol)
      (push (list #'helpful-variable "[v]ariable" ?v) choices))
    (when (facep symbol)
      (push (list (lambda (face)
                    (describe-face face)
                    (funcall helpful-switch-buffer-function (help-buffer)))
                  "[f]ace" ?f)
            choices))
    (cond
     ((null choices)
      (user-error "Not bound: %S" symbol))
     ((= 1 (length choices))
      (funcall (caar choices) symbol))
     (t (helpful--disambiguate symbol choices)))))

;;;###autoload
(defun helpful-variable (symbol)
  "Show help for variable named SYMBOL."
  (interactive
   (list (helpful--read-symbol
          "Variable: "
          (helpful--variable-at-point)
          'variable)))
  (helpful--update-and-switch-buffer symbol nil))

(defun helpful--variable-at-point-exactly ()
  "Return the symbol at point, if it's a bound variable."
  (let ((var (variable-at-point)))
    ;; `variable-at-point' uses 0 rather than nil to signify no symbol
    ;; at point (presumably because 'nil is a symbol).
    (unless (symbolp var)
      (setq var nil))
    (when (helpful--variable-p var)
      var)))

(defun helpful--variable-at-point ()
  "Return the variable exactly under point, or defined at point."
  (helpful--variable-at-point-exactly))

(defun helpful--callable-at-point ()
  (let ((sym (symbol-at-point))
        (enclosing-sym (function-called-at-point)))
    (if (fboundp sym)
        sym
      enclosing-sym)))

(defun helpful--symbol-at-point-exactly ()
  "Return the symbol at point, if it's bound."
  (let ((sym (symbol-at-point)))
    (when (helpful--bound-p sym)
      sym)))

(defun helpful--symbol-at-point ()
  "Find the most relevant symbol at or around point.
Returns nil if nothing found."
  (or
   (helpful--symbol-at-point-exactly)
   (helpful--callable-at-point)
   (helpful--variable-at-point)))

;;;###autoload
(defun helpful-at-point ()
  "Show help for the symbol at point."
  (interactive)
  (-if-let (symbol (helpful--symbol-at-point))
      (helpful-symbol symbol)
    (user-error "There is no symbol at point.")))

(defun helpful--imenu-index ()
  "Return a list of headings in the current buffer, suitable for
imenu."
  (let (headings)
    (goto-char (point-min))
    (while (not (eobp))
      (when (eq (helpful--face-at (point)) 'helpful-heading)
        (push
         (cons
          (buffer-substring-no-properties
           (line-beginning-position) (line-end-position))
          (line-beginning-position))
         headings))
      (forward-line))
    (nreverse headings)))

(defun helpful--flash-region (start end)
  "Temporarily highlight region from START to END."
  (let ((overlay (make-overlay start end)))
    (overlay-put overlay 'face 'highlight)
    (run-with-timer 1.5 nil 'delete-overlay overlay)))

(defun helpful-visit-reference ()
  "Do what the button at point does, or go to the place that it shows.
In the source code this is the same character in its file."
  (interactive)
  (let ((path (get-text-property (point) 'helpful-path))
        (pos (get-text-property (point) 'helpful-pos)))
    (cond
     ((button-at (point)) (push-button (point)))
     ((null (and path pos))
      (user-error "Nothing to visit here; TAB goes to the next button"))
     ((get-text-property (point) 'helpful-pos-is-start)
      (let ((start (point)))
        (while (and (> start (point-min))
                    (get-text-property (1- start) 'helpful-pos-is-start))
          (setq start (or (previous-single-property-change
                           start 'helpful-pos-is-start)
                          (point-min))))
        (let ((offset (- (point) start)) (sym helpful--sym))
          (switch-to-buffer (find-function--buffer path))
          (helpful--goto-char-widen (+ pos offset))
          (recenter)
          (helpful--flash-region (line-beginning-position)
                                 (line-end-position)))))
     (t (helpful--visit path pos helpful--sym)))))

(defun helpful-kill-buffers ()
  "Kill all `helpful-mode' buffers.

See also `helpful-max-buffers'."
  (interactive)
  (dolist (buffer (buffer-list))
    (when (eq (buffer-local-value 'major-mode buffer) 'helpful-mode)
      (kill-buffer buffer))))

(defun helpful--move-to-heading (step)
  "Go to the next heading in the direction of STEP, and center it."
  (let ((at nil) (line (line-beginning-position)) (start (point)))
    (save-excursion
      (goto-char line)
      (while (and (null at) (zerop (forward-line step)) (not (eobp)))
        (when (eq (helpful--face-at (point)) 'helpful-heading)
          (setq at (point)))
        (when (and (bobp) (< step 0) (null at)) (setq at 'none))))
    (if (numberp at)
        (progn (goto-char at) (recenter))
      (goto-char start)
      (message "No more helpful headings %s this point"
               (if (> step 0) "after" "before")))))

(defun helpful--face-at (position)
  "Return the name of the face at POSITION."
  (let ((face (get-text-property position 'face)))
    (if (eql face (face-id-from-name "helpful-heading")) 'helpful-heading face)))

(defun helpful-next-heading ()
  "Move to the next section and center it."
  (interactive)
  (helpful--move-to-heading 1))

(defun helpful-previous-heading ()
  "Move to the previous section and center it."
  (interactive)
  (helpful--move-to-heading -1))

(defvar helpful-mode-map
  (let* ((map (make-sparse-keymap)))
    (define-key map (kbd "g") 'helpful-update)
    (define-key map (kbd "RET") 'helpful-visit-reference)
    (define-key map (kbd "s") 'helpful-visit-source)
    (define-key map (kbd "TAB") 'forward-button)
    (define-key map (kbd "<backtab>") 'backward-button)
    (define-key map (kbd "S-TAB") 'backward-button)
    (define-key map (kbd "n") 'helpful-next-heading)
    (define-key map (kbd "p") 'helpful-previous-heading)
    (define-key map (kbd "q") 'quit-window)
    map)
  "Keymap for `helpful-mode'.")

(define-derived-mode helpful-mode special-mode "Helpful"
  "Major mode for *Helpful* buffers."
  (use-local-map helpful-mode-map)
  (setq-local imenu-create-index-function #'helpful--imenu-index)
  (setq-local truncate-lines nil)
  (setq-local word-wrap t)
  (set-buffer-body-width helpful-body-width))

(provide 'helpful)
;;; helpful.el ends here
