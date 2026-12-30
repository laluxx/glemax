;;; capf.el --- What there is to complete at point  -*- lexical-binding: t; -*-

;; Functions for `completion-at-point-functions', from the most to the least
;; certain: names of files, the symbols of Lisp and Monad, the words of the
;; buffer.  Each says the kind of a candidate, for its icon, and where it is
;; and what is said of it, for the popups of corfu.el.

;;; Files

(defun file-completion-at-point ()
  "Complete the name of a file at point, if what is there has a slash."
  (let* ((end (point))
         (start (save-excursion
                  (skip-chars-backward "^ \t\n\"'`<>(){}[],;=|")
                  (point)))
         (name (buffer-substring-no-properties start end)))
    (when (and (string-match-p "\\`\\(~\\|\\.\\.?\\)?/\\|\\`[^/ ]+/" name)
               (not (string-match-p "\\`//\\|://" name))
               (let ((directory (file-name-directory name)))
                 (and directory (file-directory-p directory))))
      (list start end #'completion-file-name-table
            :exclusive 'no
            :annotation-function #'capf--file-annotation
            :company-kind (lambda (name)
                            (if (string-suffix-p "/" name) 'folder 'file))))))

(defun capf--file-annotation (name)
  "Return what kind of file NAME is."
  (if (string-suffix-p "/" name) "Directory" "File"))

;;; Words of the buffer

(defvar capf--places nil
  "Hash table of the words that were offered, with their places.")

(defun capf--kind-of-place (place)
  "Return the kind of the word at PLACE by how it is highlighted."
  (let* ((face (get-text-property place 'face))
         (face (if (consp face) (car face) face)))
    (cond ((null face) nil)
          ((memq face '(font-lock-function-name-face font-lock-function-call-face))
           'function)
          ((memq face '(font-lock-type-face)) 'class)
          ((memq face '(font-lock-variable-name-face font-lock-variable-use-face))
           'variable)
          ((memq face '(font-lock-property-name-face font-lock-property-use-face))
           'property)
          ((memq face '(font-lock-keyword-face)) 'keyword)
          ((memq face '(font-lock-constant-face)) 'constant)
          ((memq face '(font-lock-number-face)) 'numeric)
          ((memq face '(font-lock-builtin-face)) 'macro)
          ((memq face '(font-lock-preprocessor-face)) 'module)
          (t 'text))))

(defun capf--place (name)
  "Return where the word NAME is, or nil."
  (and capf--places (gethash (substring-no-properties name) capf--places)))

(defun capf--word-kind (name)
  "Return the kind of the word NAME."
  (let ((place (capf--place name)))
    (or (and place (capf--kind-of-place place))
        (and place (eq (char-after (+ place (length name))) ?\() 'function)
        'text)))

(defun capf--word-location (name)
  "Return where the word NAME is as (BUFFER . POSITION)."
  (let ((place (capf--place name)))
    (and place (cons (current-buffer) place))))

(defun capf--offer (found)
  "Remember the places of FOUND, a list of (WORD . PLACE); return the words."
  (setq capf--places (make-hash-table :test 'equal))
  (dolist (word found) (puthash (car word) (cdr word) capf--places))
  (mapcar #'car found))

(defun capf--symbol-bounds ()
  "Return the bounds of the symbol that point is in or after."
  (let ((end (point)))
    (cons (save-excursion (skip-syntax-backward "w_") (point))
          (save-excursion (skip-syntax-forward "w_") (max end (point))))))

(defcustom word-completion-limit 2000
  "The most words of the buffer to offer, the nearest to point first."
  :type 'natnum)

(defun word-completion-at-point ()
  "Complete a word from the others in the buffer, those near point first."
  (let* ((bounds (capf--symbol-bounds)) (start (car bounds)))
    (when (< start (point))
      ;; Taken once: nothing but the word at point changes meanwhile.
      (let ((words nil) (taken nil))
        (list start (cdr bounds)
              (completion-table-with-metadata
               (lambda (string predicate action)
                 (unless taken
                   (setq taken t)
                   (setq words (capf--offer
                                (buffer-words "" word-completion-limit))))
                 (complete-with-action action words string predicate))
               '((category . word) (display-sort-function . identity)))
              :exclusive 'no
              :company-kind #'capf--word-kind
              :company-location #'capf--word-location)))))

;;; Symbols

(defun capf--symbol-kind (name)
  "Return the kind of what the symbol called NAME is."
  (let ((symbol (intern name)))
    (cond ((and (capf--place name) (not (fboundp symbol)) (not (boundp symbol)))
           (let ((kind (capf--kind-of-place (capf--place name))))
             (if (memq kind '(nil text)) 'variable kind)))
          ((special-form-p symbol) 'keyword)
          ((macrop symbol) 'macro)
          ((commandp symbol) 'command)
          ((fboundp symbol) 'function)
          ((facep symbol) 'color)
          ((featurep symbol) 'module)
          ((keywordp symbol) 'constant)
          (t 'variable))))

(defun capf--symbol-annotation (name)
  "Return the kind of the symbol called NAME, in words."
  (let ((symbol (intern name)))
    (cond ((and (capf--place name) (not (fboundp symbol)) (not (boundp symbol)))
           "Buffer")
          (t (capitalize (symbol-name (capf--symbol-kind name)))))))

(defun capf--symbol-signature (name)
  "Return how the function called NAME is called, or what the variable holds."
  (let ((symbol (intern name)))
    (cond ((fboundp symbol)
           (condition-case nil
               (helpful--signature symbol (helpful--definition symbol t))
             (error (format "(%s)" name))))
          ((boundp symbol)
           (let ((print-length 8) (print-level 2))
             (truncate-string-to-width
              (format "%s: %S" name (symbol-value symbol)) 200 nil nil "…"))))))

(defun capf--quoted-names (text)
  "Return TEXT with the names in quotes highlighted."
  (let ((shown (copy-sequence text)) (at 0))
    (while (string-match "[`‘]\\([^`'‘’ \n]+\\)['’]" shown at)
      (add-face-text-property (match-beginning 1) (match-end 1)
                              'font-lock-constant-face nil shown)
      (setq at (match-end 0)))
    shown))

(defun capf--symbol-documentation (name)
  "Return a buffer that says what the symbol called NAME is, or nil."
  (let* ((symbol (intern name))
         (signature (capf--symbol-signature name))
         (text (cond ((fboundp symbol) (documentation symbol))
                     ((boundp symbol)
                      (documentation-property symbol 'variable-documentation)))))
    (when signature
      (with-current-buffer (get-buffer-create " *capf documentation*")
        (erase-buffer)
        (insert (propertize signature 'face 'font-lock-function-name-face))
        (when (and (stringp text) (not (string-blank-p text)))
          (insert "\n\n"
                  (capf--quoted-names
                   (condition-case nil (substitute-command-keys text)
                     (error text)))))
        (current-buffer)))))

(defun capf--symbol-location (name)
  "Return where the symbol called NAME is defined, as (FILE . LINE)."
  (let* ((symbol (intern name))
         (definition (and (or (fboundp symbol) (boundp symbol))
                          (helpful--definition symbol (fboundp symbol)))))
    (cond ((and definition (stringp (car definition)))
           (let ((buffer (find-file-noselect (car definition) t)))
             (cons buffer (nth 1 definition))))
          (t (capf--word-location name)))))

(defun capf--in-defun-p (place)
  "Whether PLACE is in the definition that point is in."
  (<= (car capf--defun) place (cdr capf--defun)))

(defvar capf--defun '(0 . 0) "The bounds of the definition around point.")

(defvar capf--near nil
  "Hash table of the words in the same definition, which go before the others.")

(defun capf--learn-near ()
  "Return the words of the buffer, and remember those around point."
  (setq capf--defun
        (save-excursion
          (cons (progn (condition-case nil (beginning-of-defun) (error nil)) (point))
                (progn (condition-case nil (end-of-defun) (error nil)) (point)))))
  (setq capf--near (make-hash-table :test 'equal))
  (let ((words (capf--offer (buffer-words "" word-completion-limit))) (index 0))
    (dolist (word words)
      (when (capf--in-defun-p (gethash word capf--places))
        (puthash word index capf--near)
        (setq index (1+ index))))
    words))

(defcustom symbol-completion-modes
  '(monad-mode scheme-mode emacs-lisp-mode lisp-interaction-mode
    inferior-emacs-lisp-mode)
  "Modes in which `symbol-completion-at-point' offers the editor's symbols."
  :type '(repeat symbol))

(defvar symbol-completion-anywhere nil
  "Non-nil in buffers with Lisp that have another major mode.")
(make-variable-buffer-local 'symbol-completion-anywhere)

(defun symbol-completion-at-point ()
  "Complete the name of a function or variable of the running editor.
After an open parenthesis only functions are offered."
  (when (and (or symbol-completion-anywhere
                 (apply #'derived-mode-p symbol-completion-modes))
             (not (nth 4 (syntax-ppss))))
    (let* ((bounds (capf--symbol-bounds)) (start (car bounds))
           (before (char-before start))
           (called (and before
                        (or (and (eq before ?\()
                                 ;; Not in ((name value) of let, nor in data.
                                 (not (memq (char-before (1- start)) '(?\( ?'))))
                            (and (eq before ?') (eq (char-before (1- start)) ?#)))))
           (words nil) (taken nil))
      (when (and (< start (point)) (not (eq before ?\\)))
        (list start (cdr bounds)
              (completion-table-with-metadata
               (lambda (string predicate action)
                 (unless taken
                   (setq taken t)
                   (setq words (capf--learn-near)))
                 (complete-with-action
                  action (append words (symbol-names string orderless-pattern called))
                  string predicate))
               '((category . symbol)))
              :exclusive 'no
              :annotation-function #'capf--symbol-annotation
              :company-kind #'capf--symbol-kind
              :company-docsig #'capf--symbol-signature
              :company-doc-buffer #'capf--symbol-documentation
              :company-location #'capf--symbol-location
              :company-deprecated
              (lambda (name) (get (intern name) 'byte-obsolete-info)))))))

(setq-default completion-at-point-functions
              '(file-completion-at-point symbol-completion-at-point
                word-completion-at-point))

(provide 'capf)
