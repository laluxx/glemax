;;; xref-backends.el --- Where names are defined and used  -*- lexical-binding: t; -*-

;;; Commentary:

;; Two backends for xref.el, whose commands are those of Emacs:
;;
;; - `source' is for Lisp and Monad, also in buffers without a file such as
;;   *scratch*.  It asks the index of sources (src/source_index.c), which reads
;;   the definitions of the editor in Lisp and C, the library of Monad and the
;;   buffers as they are now.
;; - `search' is for all else: it searches the files of the project for lines
;;   that look like a definition in the language of the buffer.

;;; Code:

;;; Places in a text

(cl-defstruct (xref-source-location
               (:constructor xref-make-source-location (source position)))
  source position)

(defun xref-source--buffer (source)
  "Return the buffer of SOURCE, a file or the name of a buffer."
  (if (file-name-absolute-p source) (find-file-noselect source)
    (or (get-buffer source) (user-error "Buffer %s is gone" source))))

(cl-defmethod xref-location-marker ((location xref-source-location))
  (with-current-buffer
      (xref-source--buffer (xref-source-location-source location))
    (save-restriction
      (widen)
      (copy-marker (min (point-max) (xref-source-location-position location))))))

(cl-defmethod xref-location-group ((location xref-source-location))
  (xref-source-location-source location))

(cl-defmethod xref-location-line ((location xref-source-location))
  (let ((text (source-text (xref-source-location-source location)
                           0 (xref-source-location-position location))))
    (1+ (seq-count (lambda (char) (= char ?\n)) text))))

(defun xref-source--line (source position)
  "Return the line of SOURCE from POSITION on."
  (car (split-string (source-text source position (+ position 200)) "\n")))

;;; Lisp and Monad

(defvar xref-source-modes
  '(monad-mode emacs-lisp-mode lisp-interaction-mode lisp-mode scheme-mode
    inferior-emacs-lisp-mode help-mode helpful-mode debugger-mode)
  "Modes whose names are looked up in the index of sources.")

(defun xref-source--backend ()
  "Return `source' in a buffer of Lisp or Monad."
  (and (apply #'derived-mode-p xref-source-modes) 'source))

(defun xref-source--directories ()
  "Return the directories of the project that have Lisp or Monad."
  (when-let* ((project (project-current)))
    (let ((directories nil))
      (dolist (file (project-files project))
        (when (string-match-p "\\.\\(?:mon\\|el\\)\\'" file)
          (let ((directory (file-name-directory file)))
            (unless (or (equal directory (car directories))
                        (member directory directories))
              (push directory directories)))))
      directories)))

(defun xref-source--definitions (name)
  "Return the definitions of NAME as items of xref."
  (let ((directories (xref-source--directories)) (found nil) (seen nil))
    (dolist (kind '(function variable face))
      (let ((place (source-definition (intern name) kind directories)))
        (when place
          (let* ((source (car place)) (position (nth 4 place))
                 (key (cons source position)))
            (unless (member key seen)
              (push key seen)
              (push (xref-make
                     (format "%s" (xref-source--line source position))
                     (xref-make-source-location source position))
                    found))))))
    (nreverse found)))

(cl-defmethod xref-backend-definitions ((_backend (eql 'source)) identifier)
  (or (xref-source--definitions identifier)
      (xref-search--definitions identifier)))

(cl-defmethod xref-backend-references ((_backend (eql 'source)) identifier)
  (or (mapcan
       (lambda (entry)
         (let ((source (car entry)))
           (mapcar (lambda (reference)
                     (let ((position (car reference)))
                       (xref-make-match
                        (string-trim (xref-source--whole-line source position))
                        (xref-make-source-location source position)
                        (length identifier))))
                   (cdr entry))))
       (source-references (intern identifier) (xref-source--directories)))
      (xref-search--references identifier)))

(defun xref-source--whole-line (source position)
  "Return the line of SOURCE that POSITION is in."
  (let* ((from (max 0 (- position 300)))
         (before (source-text source from position)))
    (concat (car (last (split-string before "\n")))
            (xref-source--line source position))))

(cl-defmethod xref-backend-apropos ((_backend (eql 'source)) pattern)
  (let ((regexp (if (consp pattern) (string-join pattern ".*") pattern))
        (found nil))
    (mapatoms
     (lambda (symbol)
       (when (and (string-match-p regexp (symbol-name symbol))
                  (or (fboundp symbol) (boundp symbol) (facep symbol)))
         (push (symbol-name symbol) found))))
    (mapcan #'xref-source--definitions (sort found #'string<))))

(cl-defmethod xref-backend-identifier-at-point ((_backend (eql 'source)))
  (let ((symbol (thing-at-point 'symbol)))
    (and symbol (substring-no-properties
                 (string-trim-left symbol "['`#,]+")))))

(cl-defmethod xref-backend-identifier-completion-table
  ((_backend (eql 'source)))
  (apply-partially
   #'completion-table-with-predicate obarray
   (lambda (symbol) (or (fboundp symbol) (boundp symbol) (facep symbol)))
   'strict))

;;; Everything else

(defvar xref-search-definition-regexps
  '((c-mode
     "^#[ \t]*define[ \t]+%s([^A-Za-z0-9_]|$)"
     "^[A-Za-z_][A-Za-z0-9_ \t*]*[ \t*]%s[ \t]*\\([^;]*$"
     "^%s[ \t]*\\([^;]*$"
     "^(typedef )?(struct|enum|union)[ \t]+%s[ \t]*\\{"
     "^\\}[ \t]*%s[ \t]*;"
     "^typedef[^(]*[ \t*]%s[ \t]*;"
     "^[ \t]+%s[ \t]*(=[^=;]*)?,[ \t]*(/[/*].*)?$"
     "^(static |const |_Thread_local |extern )*[A-Za-z_][A-Za-z0-9_ \t*]*[ \t*]%s(\\[[^]]*\\])*[ \t]*[=;]")
    (python-mode
     "^[ \t]*(async )?(def|class)[ \t]+%s([^A-Za-z0-9_]|$)" "^%s[ \t]*=")
    (rust-mode
     "(fn|struct|enum|trait|type|const|static|mod|union|macro_rules!)[ \t]+(mut )?%s([^A-Za-z0-9_]|$)")
    (zig-mode "(fn|const|var)[ \t]+%s([^A-Za-z0-9_]|$)")
    (sh-mode "^[ \t]*(function[ \t]+)?%s[ \t]*\\(\\)" "^[ \t]*(export |local )?%s=")
    (makefile-mode "^%s[ \t]*[:?+]?[:=]")
    (t "\\((defun|define|defvar|defconst|defmacro|defface|defcustom|defsubst|define-[a-z-]+|cl-def[a-z]+)[ \t]+[('\\[]*%s([] \t)]|$)"
       "(function|def|fn|func|class|struct|type|interface|let|const|var|val)[ \t]+%s([^A-Za-z0-9_]|$)"))
  "Extended regexps of lines that define %s, for each major mode.")

(defun xref-search--backend () 'search)

(defun xref-search--matches (regexp identifier)
  "Return the lines of the project that match REGEXP, as items of xref."
  (let* ((project (project-current))
         (default-directory (if project (project-root project)
                              default-directory))
         (case-fold-search nil) (found nil))
    (dolist (line (process-lines-ignore-status
                   "sh" "-c"
                   (format (if project "git grep -nIE --untracked -e %s 2>/dev/null"
                             "grep -nIE -e %s -- * 2>/dev/null")
                           (shell-quote-argument regexp))))
      (when (string-match "\\`\\([^:\n]+\\):\\([0-9]+\\):\\(.*\\)\\'" line)
        (let* ((file (expand-file-name (match-string 1 line)))
               (number (string-to-number (match-string 2 line)))
               (text (match-string 3 line))
               (column (or (string-match
                            (concat "\\_<" (regexp-quote identifier) "\\_>") text)
                           0)))
          (push (xref-make-match (string-trim text)
                                 (xref-make-file-location file number column)
                                 (length identifier))
                found))))
    (nreverse found)))

(defun xref-search--definitions (identifier)
  "Return the lines that seem to define IDENTIFIER."
  (let ((name (replace-regexp-in-string "[][.*+?^$(){}|\\\\]" "\\\\\\&"
                                        identifier))
        (regexps (cdr (or (seq-find (lambda (entry) (derived-mode-p (car entry)))
                                    (butlast xref-search-definition-regexps))
                          (assq t xref-search-definition-regexps)))))
    (xref-search--matches
     (mapconcat (lambda (regexp) (string-replace "%s" name regexp)) regexps "|")
     identifier)))

(defun xref-search--references (identifier)
  "Return the lines that have IDENTIFIER in them."
  (xref-search--matches
   (concat "(^|[^A-Za-z0-9_])"
           (replace-regexp-in-string "[][.*+?^$(){}|\\\\]" "\\\\\\&" identifier)
           "([^A-Za-z0-9_]|$)")
   identifier))

(cl-defmethod xref-backend-definitions ((_backend (eql 'search)) identifier)
  (or (xref-search--definitions identifier)
      ;; In the sources of the editor, C can name what is in Lisp.
      (xref-source--definitions identifier)))

(cl-defmethod xref-backend-references ((_backend (eql 'search)) identifier)
  (xref-search--references identifier))

(cl-defmethod xref-backend-apropos ((_backend (eql 'search)) pattern)
  (let ((regexp (if (consp pattern) (string-join pattern ".*") pattern)))
    (xref-search--matches regexp regexp)))

(cl-defmethod xref-backend-identifier-completion-table
  ((_backend (eql 'search)))
  nil)

(remove-hook 'xref-backend-functions #'etags--xref-backend)
(add-hook 'xref-backend-functions #'xref-source--backend)
(add-hook 'xref-backend-functions #'xref-search--backend t)

(provide 'xref-backends)
;;; xref-backends.el ends here
