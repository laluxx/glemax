;;; helpful.el --- the *Helpful* buffers  -*- lexical-binding: t -*-

(defvar helpful-test-failures 0)

(defun helpful-test-check (what condition)
  (unless condition
    (setq helpful-test-failures (1+ helpful-test-failures))
    (message "FAIL: %s" what)))

(defun helpful-test-has (report &rest texts)
  (dolist (text texts)
    (helpful-test-check (format "%s: %S" (buffer-name) text)
                        (string-match-p (regexp-quote text) report))))

;; A primitive, a command, a macro, a variable and an alias
(helpful-callable 'mapcar)
(helpful-test-has (buffer-string) "mapcar is a function defined in fns.c."
                  "(mapcar F SEQUENCE)" "Find all references"
                  "static Lisp mapcar(Lisp f, Lisp sequence) {")

(helpful-callable 'kill-line)
(helpful-test-has (buffer-string) "is an interactive function defined in edit.c"
                  "(kill-line &optional ARG)" "Key Bindings" "global-map  C-k"
                  "void kill_line() {")

(helpful-callable 'dired-find-file)
(helpful-test-has (buffer-string) "dired-mode-map" "RET  f")

(helpful-callable 'when)
(helpful-test-has (buffer-string) "when is a macro")

(helpful-variable 'vertico-count)
(helpful-test-has (buffer-string) "Value\n" "(define vertico-count 10")

(helpful-variable 'dired-mode-map)
(helpful-test-has (buffer-string) "dired-find-file")

(helpful-callable 'bufferp)
(helpful-test-has (buffer-string) "is a function alias for buffer?")

(helpful-callable 'car)
(helpful-test-has (buffer-string) "car is a function defined in runtime.c."
                  "Get first element of list")

;; What was made without a file
(defvar helpful-test-variable '(1 2) "Two numbers.")
(helpful-variable 'helpful-test-variable)
(helpful-test-has (buffer-string) "(1 2)" "Two numbers.")
(setq helpful-test-variable 'changed)
(helpful-update)
(helpful-test-has (buffer-string) "changed")

;; Buttons and keys
(helpful-callable 'dired)
(goto-char (point-min))
(helpful-next-heading)
(helpful-test-check "n goes to the first heading" (looking-at "Signature"))
(helpful-next-heading)
(helpful-previous-heading)
(helpful-test-check "p goes back" (looking-at "Signature"))
(goto-char (point-min))
(forward-button 1)
(helpful-test-check "TAB goes to the file" (looking-at "dired\\.mon"))
(helpful-visit-reference)
(helpful-test-check "RET visits it" (looking-at "(define (dired dirname)"))

;; A place inside of the source goes to the same place in the file.
(helpful-callable 'kill-line)
(goto-char (point-min))
(search-forward "get_prefix_arg")
(helpful-visit-reference)
(helpful-test-check "RET in the source"
                    (and (string-suffix-p "edit.c" (buffer-file-name))
                         (looking-back "get_prefix_arg" (line-beginning-position))))

;; What the sources say
(let ((definition (source-definition 'mapcar 'function)))
  (helpful-test-check "source-definition"
                      (and (string-suffix-p "src/fns.c" (car definition))
                           (equal (nth 3 definition) "mapcar")))
  (helpful-test-check "source-text"
                      (string-prefix-p "static Lisp mapcar"
                                       (source-text (car definition)
                                                    (nth 4 definition)
                                                    (nth 2 definition)))))
(helpful-test-check "source-references"
                    (assoc-string "dired.mon"
                                  (mapcar (lambda (file)
                                            (file-name-nondirectory (car file)))
                                          (source-references 'dired))))
(helpful-test-check "nothing is made up"
                    (null (source-definition 'no-such-name-at-all 'function)))
(helpful-test-check "source-aliases"
                    (equal (source-aliases 'bufferp) '((bufferp . buffer?))))

;; Its speed is part of it.
(let ((start (float-time)))
  (dotimes (_ 5) (helpful-callable 'kill-line))
  (helpful-test-check "a report takes less than 0.3 s"
                      (< (/ (- (float-time) start) 5) 0.3)))

(if (= helpful-test-failures 0)
    (message "ok: Helpful shows and visits Lisp and C")
  (kill-emacs 1))
