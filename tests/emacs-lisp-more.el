;;; What ported packages rely on: the same in Emacs.  -*- lexical-binding: t -*-

(require 'ert)
(require 'cl-lib)

(defmacro more-setq (place value) `(progn (setq ,place ,value) ,place))
(defmacro more-choose (a b) (static-if (fboundp 'car) a b))
(defvar more-documented 3 "Its documentation.")
(defvar more-kept 'first)
(defvar more-kept 'second)
(defalias 'more-alias #'more-choose "Another name.")
(defvar more-timed nil)

(ert-deftest more-macros ()
  (let ((x 1))
    (should (= (more-setq x (+ x 4)) 5))
    (should (= x 5))
    (should (eq (more-choose 'a 'b) 'a))
    (should (eq (more-alias 'a 'b) 'a))
    (should (eq (static-if nil 1 2) 2))
    ;; Not in quoted data
    (should (equal '(more-setq a b) (list 'more-setq 'a 'b)))))

(ert-deftest more-symbols ()
  (should (equal (symbol-name (make-symbol "x")) "x"))
  (should (equal '(: a 1+) (list (intern ":") 'a (intern "1+")))))

(ert-deftest more-variables ()
  (should (eq more-kept 'first))
  (should (equal (documentation-property 'more-documented
                                         'variable-documentation)
                 "Its documentation.")))

(ert-deftest more-text-properties ()
  (let ((bold (propertize "b" 'face 'bold)))
    (should (eq (get-text-property 2 'face
                                   (mapconcat #'identity (list "a" bold) "-"))
                'bold))
    (should (eq (get-text-property
                 0 'face (replace-regexp-in-string "x" "y" (concat bold "x")))
                'bold))
    (should (eq (get-text-property
                 0 'face (cadr (split-string (concat "a " bold) " ")))
                'bold))))

(ert-deftest more-timers ()
  (let ((timer (run-with-timer 100 nil #'list 1 2)))
    (should (member timer timer-list))
    (cancel-timer timer)
    (should-not (member timer timer-list)))
  (cancel-timer (run-with-idle-timer 100 nil #'list 1)))

(ert-deftest more-numbers ()
  (should (> 1.0e+INF 1e300))
  (should (isnan 0.0e+NaN))
  (should (equal (format "%S" (list 1.0e+INF (- 1.0e+INF)))
                 "(1.0e+INF -1.0e+INF)")))

(ert-run-tests-batch-and-exit)
