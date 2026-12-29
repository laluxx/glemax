;; Division by zero in compiled Lisp is an error, not the end of the editor.
;; Run with GLEMAX_COMPILE=1.
(defun divide (a b) (/ a b))
(defun rest-of (a b) (% a b))
(defun outcome (function a b)
  (condition-case e (funcall function a b) (error (car e))))
(let ((found (list (outcome 'divide 7 0) (outcome 'rest-of 7 0)
                   (outcome 'divide 7 2) (outcome 'divide 7 -1)
                   (outcome 'rest-of 7 -1))))
  (princ (if (equal found '(arith-error arith-error 3 -7 0))
             "ok: compiled division" (format "FAIL: %S" found))))
