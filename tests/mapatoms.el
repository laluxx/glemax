;; `mapatoms' goes through functions and variables, each once.
(let ((n 0) (times 0) (found nil))
  (mapatoms (lambda (s)
              (setq n (1+ n))
              (when (eq s 'global-map) (setq times (1+ times)))
              (when (memq s '(global-map car porg-mode fill-column)) (push s found))))
  (princ (if (and (> n 2000) (= times 1) (= (length found) 4))
             "ok: mapatoms" (error "mapatoms: %S" (list n times found)))))
