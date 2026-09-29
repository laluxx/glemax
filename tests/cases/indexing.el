;;; Index base.  Mirrors cases/indexing.scm.  Expected to FAIL: glemax
;;; positions are 0-based, Emacs positions are 1-based.

(reset!)
(t "point-min-empty" (point-min))
(t "point-max-empty" (point-max))
(t "point-empty" (point))

(insert "hello")
(t "point-min-one-char" (point-min))
(t "point-max-one-char" (point-max))
(t "point-one-char" (point))

;; The practical consequence: the Emacs idiom for "at the beginning".
(goto-char (point-min))
(t "bobp-at-point-min" (bobp))
(t "point-equals-point-min" (= (point) (point-min)))
