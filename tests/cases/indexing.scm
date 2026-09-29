;;; Index base.
;;;
;;; Glemax buffer positions are 0-based; Emacs positions are 1-based.
;;; Every other case funnels positions through the prelude's coordinate
;;; adapter so this difference does not mask behaviour -- this case
;;; asserts the difference itself, so it is expected to FAIL.
;;;
;;; It matters beyond cosmetics: (bobp) is (point == point-min), so
;;; Scheme code that follows the Emacs manual's "(= (point) 1)" idiom is
;;; off by one, and any buffer position crossing the C/Scheme boundary
;;; needs converting.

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
(t "bobp-at-point-min" (bob?))
(t "point-equals-point-min" (= (point) (point-min)))
