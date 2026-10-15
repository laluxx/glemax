;;; Sanity check on the harness itself.  Mirrors cases/smoke.mon.
;;;
;;; This case must stay green.  If it goes red the harness is broken and
;;; the other cases' results cannot be trusted.

(t "int-add" (+ 2 3))
(t "int-sub" (- 7 2))
(t "int-mul" (* 6 7))
(t "int-div" (truncate (/ 20 6)))
(t "int-rem" (% 20 6))
(t "int-neg" (- 0 5))
(t "int-cmp-lt" (< 1 2))
(t "int-cmp-gt" (> 1 2))
(t "int-cmp-eq" (= 3 3))

(t "str-concat" (concat "foo" "-" "bar"))
(t "str-len" (length "hello"))
(t "len-of-list" (length (list 1 2 3)))
(t "str-prefix" (string-prefix-p "he" "hello"))
(t "str-suffix" (string-suffix-p "lo" "hello"))
(t "str-sub" (substring "hello" 1 3))
(t "str-upcase" (upcase "abc"))
(t "str-downcase" (downcase "ABC"))

(t "bool-not-falsey" (if nil "yes" "no"))
(t "bool-not-truey" (if t "yes" "no"))
(t "bool-eq" (eq t t))
(t "list-len" (length (list 1 2 3 4)))
(t "list-append" (length (append (list 1 2) (list 3))))
(t "list-ref" (nth 1 (list "a" "b" "c")))
(t "assoc" (cdr (assq 'b (list (cons 'a 1) (cons 'b 2)))))

;; char<->int conversion is not portable here: glemax has char->integer
;; but this Emacs at -Q reads both char-to-int and integer-to-char as void
;; (they are defsubsts).  So assert on chars, not on their codes.
(t "char-eq" (char-equal ?a ?a))
(t "char-lt" (< ?a ?b))
(t "timer-clock" (numberp (float-time)))

;; A buffer round-trip that does not depend on any of the behaviour the
;; other cases are probing.
(reset!)
(insert "hello")
(t "buf-len" (length (buffer-substring (point-min) (point-max))))
(t "buf-bob" (bobp))
(t "buf-size" (buffer-size))
(goto-char 3)
(t "buf-mid" (ep))
(t "buf-char" (char-after 2))
