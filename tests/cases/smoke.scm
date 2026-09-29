;;; Sanity check on the harness itself.
;;;
;;; Every operation here is one both implementations certainly agree on,
;;; so this case must stay green.  If it ever goes red, the harness is
;;; broken -- a mis-scoped marker, a stale prelude, a bad coordinate
;;; adapter -- and the other cases' results cannot be trusted.

(t "int-add" (+ 2 3))
(t "int-sub" (- 7 2))
(t "int-mul" (* 6 7))
(t "int-div" (quotient 20 6))
(t "int-rem" (remainder 20 6))
(t "int-neg" (- 0 5))
(t "int-cmp-lt" (< 1 2))
(t "int-cmp-gt" (> 1 2))
(t "int-cmp-eq" (= 3 3))

(t "str-concat" (string-append "foo" "-" "bar"))
(t "str-len" (string-length "hello"))
(t "len-of-list" (length (list 1 2 3)))
(t "str-prefix" (string-prefix? "he" "hello"))
(t "str-suffix" (string-suffix? "lo" "hello"))
(t "str-sub" (substring "hello" 1 3))
(t "str-upcase" (string-upcase "abc"))
(t "str-downcase" (string-downcase "ABC"))

(t "bool-not-falsey" (if #f "yes" "no"))
(t "bool-not-truey" (if #t "yes" "no"))
(t "bool-eq" (eq? #t #t))
(t "list-len" (length (list 1 2 3 4)))
(t "list-append" (length (append (list 1 2) (list 3))))
(t "list-ref" (list-ref (list "a" "b" "c") 1))
(t "assoc" (cdr (assq 'b (list (cons 'a 1) (cons 'b 2)))))

;; char<->int conversion is not portable here: glemax has char->integer
;; but this Emacs at -Q reads both char-to-int and integer-to-char as void
;; (they are defsubsts).  So assert on chars, not on their codes.
(t "char-eq" (char=? #\a #\a))
(t "char-lt" (char<? #\a #\b))

;; A buffer round-trip that does not depend on any of the behaviour the
;; other cases are probing.
(reset!)
(insert "hello")
(t "buf-len" (string-length (buffer-substring 0 (point-max))))
(t "buf-bob" (bob?))
(t "buf-size" (buffer-size))
(goto-char 2)
(t "buf-mid" (ep))
(t "buf-char" (char-after 1))
