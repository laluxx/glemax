;;; rx.el --- S-exp notation for regexps  -*- lexical-binding: t -*-

;;; Commentary:

;; The notation of Emacs's rx.el.  That file changes the conses of its
;; intervals, which Glemax cannot, so this is a smaller one of our own.  Each
;; form becomes (REGEXP . BINDING), where BINDING says how much of a bracket
;; the regexp needs: `atom' none, `seq' one before a postfix operator, `alt'
;; one also in a sequence.

;;; Code:

(defconst rx--classes
  '((digit . "digit") (numeric . "digit") (num . "digit") (control . "cntrl")
    (cntrl . "cntrl") (hex-digit . "xdigit") (hex . "xdigit") (xdigit . "xdigit")
    (blank . "blank") (graphic . "graph") (graph . "graph") (printing . "print")
    (print . "print") (alphanumeric . "alnum") (alnum . "alnum")
    (letter . "alpha") (alphabetic . "alpha") (alpha . "alpha") (ascii . "ascii")
    (nonascii . "nonascii") (lower . "lower") (lower-case . "lower")
    (punctuation . "punct") (punct . "punct") (space . "space")
    (whitespace . "space") (white . "space") (upper . "upper")
    (upper-case . "upper") (word . "word") (wordchar . "word"))
  "Names of character classes.")

(defconst rx--symbols
  '((nonl . ".") (not-newline . ".") (any . ".") (anychar . "[^z-a]")
    (anything . "[^z-a]") (unmatchable . "\\`a\\`") (bol . "^")
    (line-start . "^") (eol . "$") (line-end . "$") (bos . "\\`")
    (string-start . "\\`") (bot . "\\`") (buffer-start . "\\`") (eos . "\\'")
    (string-end . "\\'") (eot . "\\'") (buffer-end . "\\'") (point . "\\=")
    (word-boundary . "\\b") (not-word-boundary . "\\B") (bow . "\\<")
    (word-start . "\\<") (eow . "\\>") (word-end . "\\>")
    (symbol-start . "\\_<") (symbol-end . "\\_>") (not-wordchar . "\\W"))
  "What symbols stand for.")

(defconst rx--syntaxes
  '((whitespace . "-") (punctuation . ".") (word . "w") (symbol . "_")
    (open-parenthesis . "(") (close-parenthesis . ")")
    (expression-prefix . "'") (string-quote . "\"") (paired-delimiter . "$")
    (escape . "\\") (character-quote . "/") (comment-start . "<")
    (comment-end . ">") (string-delimiter . "|") (comment-delimiter . "!"))
  "Characters of syntax classes.")

(defvar rx--greedy t)

(defun rx--bracket (part level)
  "Return the regexp of PART for a place that needs LEVEL."
  (if (or (eq (cdr part) 'atom) (and (eq level 'seq) (eq (cdr part) 'seq)))
      (car part)
    (concat "\\(?:" (car part) "\\)")))

(defun rx--literal (string)
  (cons (regexp-quote string)
        (cond ((= (length string) 1) 'atom) (t 'seq))))

(defun rx--sequence (forms)
  (cond ((null forms) (cons "" 'seq))
        ((null (cdr forms)) (rx--translate (car forms)))
        (t (cons (mapconcat (lambda (form) (rx--bracket (rx--translate form) 'seq))
                            forms "")
                 'seq))))

(defun rx--alternatives (forms)
  (cond ((null forms) (cons (cdr (assq 'unmatchable rx--symbols)) 'seq))
        ((null (cdr forms)) (rx--translate (car forms)))
        ((all (lambda (form) (and (stringp form) (= (length form) 1))) forms)
         (rx--set (mapcar (lambda (form) (aref form 0)) forms) nil))
        (t (cons (mapconcat (lambda (form) (car (rx--translate form))) forms "\\|")
                 'alt))))

(defun rx--string-ranges (string)
  "Return the intervals that STRING stands for in a set, as in \"a-z_\"."
  (let ((i 0) (n (length string)) ranges)
    (while (< i n)
      (let ((from (aref string i)))
        (if (and (< (+ i 2) n) (= (aref string (1+ i)) ?-))
            (progn (when (<= from (aref string (+ i 2)))
                     (push (cons from (aref string (+ i 2))) ranges))
                   (setq i (+ i 3)))
          (push (cons from from) ranges)
          (setq i (1+ i)))))
    ranges))

(defun rx--merge (ranges)
  "Sort RANGES and join those that touch."
  (let (result)
    (dolist (range (sort (copy-sequence ranges) (lambda (a b) (< (car a) (car b)))))
      (if (and result (<= (car range) (1+ (cdar result))))
          (setq result (cons (cons (caar result) (max (cdar result) (cdr range)))
                             (cdr result)))
        (push range result)))
    (nreverse result)))

(defun rx--set-parts (forms)
  "Return (RANGES . CLASSES) of the FORMS in a set."
  (let (ranges classes)
    (dolist (form forms)
      (cond ((stringp form) (setq ranges (append (rx--string-ranges form) ranges)))
            ((characterp form) (push (cons form form) ranges))
            ((and (consp form) (characterp (car form)) (characterp (cdr form)))
             (push form ranges))
            ((and (consp form) (memq (car form) '(any in char or |)))
             (let ((inner (rx--set-parts (cdr form))))
               (setq ranges (append (car inner) ranges)
                     classes (append (cdr inner) classes))))
            ((assq form rx--classes)
             (let ((class (cdr (assq form rx--classes))))
               (unless (member class classes) (setq classes (cons class classes)))))
            (t (error "Invalid rx `any' argument: %S" form))))
    (cons (rx--merge ranges) (nreverse classes))))

(defun rx--set (forms negated)
  "Return the set with FORMS, or without them if NEGATED."
  (let* ((parts (rx--set-parts forms)) (ranges (car parts)) (classes (cdr parts))
         (only (and (null classes) (null (cdr ranges))
                    (= (or (caar ranges) 0) (or (cdar ranges) 1))
                    (caar ranges))))
    (cond ((and (null ranges) (null classes))
           (cons (cdr (assq (if negated 'anychar 'unmatchable) rx--symbols))
                 (if negated 'atom 'seq)))
          ((and only (not negated)) (rx--literal (char-to-string only)))
          ((and only (= only ?\n)) (cons "." 'atom))
          (t
           ;; ] is itself at the start, ^ anywhere else, and - at the end.
           (let (start middle caret dash)
             (dolist (range ranges)
               (let ((from (car range)) (to (cdr range)))
                 (when (= from ?\]) (setq start "]" from (1+ from)))
                 (when (and (<= from to) (= from ?-))
                   (setq dash "-" from (1+ from)))
                 (when (and (<= from to) (= to ?-))
                   (setq dash "-" to (1- to)))
                 (when (and (<= from to) (= from ?^))
                   (setq caret "^" from (1+ from)))
                 (cond ((> from to))
                       ((= from to) (push (char-to-string from) middle))
                       ((= (1+ from) to) (push (string from to) middle))
                       (t (push (string from ?- to) middle)))))
             (cons (concat "[" (if negated "^") start
                           (mapconcat #'identity (nreverse middle) "")
                           (mapconcat (lambda (class) (format "[:%s:]" class))
                                      classes "")
                           caret dash "]")
                   'atom))))))

(defun rx--not (form)
  (cond ((characterp form) (rx--set (list form) t))
        ((assq form rx--classes) (rx--set (list form) t))
        ((eq form 'word-boundary) (cons "\\B" 'atom))
        ((eq (car-safe form) 'not) (rx--translate (nth 1 form)))
        ((memq (car-safe form) '(any in char or |)) (rx--set (cdr form) t))
        ((memq (car-safe form) '(syntax category))
         (let ((positive (car (rx--translate form))))
           (cons (concat (upcase (substring positive 0 2)) (substring positive 2))
                 'atom)))
        ((or (characterp form) (and (stringp form) (= (length form) 1)))
         (rx--set (list form) t))
        (t (error "Illegal argument to rx `not': %S" form))))

(defun rx--repeat (forms operator &optional lazy)
  "Return FORMS in sequence, followed by OPERATOR."
  (let ((body (rx--sequence forms)))
    (if (equal (car body) "") body
      (cons (concat (rx--bracket body 'atom) operator (if lazy "?")) 'atom))))

(defun rx--group (number forms)
  (cons (format "\\(%s%s\\)" (if number (format "?%d:" number) "")
                (car (rx--sequence forms)))
        'atom))

(defun rx--translate-form (form)
  (let ((head (car form)) (rest (cdr form)))
    (cond
     ((memq head '(seq : and sequence)) (rx--sequence rest))
     ((memq head '(or |)) (rx--alternatives rest))
     ((memq head '(any in char)) (rx--set rest nil))
     ((eq head 'not-char) (rx--set rest t))
     ((eq head 'not) (rx--not (car rest)))
     ((memq head '(zero-or-more 0+)) (rx--repeat rest "*" (not rx--greedy)))
     ((memq head '(one-or-more 1+)) (rx--repeat rest "+" (not rx--greedy)))
     ((memq head '(zero-or-one opt optional))
      (rx--repeat rest "?" (not rx--greedy)))
     ((memq head '(* + ? 32)) (rx--repeat rest (if (eq head 32) "?" (format "%s" head))))
     ((memq head '(*? +? ?? 63))
      (rx--repeat rest (if (memq head '(?? 63)) "?" (substring (symbol-name head) 0 1)) t))
     ((eq head '=) (rx--repeat (cdr rest) (format "\\{%d\\}" (car rest))))
     ((eq head '>=) (rx--repeat (cdr rest) (format "\\{%d,\\}" (car rest))))
     ((memq head '(** repeat))
      (if (numberp (cadr rest))
          (rx--repeat (cddr rest) (format "\\{%d,%d\\}" (car rest) (cadr rest)))
        (rx--repeat (cdr rest) (format "\\{%d\\}" (car rest)))))
     ((memq head '(group submatch)) (rx--group nil rest))
     ((memq head '(group-n submatch-n)) (rx--group (car rest) (cdr rest)))
     ((eq head 'backref) (cons (format "\\%d" (car rest)) 'atom))
     ((eq head 'literal) (rx--literal (rx--value (car rest))))
     ((memq head '(regexp regex)) (rx--regexp (rx--value (car rest))))
     ((eq head 'eval) (rx--translate (eval (car rest))))
     ((memq head '(minimal-match maximal-match))
      (let ((old rx--greedy))
        (setq rx--greedy (eq head 'maximal-match))
        (unwind-protect (rx--translate (car rest)) (setq rx--greedy old))))
     ((eq head 'syntax)
      (cons (concat "\\s" (or (cdr (assq (car rest) rx--syntaxes))
                              (char-to-string (car rest))))
            'atom))
     ((eq head 'category) (cons (format "\\c%c" (car rest)) 'atom))
     (t (error "Unknown rx form `%s'" head)))))

(defun rx--value (form)
  (if (stringp form) form (eval form)))

(defun rx--regexp (string)
  "Return STRING, a regexp, with what binds it."
  (cons string
        (cond ((string-match "\\`\\(?:\\\\?.\\|\\[[^]]+]\\|\\\\(\\(?:[^\\]\\|\\\\[^)]\\)*\\\\)\\)\\'"
                             string)
               'atom)
              ((string-match "\\\\|" string) 'alt)
              (t 'seq))))

(defun rx--translate (form)
  (cond ((stringp form) (rx--literal form))
        ((characterp form) (rx--literal (char-to-string form)))
        ((consp form) (rx--translate-form form))
        ((assq form rx--symbols) (cons (cdr (assq form rx--symbols)) 'atom))
        ((assq form rx--classes)
         (cons (format "[[:%s:]]" (cdr (assq form rx--classes))) 'atom))
        (t (error "Unknown rx symbol `%s'" form))))

(defun rx-to-string (form &optional no-group)
  "Translate FORM from `rx' sexp syntax into a string regexp.
The arguments to `literal' and `regexp' forms are evaluated here.
Enclose the regexp in a non-capturing group, unless NO-GROUP is non-nil or
it does not need one."
  (let ((part (rx--translate form)))
    (if no-group (car part) (rx--bracket part 'atom))))

(defun rx--constant-p (form)
  "Is FORM the same whenever it is translated?"
  (cond ((or (not (consp form)) (not (symbolp (car form)))) t)
        ((memq (car form) '(literal regexp regex eval))
         (stringp (car (cdr form))))
        (t (all #'rx--constant-p (cdr form)))))

(defun rx--constructor (form)
  "Return code that makes FORM, with the values of the code in it."
  (cond ((rx--constant-p form) (list 'quote form))
        ((memq (car form) '(literal regexp regex eval))
         (list 'list (list 'quote (car form)) (car (cdr form))))
        (t (cons 'list (cons (list 'quote (car form))
                             (mapcar #'rx--constructor (cdr form)))))))

(defmacro rx (&rest regexps)
  "Translate regular expressions REGEXPS in sexp form to a regexp string."
  (let ((form (cons 'seq regexps)))
    (if (rx--constant-p form)
        (car (rx--translate form))
      (list 'rx-to-string (rx--constructor form) t))))

(provide 'rx)

;;; rx.el ends here
