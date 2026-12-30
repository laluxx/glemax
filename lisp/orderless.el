;;; orderless.el --- Completion of words in any order  -*- lexical-binding: t; -*-

;; The completion style of the package of the same name: a candidate matches
;; if it contains every word of the input, in any order.  Vertico does the same
;; natively; see also candidates.c.

(defface orderless-match-face-0 '((t :foreground "#72a4ff" :weight bold))
  "Face for what the first word of the input matches.")
(defface orderless-match-face-1 '((t :foreground "#ed92f8" :weight bold))
  "Face for what the second word of the input matches.")
(defface orderless-match-face-2 '((t :foreground "#90d800" :weight bold))
  "Face for what the third word of the input matches.")
(defface orderless-match-face-3 '((t :foreground "#f0ce43" :weight bold))
  "Face for what the fourth word of the input matches.")

(defvar orderless-match-faces
  [orderless-match-face-0 orderless-match-face-1
   orderless-match-face-2 orderless-match-face-3]
  "Vector of the faces for the words of the input, which are used in turn.")

(defcustom orderless-smart-case t
  "Whether words without capitals ignore case.
Words are always compared so here."
  :type 'boolean)

(defun orderless-highlight-matches (words string)
  "Return a copy of STRING with the places that match one of WORDS in a face."
  (let ((shown (copy-sequence string)) (index 0))
    (dolist (word words)
      (let* ((case-fold-search (string= word (downcase word)))
             (start (string-match-p (regexp-quote word) shown)))
        (when start
          (add-face-text-property
           start (+ start (length word))
           (aref orderless-match-faces
                 (mod index (length orderless-match-faces)))
           nil shown)))
      (setq index (1+ index)))
    shown))

(defvar orderless-pattern ""
  "The words that candidates need while a table is asked for them.
Tables that have many can leave out the others at once.")

(defun orderless--split (string table pred point)
  "Return (PREFIX . PATTERN) of STRING, which TABLE has fields for."
  (let ((start (car (completion-boundaries (substring string 0 point) table pred
                                           (substring string point)))))
    (cons (substring string 0 start) (substring string start))))

(defun orderless--matches (prefix pattern table pred)
  "Return the completions of TABLE after PREFIX with every word of PATTERN."
  (let ((completion-regexp-list nil)
        (all (dlet ((orderless-pattern pattern))
               (all-completions prefix table pred))))
    (if (string-blank-p pattern) all
      (candidates-with-words all pattern))))

(defun orderless-all-completions (string table pred point)
  "Return the completions of STRING, for `completion-styles-alist'."
  (let* ((split (orderless--split string table pred point))
         (words (split-string (cdr split) " " t))
         (all (orderless--matches (car split) (cdr split) table pred)))
    (when all
      (cond (completion-lazy-hilit
             (setq completion-lazy-hilit-fn
                   (lambda (name) (orderless-highlight-matches words name))))
            (words
             (setq all (mapcar (lambda (name)
                                 (orderless-highlight-matches words name))
                               all))))
      (append all (length (car split))))))

(defun orderless-try-completion (string table pred point)
  "Complete STRING to its only match, for `completion-styles-alist'.
If one word is all there is, also to what all that it starts have in common."
  (let* ((split (orderless--split string table pred point))
         (pattern (cdr split))
         (all (orderless--matches (car split) pattern table pred)))
    (cond ((null all) nil)
          ((null (cdr all))
           (let ((whole (concat (car split) (car all))))
             (if (string= whole string) t (cons whole (length whole)))))
          (t
           (let ((common (and (= point (length string))
                              (not (string-search " " pattern))
                              (not (string= pattern ""))
                              (try-completion pattern all))))
             (if (and (stringp common) (> (length common) (length pattern))
                      (= (length all) (length (all-completions pattern all))))
                 (let ((whole (concat (car split) common)))
                   (cons whole (length whole)))
               (cons string point)))))))

(add-to-list 'completion-styles-alist
             '(orderless orderless-try-completion orderless-all-completions
                         "Completion of multiple words, in any order."))

(provide 'orderless)
