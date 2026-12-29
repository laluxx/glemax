;;; org-faces.el --- the faces of Org that others use  -*- lexical-binding: t; -*-

;; Org itself is not here.  porg borrows its looks.

(defface outline-1 '((t :inherit font-lock-function-name-face)) "Level 1.")
(defface outline-2 '((t :inherit font-lock-variable-name-face)) "Level 2.")
(defface outline-3 '((t :inherit font-lock-keyword-face)) "Level 3.")
(defface outline-4 '((t :inherit font-lock-comment-face)) "Level 4.")
(defface outline-5 '((t :inherit font-lock-type-face)) "Level 5.")
(defface outline-6 '((t :inherit font-lock-constant-face)) "Level 6.")
(defface outline-7 '((t :inherit font-lock-builtin-face)) "Level 7.")
(defface outline-8 '((t :inherit font-lock-string-face)) "Level 8.")

(defface org-level-1 '((t :inherit outline-1)) "Face used for level 1 headlines.")
(defface org-level-2 '((t :inherit outline-2)) "Face used for level 2 headlines.")
(defface org-level-3 '((t :inherit outline-3)) "Face used for level 3 headlines.")
(defface org-level-4 '((t :inherit outline-4)) "Face used for level 4 headlines.")
(defface org-level-5 '((t :inherit outline-5)) "Face used for level 5 headlines.")
(defface org-level-6 '((t :inherit outline-6)) "Face used for level 6 headlines.")
(defface org-level-7 '((t :inherit outline-7)) "Face used for level 7 headlines.")
(defface org-level-8 '((t :inherit outline-8)) "Face used for level 8 headlines.")
(defface org-block '((t :inherit shadow :extend t)) "Face used for text inside various blocks.")
(defface org-todo '((t :foreground "Pink" :weight bold)) "Face for TODO keywords.")
(defface org-done '((t :foreground "PaleGreen" :weight bold)) "Face for DONE keywords.")
(defface org-special-keyword '((t :inherit font-lock-keyword-face)) "Face for special keywords.")
(defface org-date '((t :foreground "Cyan" :underline t)) "Face for date and time stamps.")
(defface org-link '((t :inherit link)) "Face for links.")

(provide 'org-faces)
(provide 'org)
