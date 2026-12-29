;;; faces.el --- basic faces that others inherit  -*- lexical-binding: t -*-

;; As in faces.el of Emacs; the other basic faces are in src/faces.c.

;;; Code:

(defface link '((((background light)) :foreground "RoyalBlue3" :underline t)
                (t :foreground "cyan1" :underline t))
  "Basic face for unvisited links.")
(defface link-visited '((default :inherit link)
                        (((background light)) :foreground "magenta4")
                        (t :foreground "violet"))
  "Basic face for visited links.")

(provide 'faces)
;;; faces.el ends here
