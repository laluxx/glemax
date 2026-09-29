;;; paren.scm --- highlight matching paren

;; Author: Laluxx
;; Maintainer: Laluxx
;; Keywords: paren, faces
;; This file is part of Glemax.

;;; Code:

;;; Variables

(defvar show-paren-style 'parenthesis
  "Style: 'parenthesis, 'expression, or 'mixed.")

(defvar show-paren-highlight-openparen t
  "Highlight the open paren at point too.")

(defvar show-paren-ring-bell-on-mismatch nil
  "Beep if mismatched paren is detected.")

(defvar show-paren-when-point-inside-paren nil
  "Show parens when point is just inside one.")

(defvar show-paren-when-point-in-periphery nil
  "Show parens when point is at line periphery.")

;;; Faces

(defface show-paren-match
  '((t (:background "#004400" :foreground "#00ff00")))
  "Face used for matching parens.")

(defface show-paren-mismatch
  '((t (:background "#440000" :foreground "#ff0000")))
  "Face used for mismatched parens.")

;;; Internal state

(defvar show-paren--last-point -1)
(defvar show-paren--hl-start nil)
(defvar show-paren--hl-end nil)
(defvar show-paren--hl1-start nil)
(defvar show-paren--hl1-end nil)

;;; Paren tables

(defvar show-paren--pairs
  '((#\( . #\)) (#\[ . #\]) (#\{ . #\})))

(defun show-paren--open? (ch)
  (assv ch show-paren--pairs))

(defun show-paren--close? (ch)
  (let loop ((ps show-paren--pairs))
    (cond
     ((null? ps) #f)
     ((char=? (cdar ps) ch) #t)
     (else (loop (cdr ps))))))

(defun show-paren--match-open (ch)
  (let ((p (assv ch show-paren--pairs)))
    (if p (cdr p) #f)))

(defun show-paren--match-close (ch)
  (let loop ((ps show-paren--pairs))
    (cond
     ((null? ps) #f)
     ((char=? (cdar ps) ch) (caar ps))
     (else (loop (cdr ps))))))

;;; Buffer access

(defun show-paren--char-at (pos)
  (if (and (>= pos 0) (< pos (buffer-size)))
      (string-ref (buffer-substring pos (+ pos 1)) 0)
      #f))

;;; Scanning

(defun show-paren--scan-forward (pos close-ch)
  (let ((open-ch (show-paren--match-close close-ch))
        (size (buffer-size)))
    (let loop ((p pos) (depth 1))
      (cond
       ((>= p size) #f)
       (else
        (let ((ch (show-paren--char-at p)))
          (cond
           ((not ch) #f)
           ((and open-ch (char=? ch open-ch)) (loop (+ p 1) (+ depth 1)))
           ((char=? ch close-ch)
            (if (= depth 1) p (loop (+ p 1) (- depth 1))))
           (else (loop (+ p 1) depth)))))))))

(defun show-paren--scan-backward (pos open-ch)
  (let ((close-ch (show-paren--match-open open-ch)))
    (let loop ((p (- pos 1)) (depth 1))
      (cond
       ((< p 0) #f)
       (else
        (let ((ch (show-paren--char-at p)))
          (cond
           ((not ch) #f)
           ((and close-ch (char=? ch close-ch)) (loop (- p 1) (+ depth 1)))
           ((char=? ch open-ch)
            (if (= depth 1) p (loop (- p 1) (- depth 1))))
           (else (loop (- p 1) depth)))))))))

;;; Find paren near point

(defun show-paren--find ()
  "Return (here-beg here-end there-beg there-end mismatch) or #f."
  (let* ((pt (point))
         (ch-before (if (> pt 0) (show-paren--char-at (- pt 1)) #f))
         (ch-after  (show-paren--char-at pt))
         (use-before (and ch-before (show-paren--close? ch-before)))
         (use-after  (and ch-after  (show-paren--open?  ch-after)))
         (use-before (or use-before
                         (and show-paren-when-point-inside-paren
                              ch-before
                              (show-paren--open? ch-before))))
         (use-after  (or use-after
                         (and show-paren-when-point-inside-paren
                              ch-after
                              (show-paren--close? ch-after)))))
    (cond
     (use-before
      (let* ((here-beg (- pt 1))
             (here-end pt)
             (ch       ch-before)
             (match    (show-paren--scan-backward here-beg ch)))
        (list here-beg here-end
              match (if match (+ match 1) #f)
              (not match))))
     (use-after
      (let* ((here-beg pt)
             (here-end (+ pt 1))
             (ch       ch-after)
             (close    (show-paren--match-open ch))
             (match    (if close (show-paren--scan-forward here-end close) #f)))
        (list here-beg here-end
              match (if match (+ match 1) #f)
              (not match))))
     (else #f))))

;;; Highlight management

(defun show-paren--clear ()
  (when show-paren--hl-start
    (remove-text-properties show-paren--hl-start show-paren--hl-end '())
    (setq show-paren--hl-start nil)
    (setq show-paren--hl-end nil))
  (when show-paren--hl1-start
    (remove-text-properties show-paren--hl1-start show-paren--hl1-end '())
    (setq show-paren--hl1-start nil)
    (setq show-paren--hl1-end nil)))

(defun show-paren--highlight (beg end face)
  (when (and beg end (< beg end))
    (put-text-property beg end 'face face)))

;;; Main update function

(defun show-paren-function ()
  (let ((pt (point)))
    (unless (= pt show-paren--last-point)
      (setq show-paren--last-point pt)
      (show-paren--clear)
      (let ((data (show-paren--find)))
        (when data
          (let* ((here-beg  (list-ref data 0))
                 (here-end  (list-ref data 1))
                 (there-beg (list-ref data 2))
                 (there-end (list-ref data 3))
                 (mismatch  (list-ref data 4))
                 (face      (if mismatch 'show-paren-mismatch 'show-paren-match)))
            (when show-paren-ring-bell-on-mismatch
              (when mismatch (beep)))
            (when show-paren-highlight-openparen
              (show-paren--highlight here-beg here-end face)
              (setq show-paren--hl1-start here-beg)
              (setq show-paren--hl1-end here-end))
            (when (and there-beg there-end)
              (let* ((hl-beg (if (eq? show-paren-style 'expression)
                                 (min here-beg there-beg)
                                 there-beg))
                     (hl-end (if (eq? show-paren-style 'expression)
                                 (max here-end there-end)
                                 there-end)))
                (show-paren--highlight hl-beg hl-end face)
                (setq show-paren--hl-start hl-beg)
                (setq show-paren--hl-end hl-end)))))))))

;;; Minor mode

(define show-paren-mode-map (make-sparse-keymap))

(define-minor-mode show-paren-mode
  "Toggle visualization of matching parens."
  :lighter ""
  :keymap show-paren-mode-map)

(define show-paren-mode--orig show-paren-mode)

(define (show-paren-mode arg)
  (show-paren-mode--orig arg)
  (if (minor-mode-active? 'show-paren-mode (current-buffer))
      (add-hook 'post-command-hook 'show-paren-function)
      (begin
        (remove-hook 'post-command-hook 'show-paren-function)
        (show-paren--clear))))
