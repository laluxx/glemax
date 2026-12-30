;;; font-lock.el --- highlighting by keywords  -*- lexical-binding: t; -*-

;; Tree-sitter highlights programs.  This is for everything else that Emacs
;; Lisp wants to highlight: `font-lock-add-keywords' and `font-lock-defaults'.
;; Text is highlighted when it is about to be shown; see src/fontify.c.

(defvar-local font-lock-keywords nil "What to highlight here, each a list (MATCHER HIGHLIGHT...).")
(defvar-local font-lock-defaults nil "What a major mode wants: (KEYWORDS ...).")
(defvar-local font-lock-fontified nil "Whether keywords highlight this buffer.")
(defvar-local font-lock--defaults-done nil)
(defvar-local font-lock-keywords-case-fold-search nil)
(defvar global-font-lock-mode t)
(defvar font-lock--functions (make-hash-table :test 'equal)
  "The functions made of the forms in keywords.")

(defun font-lock--function (form)
  "Return a function that evaluates FORM."
  (or (gethash form font-lock--functions)
      (puthash form (eval (list 'lambda nil form)) font-lock--functions)))

(defun font-lock--value (form)
  "Evaluate FORM, most often a quoted face."
  (cond ((null form) nil)
        ((and (consp form) (eq (car form) 'quote)) (nth 1 form))
        ((symbolp form) (if (boundp form) (symbol-value form) form))
        ((consp form) (funcall (font-lock--function form)))
        (t form)))

(defun font-lock--keyword (keyword)
  "Return KEYWORD in the form (MATCHER HIGHLIGHT...)."
  (cond ((not (consp keyword)) (list keyword '(0 font-lock-keyword-face)))
        ((eq (car keyword) 'eval) (font-lock--keyword (font-lock--value (cdr keyword))))
        ((eq (car-safe (cdr keyword)) 'quote)
         (list (car keyword) (list 0 (cdr keyword))))
        ((numberp (cdr keyword)) (list (car keyword) (list (cdr keyword) 'font-lock-keyword-face)))
        ((not (listp (cdr keyword))) (list (car keyword) (list 0 (cdr keyword))))
        ((numberp (car-safe (cdr keyword))) (list (car keyword) (cdr keyword)))
        ((and (symbolp (cadr keyword)) (cddr keyword) (null (cdr (cddr keyword)))
              (eq (cadr keyword) 'quote))
         (list (car keyword) (list 0 (cdr keyword))))
        (t keyword)))

(defun font-lock--apply-face (start end face override)
  "Put FACE on the text from START to END, as OVERRIDE says where there is one."
  (cond ((or (null face) (>= start end)) nil)
        ((eq override t) (put-text-property start end 'face face))
        ((memq override '(prepend append))
         (add-face-text-property start end face (eq override 'append)))
        (t (let ((at start))
             (while (< at end)
               (let ((next (or (next-single-property-change at 'face nil end) end)))
                 (unless (or (get-text-property at 'face)
                             (and (null override) (> (face-id-at-position at) 0)))
                   (put-text-property at (min next end) 'face face))
                 (setq at (max (1+ at) next))))))))

(defun font-lock--highlight (highlight)
  "Do what HIGHLIGHT, (SUBEXP FACE [OVERRIDE [LAXMATCH]]), says of the last match."
  (let ((start (match-beginning (car highlight)))
        (end (match-end (car highlight))))
    (when start
      (let ((value (font-lock--value (nth 1 highlight))))
        (if (and (consp value) (eq (car value) 'face))
            (progn (font-lock--apply-face start end (nth 1 value) (nth 2 highlight))
                   (add-text-properties start end (cddr value)))
          (font-lock--apply-face start end value (nth 2 highlight)))))))

(defun font-lock--anchored (highlight limit)
  "Highlight as HIGHLIGHT, (MATCHER PRE POST HIGHLIGHT...), says up to LIMIT."
  (let* ((given (font-lock--value (nth 1 highlight)))
         (end (if (and (numberp given) (> given (point))) given
                (min limit (line-end-position))))
         (going t))
    (while (and going (< (point) end) (font-lock--search (car highlight) end))
      (when (= (match-end 0) (match-beginning 0)) (setq going nil))
      (dolist (each (nthcdr 3 highlight)) (font-lock--highlight each)))
    (font-lock--value (nth 2 highlight))))

(defun font-lock--search (matcher limit)
  (if (stringp matcher)
      (re-search-forward matcher limit t)
    (funcall matcher limit)))

(defun font-lock-fontify-keywords-region (start end &optional _loudly)
  "Highlight the text from START to END by `font-lock-keywords'."
  (let ((case-fold-search font-lock-keywords-case-fold-search))
    (dolist (raw font-lock-keywords)
      (let ((keyword (font-lock--keyword raw)))
        (goto-char start)
        (while (and (< (point) end) (font-lock--search (car keyword) end))
          (let ((after (if (and (match-end 0) (> (match-end 0) (match-beginning 0)))
                           (point)
                         (1+ (point)))))
            (dolist (highlight (cdr keyword))
              (if (numberp (car highlight))
                  (font-lock--highlight highlight)
                (font-lock--anchored highlight end)))
            (goto-char (min (max after (point)) (point-max)))))))))

(defun font-lock--clear (start end)
  "Remove what keywords highlighted from START to END."
  (let ((at start))
    (while (and at (< at end))
      (let ((next (or (next-single-property-change at 'font-lock--done nil end) end)))
        (when (get-text-property at 'font-lock--done)
          (remove-text-properties at next '(face nil font-lock--done nil mouse-face nil)))
        (setq at next)))))

(defun font-lock-eval-keywords (keywords)
  "Evaluate KEYWORDS if a function (funcall) or variable (eval) name."
  (while (and keywords (symbolp keywords))
    (setq keywords (if (fboundp keywords) (funcall keywords) (symbol-value keywords))))
  keywords)

(defun font-lock-set-defaults ()
  "Take the keywords from `font-lock-defaults'."
  (unless font-lock--defaults-done
    (setq font-lock--defaults-done t)
    (when font-lock-defaults
      (let* ((first (car font-lock-defaults))
             (words (if (and (consp first) (symbolp (car first))) (car first) first)))
        (setq font-lock-keywords
              (append (font-lock-eval-keywords words) font-lock-keywords nil))
        (setq font-lock-keywords-case-fold-search (nth 2 font-lock-defaults))))))

(defun font-lock-fontify-region (start end &optional _loudly)
  "Highlight the text from START to END."
  (font-lock-set-defaults)
  (when font-lock-keywords
    (setq font-lock-fontified t)
    (font-lock--clear start end)
    (font-lock-fontify-keywords-region start end)
    (put-text-property start end 'font-lock--done t)))
(defun font-lock-unfontify-region (start end) (font-lock--clear start end))
(defun font-lock-default-fontify-region (start end loudly) (font-lock-fontify-region start end loudly))

(defun font-lock-flush (&optional start end)
  "Highlight the text from START to END anew when it is shown."
  (jit-lock-register 'font-lock-fontify-region)
  (jit-lock-refontify start end))
(defun font-lock-ensure (&optional start end)
  "Highlight the text from START to END now, if it has not been."
  (jit-lock-register 'font-lock-fontify-region)
  (jit-lock-fontify-now start end))
(defun font-lock-fontify-buffer (&optional _interactively)
  (interactive)
  (font-lock-flush)
  (font-lock-ensure))

(defun font-lock-add-keywords (mode keywords &optional how)
  "Highlight KEYWORDS too, in this buffer or, if MODE is not nil, where it is on.
They come first unless HOW is not nil; if it is `set' there are no others."
  (if mode
      (add-hook (intern (concat (symbol-name mode) "-hook"))
                (lambda () (font-lock-add-keywords nil keywords how)))
    (font-lock-set-defaults)
    (let ((others (seq-remove (lambda (x) (member x keywords)) font-lock-keywords)))
      (setq font-lock-keywords
            (cond ((eq how 'set) keywords)
                  (how (append others keywords))
                  (t (append keywords others)))))
    (font-lock-flush)))

(defun font-lock-remove-keywords (mode keywords)
  "Stop highlighting KEYWORDS in this buffer."
  (unless mode
    (setq font-lock-keywords
          (seq-remove (lambda (x) (member x keywords)) font-lock-keywords))
    (font-lock--clear (point-min) (point-max))
    (if font-lock-keywords (font-lock-flush)
      (setq font-lock-fontified nil)
      (jit-lock-unregister 'font-lock-fontify-region))))

(defun font-lock-specified-p (_mode) (or font-lock-defaults font-lock-keywords (not (eq major-mode (quote fundamental-mode)))))
(defun font-lock-refresh-defaults ()
  (setq font-lock--defaults-done nil)
  (setq font-lock-keywords nil)
  (font-lock-flush))

(provide 'font-lock)
(provide 'jit-lock)
