;;; fields.el --- Stretches of text that commands stay in  -*- lexical-binding: t; -*-

;; The functions about fields of src/editfns.c of GNU Emacs.

;;; Code:

(defvar inhibit-field-text-motion nil
  "Non-nil means text motion commands don't notice fields.")

(defun field--bounds (pos merge beg-limit end-limit)
  "Return (BEGINNING . END) of the field at POS."
  (let* ((pos (if pos (if (markerp pos) (marker-position pos) pos) (point)))
         (after (get-char-property pos 'field))
         (before (if (> pos (point-min)) (get-char-property (1- pos) 'field)
                   after))
         (inserted (and (not merge) (get-pos-property pos 'field)))
         (at-end (and (not merge) (not (eq inserted after))))
         (at-start (and (not merge) (not (eq inserted before))))
         ;; Between two fields where new text would have none, as after the
         ;; prompt of a shell, there is no empty field.
         (neither (and (not merge) (null inserted) at-start at-end))
         (at-end (and at-end (not neither)))
         (at-start (and at-start (not neither))))
    (cons
     (if at-start pos
       (let ((p pos))
         (when (and merge (eq before 'boundary))
           (setq p (previous-single-char-property-change p 'field nil beg-limit)))
         (or (previous-single-char-property-change p 'field nil beg-limit)
             (point-min))))
     (if at-end pos
       (let ((p pos))
         (when (and merge (eq after 'boundary))
           (setq p (next-single-char-property-change p 'field nil end-limit)))
         (or (next-single-char-property-change p 'field nil end-limit)
             (point-max)))))))

(defun field-beginning (&optional pos escape-from-edge limit)
  "Return the beginning of the field surrounding POS."
  (car (field--bounds pos escape-from-edge limit nil)))

(defun field-end (&optional pos escape-from-edge limit)
  "Return the end of the field surrounding POS."
  (cdr (field--bounds pos escape-from-edge nil limit)))

(defun field-string (&optional pos)
  "Return the contents of the field surrounding POS as a string."
  (let ((bounds (field--bounds pos nil nil nil)))
    (buffer-substring (car bounds) (cdr bounds))))

(defun field-string-no-properties (&optional pos)
  "Return the contents of the field around POS, without text properties."
  (let ((bounds (field--bounds pos nil nil nil)))
    (buffer-substring-no-properties (car bounds) (cdr bounds))))

(defun delete-field (&optional pos)
  "Delete the field surrounding POS."
  (let ((bounds (field--bounds pos nil nil nil)))
    (delete-region (car bounds) (cdr bounds))))

(defun field--near-p (pos)
  "Return non-nil if there is a field at POS or right before it."
  (or (get-char-property pos 'field)
      (and (> pos (point-min)) (get-char-property (1- pos) 'field))))

(defun constrain-to-field (new-pos old-pos &optional escape-from-edge
                                   only-in-line inhibit-capture-property)
  "Return the position closest to NEW-POS that is in the same field as OLD-POS.
If NEW-POS is nil, use the current point, and move it there."
  (let* ((move (null new-pos))
         (new (or new-pos (point)))
         (old (if (markerp old-pos) (marker-position old-pos) old-pos)))
    (when (and (not inhibit-field-text-motion) (/= new old)
               (or (field--near-p new) (field--near-p old))
               (or (null inhibit-capture-property)
                   (and (not (get-pos-property old inhibit-capture-property))
                        (or (<= old (point-min))
                            (not (get-char-property
                                  old inhibit-capture-property))
                            (not (get-char-property
                                  (1- old) inhibit-capture-property))))))
      (let* ((forward (> new old))
             (bound (if forward (field-end old escape-from-edge new)
                      (field-beginning old escape-from-edge new))))
        (when (and (if (< bound new) forward (not forward))
                   (or (not only-in-line)
                       (not (string-search
                             "\n" (buffer-substring-no-properties
                                   (min new bound) (max new bound))))))
          (setq new bound))))
    (when move (goto-char new))
    new))

(provide 'fields)
;;; fields.el ends here
