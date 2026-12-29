;;; isearch-invisible.el --- searching in text that is hidden  -*- lexical-binding: t -*-

;; Copyright (C) 1992-2026 Free Software Foundation, Inc.
;; SPDX-License-Identifier: GPL-3.0-or-later

;; These are the functions of isearch.el in Emacs, not changed: a match in text
;; that an overlay hides opens it for as long as the match is there, and for
;; good if the search ends in it.  isearch.mon calls them.

;;; Code:

(defcustom search-invisible 'open
  "If t incremental search/query-replace can match hidden text.
A nil value means don't match invisible text.
When the value is `open', if the text matched is made invisible by
an overlay having a non-nil `invisible' property, and that overlay
has a non-nil property `isearch-open-invisible', then incremental
search will show the hidden text.  (This applies when using `outline.el'
and `hideshow.el'.)

To temporarily change the value for an active incremental search,
use \\<isearch-mode-map>\\[isearch-toggle-invisible].

See also the related option `isearch-hide-immediately'.

See also `reveal-mode' if you want overlays to automatically be opened
whenever point is in one of them."
  :type '(choice (const :tag "Match hidden text" t)
		 (const :tag "Open overlays" open)
		 (const :tag "Don't match hidden text" nil)))

(defcustom isearch-hide-immediately t
  "If non-nil, re-hide an invisible match right away.
This variable makes a difference when `search-invisible' is set to `open'.
If non-nil, invisible matches are re-hidden as soon as the match moves
off the invisible text surrounding the match.
If nil then do not re-hide opened invisible text when the match moves.
Whatever the value, all opened invisible text is hidden again after exiting
the search, with the exception of the last successful match, if any."
  :type 'boolean)

(defvar isearch-hidden nil)

(defvar isearch-opened-overlays nil)

(defun isearch-open-overlay-temporary (ov)
  (if (not (null (overlay-get ov 'isearch-open-invisible-temporary)))
      ;; Some modes would want to open the overlays temporary during
      ;; isearch in their own way, they should set the overlay's
      ;; `isearch-open-invisible-temporary' property to a function
      ;; doing this.
      ;; Warning: if your code uses this technique, it should not
      ;; delete the overlay passed to that function, since the values
      ;; of the `invisible' property will be recorded on that overlay,
      ;; to be restored after isearch is done with the text hidden by
      ;; the overlay.
      (funcall  (overlay-get ov 'isearch-open-invisible-temporary)  ov nil)
    ;; Store the values for the `invisible' property, and then set it to nil.
    ;; This way the text hidden by this overlay becomes visible.
    (overlay-put ov 'isearch-invisible (overlay-get ov 'invisible))
    (overlay-put ov 'invisible nil)))

(defun isearch-open-necessary-overlays (ov)
  (when (overlay-buffer ov)
    (let ((inside-overlay (and  (> (point) (overlay-start ov))
                                (<= (point) (overlay-end ov))))
          ;; If this exists it means that the overlay was opened using
          ;; this function, not by us tweaking the overlay properties.
          (fct-temp (overlay-get ov 'isearch-open-invisible-temporary)))
      (when (or inside-overlay (not fct-temp))
        ;; restore the values for the `invisible' properties.
        (overlay-put ov 'invisible (overlay-get ov 'isearch-invisible))
        (overlay-put ov 'isearch-invisible nil))
      (if inside-overlay
          (funcall (overlay-get ov 'isearch-open-invisible)  ov)
        (if fct-temp
            (funcall fct-temp ov t))))))

(defun isearch-clean-overlays ()
  (when isearch-opened-overlays
    (mapc 'isearch-open-necessary-overlays isearch-opened-overlays)
    (setq isearch-opened-overlays nil)))

(defun isearch-intersects-p (start0 end0 start1 end1)
  "Return t if regions START0..END0 and START1..END1 intersect."
  (or (and (>= start0 start1) (<  start0 end1))
      (and (>  end0 start1)   (<= end0 end1))
      (and (>= start1 start0) (<  start1 end0))
      (and (>  end1 start0)   (<= end1 end0))))

(defun isearch-close-unnecessary-overlays (beg end)
  (let ((overlays isearch-opened-overlays))
    (setq isearch-opened-overlays nil)
    (dolist (ov overlays)
      (when (overlay-buffer ov)
        (if (isearch-intersects-p beg end (overlay-start ov) (overlay-end ov))
            (push ov isearch-opened-overlays)
          (let ((fct-temp (overlay-get ov 'isearch-open-invisible-temporary)))
            (if fct-temp
                ;; If this exists it means that the overlay was opened
                ;; using this function, not by us tweaking the overlay
                ;; properties.
                (funcall fct-temp ov t)
              (overlay-put ov 'invisible (overlay-get ov 'isearch-invisible))
              (overlay-put ov 'isearch-invisible nil))))))))

(defun isearch-range-invisible (beg end)
  "Return t if all the text from BEG to END is invisible."
  (when (/= beg end)
    ;; Check that invisibility runs up to END.
    (save-excursion
      (goto-char beg)
      (let (;; can-be-opened keeps track if we can open some overlays.
	    (can-be-opened (memq search-invisible '(open can-be-opened)))
	    ;; the list of overlays that could be opened
	    (crt-overlays nil))
	(when (and can-be-opened isearch-hide-immediately
		   (not (eq search-invisible 'can-be-opened)))
	  (isearch-close-unnecessary-overlays beg end))
	;; If the following character is currently invisible,
	;; skip all characters with that same `invisible' property value.
	;; Do that over and over.
	(while (and (< (point) end) (invisible-p (point)))
	  (if (invisible-p (get-text-property (point) 'invisible))
	      (progn
		(goto-char (next-single-property-change (point) 'invisible
							nil end))
		;; if text is hidden by an `invisible' text property
		;; we cannot open it at all.
		(setq can-be-opened nil))
	    (when can-be-opened
	      (let ((overlays (overlays-at (point)))
		    ov-list
		    o
		    invis-prop)
		(while overlays
		  (setq o (car overlays)
			invis-prop (overlay-get o 'invisible))
		  (if (invisible-p invis-prop)
		      (if (overlay-get o 'isearch-open-invisible)
			  (setq ov-list (cons o ov-list))
			;; We found one overlay that cannot be
			;; opened, that means the whole chunk
			;; cannot be opened.
			(setq can-be-opened nil)))
		  (setq overlays (cdr overlays)))
		(if can-be-opened
		    ;; It makes sense to append to the open
		    ;; overlays list only if we know that this is
		    ;; t.
		    (setq crt-overlays (append ov-list crt-overlays)))))
	    (goto-char (next-overlay-change (point)))))
	;; See if invisibility reaches up thru END.
	(if (>= (point) end)
	    (if (and can-be-opened (consp crt-overlays))
		(progn
		  (unless (eq search-invisible 'can-be-opened)
		    (setq isearch-opened-overlays
			  (append isearch-opened-overlays crt-overlays))
		    (mapc 'isearch-open-overlay-temporary crt-overlays))
		  nil)
	      (setq isearch-hidden t)))))))

(provide 'isearch-invisible)
;;; isearch-invisible.el ends here
