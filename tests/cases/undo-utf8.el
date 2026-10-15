;;; Mirrors undo-utf8.mon.

(reset!)
(setq buffer-undo-list nil)
(insert "Aé🙂Z")
(undo-boundary)
(undo-only 1)
(t "undo-utf8-insert" (esc (buffer-substring (point-min) (point-max))))

(reset!)
(insert "Aé🙂Z")
(setq buffer-undo-list nil)
(goto-char 2)
(delete-char 2)
(undo-boundary)
(undo-only 1)
(t "undo-utf8-delete" (esc (buffer-substring (point-min) (point-max))))
(t "undo-utf8-point" (ep))
