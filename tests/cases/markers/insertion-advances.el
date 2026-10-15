;;; Mirrors insertion-advances.mon.

(reset!)
(insert "abcd")
(setq m (make-marker))
(set-marker m 3)
(set-marker-insertion-type m t)
(goto-char 3)
(insert "X")
(t "marker-advances-after-insert" (marker-position m))
