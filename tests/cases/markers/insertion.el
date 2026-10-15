;;; Mirrors insertion.mon.

(reset!)
(insert "abcd")
(setq m (make-marker))
(set-marker m 3)
(t "marker-initial" (marker-position m))
(goto-char 3)
(insert "X")
(t "marker-stays-before-insert" (marker-position m))
