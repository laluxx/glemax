;;; Mirrors deletion.mon.

(reset!)
(insert "abcd")
(setq m (make-marker))
(set-marker m 3)
(delete-region 2 5)
(t "marker-collapses-to-deletion-start" (marker-position m))
