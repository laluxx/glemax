;;; Mirrors copy.mon.

(reset!)
(insert "abcd")
(setq m (make-marker))
(set-marker m 3)
(set-marker-insertion-type m t)
(setq mc (copy-marker m t))
(t "copy-marker-position" (marker-position mc))
(t "copy-marker-insertion-type" (marker-insertion-type mc))
