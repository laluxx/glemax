;;; Mirrors buffer-death.mon.

(setq dead-buffer (get-buffer-create " *marker-dead*"))
(setq dead-marker (make-marker))
(set-marker dead-marker (with-current-buffer dead-buffer (point-min)) dead-buffer)
(kill-buffer dead-buffer)
(t "buffer-handle-not-live" (buffer-live-p dead-buffer))
(t "marker-detaches-with-buffer" (marker-position dead-marker))
