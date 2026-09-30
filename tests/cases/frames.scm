;;; frames --- frame objects and their Emacs-compatible queries.
;;;
;;; Only the subset Emacs exposes in batch mode is asserted here: Emacs
;;; --batch cannot make frames ("Unknown terminal type"), so make-frame /
;;; delete-frame / other-frame behaviour is exercised by tests/mem/cases
;;; and manual probes instead of the differential harness.

(t "frame-list-length" (length (frame-list)))
(t "framep-selected" (framep (selected-frame)))
(t "framep-fixnum" (framep 42))
(t "framep-string" (framep "x"))
(t "frame-live-p-selected" (frame-live-p (selected-frame)))
(t "window-frame-eq-selected" (eq? (window-frame (selected-window)) (selected-frame)))
(t "frame-visible-p-selected" (frame-visible-p (selected-frame)))
(t "frame-selected-window-eq" (eq? (frame-selected-window (selected-frame)) (selected-window)))

(t "frame-parameters-width" (cdr (assq 'width (frame-parameters))))
(t "frame-parameters-height" (cdr (assq 'height (frame-parameters))))
(t "frame-parameter-width" (frame-parameter (selected-frame) 'width))
(t "frame-root-window-frame" (eq? (window-frame (frame-root-window (selected-frame))) (selected-frame)))
