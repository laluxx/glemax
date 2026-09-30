;;; frames.scm --- frame-level buffer display commands

;;; Commentary:

;; Commands that display a buffer in another frame.  The C core (frame.c)
;; owns frame objects, creation, destruction and selection; these are the
;; Scheme-level conveniences that mirror Emacs's C-x 5 commands.

;;; Code:

(define (switch-to-buffer-other-frame buffer)
  "Show BUFFER in another frame, then select that frame.
The frame is created if necessary."
  (select-frame (make-frame))
  (switch-to-buffer buffer))

(define (find-file-other-frame filename)
  "Edit file FILENAME in another frame, then select that frame."
  (select-frame (make-frame))
  (find-file filename))

(define (find-file-read-only-other-frame filename)
  "Edit file FILENAME in another frame, in read-only mode, and select that
frame."
  (select-frame (make-frame))
  (find-file filename)
  (read-only-mode 1))

;; Emacs displays the buffer without selecting the other frame.  make-frame
;; selects the new frame, so point its window at the buffer and cycle back.
(define (display-buffer-other-frame buffer-or-name)
  "Display BUFFER-OR-NAME in some other frame without selecting it.
Cycle to that frame with \\[other-frame] to reach it."
  (let ((frame (make-frame)))
    (set-window-buffer (frame-selected-window frame) buffer-or-name)
    (other-frame)))

(define (dired-other-frame dirname)
  "Edit directory DIRNAME in another frame, then select that frame.
Goes through find-file, which is how dired-mode is entered for
directories."
  (select-frame (make-frame))
  (find-file dirname))

