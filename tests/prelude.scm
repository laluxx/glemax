;;; Test prelude for glemax differential tests.
;;;
;;; Prints assertions between sentinels in a canonical form so that
;;; Scheme/Elisp printing differences (#t vs t, #\a vs ?a) do not show
;;; up as spurious failures.  Real behavioural differences still do.

(define (norm v)
  (cond ((boolean? v) (if v "true" "false"))
        ((char? v) (number->string (char->integer v)))
        ((string? v) (string-append "\"" v "\""))
        (else (call-with-output-string (lambda (p) (write v p))))))

;; Flush after every assertion: glemax aborts the whole --batch run on a
;; Scheme error, and buffered stdout would otherwise be lost, taking the
;; assertions that already passed with it.
;; Flush after every assertion: a Scheme error aborts the whole --batch run
;; (exit 255), and buffered stdout would otherwise be lost, taking the
;; assertions that already passed with it.
;; Each block is newline-delimited on BOTH sides, so the runner can find the
;; sentinels regardless of what preceded them.
;;
;; NOTE: (newline) is glemax's editing command (it inserts into the buffer),
;; not Guile's port newline, so these are explicit (display "\n").
(define (t name val)
  (display "\n>>>BEGIN<<<\n")
  (display name) (display " => ") (display (norm val)) (display "\n")
  (display ">>>END<<<\n")
  (force-output))

(define (ts name val expected)
  (display "\n>>>BEGIN<<<\n")
  (display name) (display " => ") (display (norm val))
  (display (if (equal? val expected) "" "   *** MISMATCH ***"))
  (display "\n")
  (display ">>>END<<<\n")
  (force-output))

;; Reset the current buffer to a known empty state.
;;
;; NOTE: glemax's delete-region takes no BEG/END (see cases/point.scm),
;; so the region is cleared by setting the mark and deleting it.
;;
;; `prefix-arg' is cleared here as well.  Glemax does not consume the
;; prefix argument (see cases/prefix-arg.scm), so without this a single
;; prefixed command would leak into every later insert in the file and
;; mask the behaviour actually under test.
(define (reset!)
  (setq prefix-arg 1)
  (goto-char 0)
  (set-mark (point-max))
  (if (> (point-max) 0) (delete-region))
  (goto-char 0)
  (deactivate-mark)
  (set-mark 0)
  0)

;; Report the outcome of an operation that Emacs is allowed to signal on,
;; so that "Emacs errors, glemax clamps" shows up as a difference rather
;; than aborting the whole run.
(define (attempt thunk)
  (catch #t thunk (lambda args 'signalled)))

;; Mirror of arity-of in prelude.scm: probe at 0 and 2 arguments.  Any
;; error other than wrong-number-of-args proves the call was accepted.
(define (arity-probe name n)
  (let ((sym (string->symbol name)))
    (catch #t
      (lambda () (apply (module-ref (current-module) sym) (make-list n 1))
              'accepted)
      (lambda (k . args)
        (if (eq? k 'wrong-number-of-args) 'rejected 'accepted-nonarity-error)))))

(define (arity-of name)
  (if (not (defined? (string->symbol name)))
      'absent
      (list (arity-probe name 0) (arity-probe name 2))))

;; Escape a buffer's contents for single-line comparison.
(define (esc s)
  (string-concatenate
   (map (lambda (c)
          (case c ((#\newline) "|NL|") ((#\tab) "|TAB|") (else (string c))))
        (string->list s))))

;; ------------------------------------------------------------------
;; Coordinate adapter.
;;
;; Glemax buffer positions are 0-based; Emacs buffer positions are
;; 1-based (point-min is 0 vs 1).  To compare *behaviour* rather than
;; index base, every position reported or requested by a test goes
;; through these helpers.  On the Emacs side they are the identity.
;;
;; The index-base divergence itself is asserted explicitly in
;; cases/indexing.scm.
;; ------------------------------------------------------------------

(define ebias 1)   ; Emacs position = glemax position + 1

(define (ep) (+ (point) ebias))          ; point
(define (emin) (+ (point-min) ebias))    ; point-min
(define (emax) (+ (point-max) ebias))    ; point-max
(define (emk) (if (number? (mark)) (+ (mark) ebias) (mark)))
(define (elb) (+ (line-beginning-position) ebias))
(define (ele) (+ (line-end-position) ebias))

;; Move to an Emacs-coordinate position.
(define (goto-ec n) (goto-char (- n ebias)))

;; Set the mark at an Emacs-coordinate position.
(define (set-mark-ec n) (set-mark (- n ebias)))

;; Is NAME bound as a procedure?  Mirrored by presentp in prelude.el.
(define (presentp name)
  (if (defined? (string->symbol name)) "yes" "no"))
