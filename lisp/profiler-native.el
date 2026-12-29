;;; profiler-native.el --- What profiler.el needs of the editor  -*- lexical-binding: t; -*-

;; In Emacs these are C functions.  The sampler here is src/profiler_native.c,
;; whose logs are lists of (STACK . COUNT) with the innermost function first.

;;; Code:

(defcustom profiler-report-on-stop nil
  "Non-nil means `profiler-stop' shows the report, as `profiler-report' does."
  :type 'boolean)

(defcustom profiler-save-on-exit t
  "Non-nil means a profile that was not looked at is saved on exit."
  :type 'boolean)

(defcustom profiler-save-file "glemax-profile.mon"
  "The file for `profiler-save-on-exit'.  `profiler-find-profile' opens it."
  :type 'file)

(defconst profiler-max-stack-depth 24
  "Number of functions in a backtrace of a log.")

(defvar profiler-cpu-log)
(defvar profiler-memory-log)
(defvar profiler--unsaved nil "Non-nil when there may be a profile to save.")

(defun profiler--native-log (records)
  "Return RECORDS of the native profiler as a log: a hash table of backtraces."
  (let ((log (make-hash-table :test 'equal)))
    ;; A backtrace that is complete ends in nil; others are cut there.
    (dolist (record records)
      (let ((names (mapcar #'intern (car record))))
        (puthash (apply #'vector
                        (append names
                                (make-list (- profiler-max-stack-depth
                                              (length names))
                                           nil)))
                 (cdr record) log)))
    log))

(defun profiler-cpu-running-p () "Return non-nil if the CPU profiler is running."
  (profiler-native-cpu-running-p))
(defun profiler-memory-running-p () "Return non-nil if the memory profiler is running."
  (profiler-native-memory-running-p))

(defun profiler-cpu-start (interval)
  "Start or restart the CPU profiler.
It takes a sample every INTERVAL nanoseconds."
  (when (profiler-cpu-running-p) (error "CPU profiler is already running"))
  (setq profiler--unsaved t)
  (profiler-native-cpu-start interval)
  t)
(defun profiler-memory-start ()
  "Start or restart the memory profiler.
It counts the bytes that each function allocates."
  (when (profiler-memory-running-p) (error "Memory profiler is already running"))
  (setq profiler--unsaved t)
  (profiler-native-memory-start)
  t)

(defun profiler-cpu-stop () "Stop the CPU profiler.  Return non-nil if it was running."
  (when (profiler-cpu-running-p) (profiler-native-cpu-stop) t))
(defun profiler-memory-stop () "Stop the memory profiler.  Return non-nil if it was running."
  (when (profiler-memory-running-p) (profiler-native-memory-stop) t))

(defun profiler-cpu-log () "Return the log of the CPU profiler."
  (profiler--native-log (profiler-native-cpu-log)))
(defun profiler-memory-log () "Return the log of the memory profiler."
  (profiler--native-log (profiler-native-memory-log)))

(defun profiler--save-on-exit ()
  "Save the last profile if nobody saw a report of it."
  (when (and profiler-save-on-exit profiler--unsaved)
    (when (profiler-running-p)
      (let ((profiler-report-on-stop nil)) (profiler-stop)))
    (let ((profile (cond (profiler-cpu-log (profiler-cpu-profile))
                         (profiler-memory-log (profiler-memory-profile)))))
      (when profile (profiler-write-profile profile profiler-save-file)))))
(add-hook 'kill-emacs-hook #'profiler--save-on-exit)

;;; The report of `glemax --profile=FILE'

(defvar-keymap startup-profile-report-mode-map
  :doc "Keymap for `startup-profile-report-mode'."
  "n" #'next-line
  "p" #'previous-line
  "q" #'kill-buffer-and-window)

(define-derived-mode startup-profile-report-mode special-mode "Startup-Profile"
  "Major mode for reading the reports that `glemax --profile' writes.")

(defun profiler-startup-report (filename)
  "Show FILENAME, which `glemax --profile=FILENAME' wrote."
  (interactive "fRead startup profile report: ")
  (let ((buffer (find-file-noselect filename)))
    (with-current-buffer buffer
      (startup-profile-report-mode)
      (goto-char (point-min)))
    (display-buffer buffer)
    buffer))

(provide 'profiler-native)
;;; profiler-native.el ends here
