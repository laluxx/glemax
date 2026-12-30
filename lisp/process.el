;;; process.el --- Programs that run alongside the editor  -*- lexical-binding: t; -*-

;;; Commentary:

;; What src/process.c of GNU Emacs offers to Lisp: `make-process', filters,
;; sentinels, `accept-process-output', `call-process' and their family.  The
;; primitives subprocess-... of src/subprocess.c start the programs and move
;; the bytes; when there is news, the editor calls `process--dispatch'.

;;; Code:

(defvar process-environment nil
  "List of overridden environment variables for subprocesses to inherit.
Each element should be a string of the form ENVVARNAME=VALUE.")
(defvar process-connection-type t
  "Control type of device used to communicate with subprocesses.
Values are nil to use a pipe, or t or `pty' to use a pty.")
(defvar process-adaptive-read-buffering nil
  "Accepted for compatibility: output is always gathered for a moment.")
(defvar delete-exited-processes t
  "Non-nil means delete processes immediately when they exit.")
(defvar read-process-output-max 65536
  "Maximum number of bytes to read from subprocess in a single chunk.")
(defvar inhibit-changing-match-data nil)
(defvar process-coding-system-alist nil)
(defvar default-process-coding-system '(utf-8-unix . utf-8-unix))
(defvar coding-system-for-read nil)
(defvar coding-system-for-write nil)
(defvar shell-file-name "/bin/sh"
  "File name to load inferior shells from.")
(defvar shell-command-switch "-c"
  "Switch used to have the shell execute its command line argument.")
(defvar null-device "/dev/null" "The system null device.")
(defvar exec-path nil
  "List of directories to search programs to run in subprocesses.")
(defvar exec-directory "/usr/lib/" "Directory for executables of the editor.")
(defvar process-file-side-effects t)
(defvar process-file-return-signal-string nil)

(cl-defstruct (process (:constructor process--make)
                       (:conc-name process--)
                       (:predicate processp)
                       (:copier nil))
  name number id buffer filter sentinel mark status code plist command
  terminal query type coding stderr stopped input)

(defvar process--list nil "The processes, the last one first.")

;;; Looking them up

(defun process-list ()
  "Return a list of all processes that are Emacs sub-processes."
  (copy-sequence process--list))

(defun get-process (name)
  "Return the process named NAME (a string), or nil if there is none."
  (if (processp name) name
    (seq-find (lambda (process) (equal (process--name process) name))
              process--list)))

(defun get-buffer-process (buffer)
  "Return the (or a) live process associated with BUFFER.
BUFFER may be a buffer or the name of one.  Return nil if there is none."
  (let ((buffer (and buffer (get-buffer buffer))))
    (and buffer
         (seq-find (lambda (process) (eq (process--buffer process) buffer))
                   process--list))))

(defun process--of (what)
  "Return the process that WHAT, a process, buffer, name or nil, stands for."
  (cond ((processp what) what)
        ((null what)
         (or (get-buffer-process (current-buffer))
             (error "Buffer %s has no process" (buffer-name))))
        ((bufferp what)
         (or (get-buffer-process what)
             (error "Buffer %s has no process" (buffer-name what))))
        ((stringp what)
         (or (get-process what) (get-buffer-process what)
             (error "Process %s does not exist" what)))
        (t (signal 'wrong-type-argument (list 'processp what)))))

(defun process-name (process) "Return the name of PROCESS." (process--name process))
(defun process-buffer (process)
  "Return the buffer PROCESS is associated with."
  (process--buffer process))
(defun process-filter (process)
  "Return the filter function of PROCESS."
  (process--filter process))
(defun process-sentinel (process)
  "Return the sentinel of PROCESS."
  (process--sentinel process))
(defun process-mark (process)
  "Return the marker for the end of the last output from PROCESS."
  (process--mark process))
(defun process-command (process)
  "Return the command that was executed to start PROCESS."
  (process--command process))
(defun process-id (process) "Return the process id of PROCESS." (process--id process))
(defun process-type (process)
  "Return the connection type of PROCESS: `real'."
  (process--type process))
(defun process-tty-name (process &optional _stream)
  "Return the name of the terminal PROCESS uses, or nil if none."
  (and (process--terminal process) "/dev/pts"))
(defun process-plist (process) "Return the plist of PROCESS." (process--plist process))
(defun set-process-plist (process plist)
  "Replace the plist of PROCESS with PLIST.  Return PLIST."
  (setf (process--plist process) plist)
  plist)
(defun process-get (process propname)
  "Return the value of PROCESS' PROPNAME property."
  (plist-get (process--plist process) propname))
(defun process-put (process propname value)
  "Change PROCESS' PROPNAME property to VALUE."
  (set-process-plist process
                     (plist-put (process--plist process) propname value)))
(defun process-contact (process &optional _key _no-block)
  "Return the contact info of PROCESS; t for a real child process."
  (eq (process--type process) 'real))
(defun process-query-on-exit-flag (process)
  "Return the current value of query-on-exit flag for PROCESS."
  (process--query process))
(defun set-process-query-on-exit-flag (process flag)
  "Specify if query is needed for PROCESS when Emacs is exited."
  (setf (process--query process) flag)
  flag)
(defun process-coding-system (process)
  "Return a cons of coding systems for decoding and encoding of PROCESS."
  (process--coding process))
(defun set-process-coding-system (process &optional decoding encoding)
  "Set coding systems of PROCESS to DECODING and ENCODING."
  (setf (process--coding process) (cons decoding encoding))
  nil)
(defun process-datagram-address (_process) nil)
(defun set-process-inherit-coding-system-flag (_process flag) flag)

(defun process-status (process)
  "Return the status of PROCESS.
The value is one of `run', `stop', `exit', `signal' or nil."
  (let ((process (if (or (null process) (stringp process) (bufferp process))
                     (or (and (stringp process) (get-process process))
                         (get-buffer-process (or process (current-buffer))))
                   process)))
    (and process
         (if (and (process--stopped process)
                  (eq (process--status process) 'run))
             'stop
           (process--status process)))))

(defun process-exit-status (process)
  "Return the exit status of PROCESS or the signal number that killed it."
  (or (process--code process) 0))

(defun process-live-p (process)
  "Return non-nil if PROCESS is alive."
  (and (processp process)
       (memq (process-status process) '(run open listen connect stop))))

(defun set-process-buffer (process buffer)
  "Set buffer associated with PROCESS to BUFFER (a buffer, or nil)."
  (setf (process--buffer process) buffer)
  buffer)

(defun set-process-filter (process filter)
  "Give PROCESS the filter function FILTER; nil means default."
  (setf (process--filter process)
        (or filter #'internal-default-process-filter))
  filter)

(defun set-process-sentinel (process sentinel)
  "Give PROCESS the sentinel SENTINEL; nil for default."
  (setf (process--sentinel process)
        (or sentinel #'internal-default-process-sentinel))
  sentinel)

(defun set-process-window-size (process height width)
  "Tell PROCESS that it has logical window size WIDTH by HEIGHT."
  (and (process--number process)
       (subprocess-set-size (process--number process) height width)))

(defun set-process-thread (_process thread) thread)
(defun process-thread (_process) nil)

;;; Starting them

(defun process--unique-name (name)
  "Return NAME, or that with a number if there is such a process."
  (if (not (get-process name)) name
    (let ((n 1))
      (while (get-process (format "%s<%d>" name n)) (setq n (1+ n)))
      (format "%s<%d>" name n))))

(defun process--environment ()
  "Return the variables of a new process."
  (if (null process-environment) nil
    (let ((seen (make-hash-table :test 'equal)) (result nil))
      (dolist (entry (append process-environment (process--own-environment)))
        (let ((name (car (split-string entry "="))))
          (unless (gethash name seen)
            (puthash name t seen)
            (when (string-search "=" entry) (push entry result)))))
      (nreverse result))))

(defun process--directory ()
  (let ((directory (expand-file-name (or default-directory "/"))))
    (unless (file-directory-p directory)
      (signal 'file-missing
              (list "Setting current directory" "No such file or directory"
                    directory)))
    directory))

(defun make-process (&rest args)
  "Start a program in a subprocess.  Return the process object for it.
ARGS are :name NAME, :buffer BUFFER, :command COMMAND, :coding CODING,
:noquery BOOL, :connection-type TYPE (`pipe' or `pty'), :filter FILTER,
:sentinel SENTINEL and :stderr STDERR."
  (let* ((name (plist-get args :name))
         (command (plist-get args :command))
         (buffer (plist-get args :buffer))
         (buffer (and buffer (get-buffer-create buffer)))
         (type (if (plist-member args :connection-type)
                   (or (plist-get args :connection-type)
                       process-connection-type)
                 process-connection-type))
         (type (if (consp type) (cdr type) type))
         (terminal (and type (not (eq type 'pipe)) t)))
    (unless (stringp name) (signal 'wrong-type-argument (list 'stringp name)))
    (let* ((number (subprocess-start command (process--directory)
                                     (process--environment) terminal))
           (process
            (progn
              (when (stringp number)
                (signal 'file-missing
                        (list "Searching for program" number (car command))))
              (process--make
               :name (process--unique-name name) :number number
               :id (subprocess-id number) :buffer buffer
               :filter (or (plist-get args :filter)
                           #'internal-default-process-filter)
               :sentinel (or (plist-get args :sentinel)
                             #'internal-default-process-sentinel)
               :mark (make-marker) :status 'run :code nil :plist nil
               :command command :terminal terminal
               :query (not (plist-get args :noquery)) :type 'real
               :coding (cons 'utf-8-unix 'utf-8-unix) :stopped nil))))
      (when buffer
        (with-current-buffer buffer
          (set-marker (process--mark process) (point-max))))
      (push process process--list)
      process)))

(defun start-process (name buffer program &rest program-args)
  "Start a program in a subprocess.  Return the process object for it.
NAME is name for process.  BUFFER is the buffer to associate with it."
  (make-process :name name :buffer buffer :command (cons program program-args)))

(defun start-file-process (name buffer program &rest program-args)
  "Start a program in a subprocess, as `start-process'."
  (make-process :name name :buffer buffer :command (cons program program-args)))

(defun start-process-shell-command (name buffer command)
  "Start a program in a subprocess.  Return the process object for it.
COMMAND is the shell command to run."
  (make-process :name name :buffer buffer
                :command (list shell-file-name shell-command-switch command)))

(defun start-file-process-shell-command (name buffer command)
  "Start a program in a subprocess, as `start-process-shell-command'."
  (start-process-shell-command name buffer command))

;;; Their output

(defun internal-default-process-filter (process text)
  "Insert TEXT, the output of PROCESS, in its buffer at the process mark."
  (let ((buffer (process--buffer process)))
    (when (buffer-live-p buffer)
      (with-current-buffer buffer
        (let* ((mark (process--mark process))
               (at (if (marker-position mark)
                       (max (point-min) (min (point-max) (marker-position mark)))
                     (point-max)))
               (following (= (point) at))
               (old (copy-marker (point)))
               (inhibit-read-only t))
          (goto-char at)
          (insert-before-markers text)
          (set-marker mark (point))
          (unless following (goto-char old))
          (set-marker old nil))))))

(defun internal-default-process-sentinel (process message)
  "Say in the buffer of PROCESS that its status is MESSAGE."
  (let ((buffer (process--buffer process)))
    (when (and (buffer-live-p buffer) (not (eq (process--status process) 'run)))
      (with-current-buffer buffer
        (let* ((mark (process--mark process))
               (following (= (point) (point-max)))
               (old (copy-marker (point)))
               (inhibit-read-only t))
          (goto-char (or (marker-position mark) (point-max)))
          (insert-before-markers "\nProcess " (process--name process) " " message)
          (set-marker mark (point))
          (unless following (goto-char old))
          (set-marker old nil)
          (force-mode-line-update))))))

(defconst process--signals
  '((1 . "hangup") (2 . "interrupt") (3 . "quit") (4 . "illegal instruction")
    (5 . "trace/breakpoint trap") (6 . "aborted") (7 . "bus error")
    (8 . "floating point exception") (9 . "killed")
    (10 . "user defined signal 1") (11 . "segmentation fault")
    (12 . "user defined signal 2") (13 . "broken pipe") (14 . "alarm clock")
    (15 . "terminated") (24 . "cpu time limit exceeded")
    (25 . "file size limit exceeded") (31 . "bad system call"))
  "What the system calls the signals, in lower case.")

(defun process--signal-name (number)
  (or (cdr (assq number process--signals)) (format "unknown signal %d" number)))

(defun process--status-message (process)
  (let ((code (process--code process)))
    (cond ((eq (process--status process) 'signal)
           (concat (process--signal-name code) "\n"))
          ((eql code 0) "finished\n")
          (t (format "exited abnormally with code %d\n" code)))))

(defun process--call (what function process text)
  "Call FUNCTION, the WHAT of PROCESS, with PROCESS and TEXT."
  (when (and function (not (eq function t)))
    (let ((buffer (current-buffer)))
      (condition-case-unless-debug err
          (save-match-data (funcall function process text))
        (error (message "error in process %s: %s" what
                        (error-message-string err))))
      (when (buffer-live-p buffer) (set-buffer buffer)))))

(defun process--forget (process)
  (setq process--list (delq process process--list))
  (setf (process--number process) nil))

(defun process--take (process)
  "Handle what there is of PROCESS; return non-nil if it was anything."
  (let ((news (and (process--number process)
                   (not (eq (process--filter process) t))
                   (subprocess-read (process--number process)))))
    (cond
     ((stringp news)
      (process--call "filter" (process--filter process) process news)
      t)
     (news
      (setf (process--status process) (if (consp news) 'signal 'exit))
      (setf (process--code process) (if (consp news) (car news) news))
      (process--forget process)
      (process--call "sentinel" (process--sentinel process) process
                     (process--status-message process))
      t))))

(defun process--dispatch ()
  "Handle what the processes have written, and the ends of them."
  (dolist (process process--list) (process--take process)))

(defun accept-process-output (&optional process seconds millisec just-this-one)
  "Allow any pending output from subprocesses to be read by Emacs.
Return non-nil if we received any output from PROCESS (or, if PROCESS is
nil, from any process) before the timeout expired."
  (let* ((time (and (or seconds millisec)
                    (+ (or seconds 0) (/ (or millisec 0) 1000.0))))
         (end (and time (+ (float-time) time)))
         (got nil) (more t))
    (while more
      (dolist (each (if (and process just-this-one) (list process) process--list))
        (when (and (process--take each) (or (null process) (eq each process)))
          (setq got t)))
      (cond (got (setq more nil))
            ((and process (not (process--number process))) (setq more nil))
            ((and end (>= (float-time) end)) (setq more nil))
            ((and (null process--list) (null end)) (setq more nil))
            (t (subprocess-wait
                (if end (max 0.001 (min 0.1 (- end (float-time)))) 0.1)))))
    got))

(defun waiting-for-user-input-p () "Return non-nil if Emacs is waiting for input." nil)

;;; Their input, and signals

(defun process-send-string (process string)
  "Send PROCESS the contents of STRING as input."
  (let ((process (process--of process)))
    (unless (process--number process)
      (error "Process %s not running: %s" (process--name process)
             (process--status-message process)))
    (subprocess-send (process--number process) string)))

(defun process-send-region (process start end)
  "Send current contents of region as input to PROCESS."
  (process-send-string process (buffer-substring-no-properties start end)))

(defun process-send-eof (&optional process)
  "Make PROCESS see end-of-file in its input."
  (let ((process (process--of process)))
    (when (process--number process)
      (subprocess-send (process--number process) nil))
    process))

(defconst process--signal-numbers
  '((SIGHUP . 1) (SIGINT . 2) (SIGQUIT . 3) (SIGABRT . 6) (SIGKILL . 9)
    (SIGUSR1 . 10) (SIGSEGV . 11) (SIGUSR2 . 12) (SIGPIPE . 13) (SIGALRM . 14)
    (SIGTERM . 15) (SIGCHLD . 17) (SIGCONT . 18) (SIGSTOP . 19) (SIGTSTP . 20)
    (SIGWINCH . 28)))

(defun process--signal-number (signal)
  (cond ((integerp signal) signal)
        ((cdr (assq (if (stringp signal) (intern signal) signal)
                    process--signal-numbers)))
        ((cdr (assq (intern (concat "SIG" (upcase (format "%s" signal))))
                    process--signal-numbers)))
        (t (error "Undefined signal name %s" signal))))

(defun process--send-signal (process signal)
  (let ((process (process--of process)))
    (when (process--number process)
      (subprocess-signal (process--number process) signal t))
    process))

(defun signal-process (process sigcode &optional _remote)
  "Send PROCESS the signal with code SIGCODE."
  (let ((signal (process--signal-number sigcode)))
    (if (integerp process)
        (call-process "kill" nil nil nil (format "-%d" signal)
                      (number-to-string process))
      (let ((process (process--of process)))
        (if (null (process--number process)) -1
          (subprocess-signal (process--number process) signal nil)
          0)))))

(defun interrupt-process (&optional process _current-group)
  "Interrupt process PROCESS."
  (process--send-signal process 2))
(defun kill-process (&optional process _current-group)
  "Kill process PROCESS.  May be process or name of one."
  (process--send-signal process 9))
(defun quit-process (&optional process _current-group)
  "Send QUIT signal to process PROCESS."
  (process--send-signal process 3))
(defun stop-process (&optional process _current-group)
  "Stop process PROCESS."
  (let ((process (process--send-signal process 20)))
    (setf (process--stopped process) t)
    process))
(defun continue-process (&optional process _current-group)
  "Continue process PROCESS."
  (let ((process (process--send-signal process 18)))
    (setf (process--stopped process) nil)
    process))

(defun process--reap (number)
  "Wait for the end of the killed program NUMBER, without its last words."
  (let ((news nil) (tries 0))
    (while (and (< tries 200)
                (or (null (setq news (subprocess-read number))) (stringp news)))
      (unless news (subprocess-wait 0.01) (setq tries (1+ tries))))))

(defun delete-process (&optional process)
  "Delete PROCESS: kill it and forget about it immediately."
  (let* ((process (process--of process)) (number (process--number process)))
    (when number
      (subprocess-signal number 9 t)
      (process--reap number)
      (setf (process--status process) 'signal)
      (setf (process--code process) 9)
      (process--forget process)
      (process--call "sentinel" (process--sentinel process) process "killed\n"))
    nil))

(defun process--buffer-killed (buffer)
  "Hang up the processes of BUFFER, which is about to be killed."
  (dolist (process process--list)
    (when (eq (process--buffer process) buffer)
      (when (process--number process)
        (subprocess-signal (process--number process) 1 t))
      (setf (process--buffer process) nil))))

(defun process-kill-buffer-query-function ()
  "Ask before killing a buffer that has a running process."
  (let ((process (get-buffer-process (current-buffer))))
    (or (not process)
        (not (memq (process-status process) '(run stop open listen)))
        (not (process-query-on-exit-flag process))
        (yes-or-no-p
         (format "Buffer %S has a running process; kill it? "
                 (buffer-name (current-buffer)))))))
(add-hook 'kill-buffer-query-functions #'process-kill-buffer-query-function)

;;; Waiting for a program

(defun process--run (words directory destination)
  "Run WORDS and wait for the end, giving the output to DESTINATION.
That is a function, or nil.  Return the status, or a string for a signal."
  (let ((number (subprocess-start words directory (process--environment) nil))
        (status nil))
    (when (stringp number)
      (signal 'file-missing (list "Searching for program" number (car words))))
    (subprocess-send number nil)
    (unwind-protect
        (while (null status)
          (let ((news (subprocess-read number)))
            (cond ((stringp news) (when destination (funcall destination news)))
                  (news (setq status news))
                  (t (subprocess-wait 0.1)))))
      (unless status
        (subprocess-signal number 9 t)
        (process--reap number)))
    (if (consp status) (capitalize (process--signal-name (car status))) status)))

(defun call-process (program &optional infile destination display &rest args)
  "Call PROGRAM synchronously in separate process.
The program's input comes from file INFILE (nil means `/dev/null').
Insert output in DESTINATION before point; t means current buffer; nil for
DESTINATION means discard it; 0 means discard and don't wait; a list
\(REAL-DESTINATION STDERR-FILE) separates the error output."
  (let* ((found (or (executable-find program)
                    (signal 'file-missing
                            (list "Searching for program"
                                  "No such file or directory" program))))
         (errors (if (consp destination) (car (cdr destination)) t))
         (target (if (and (consp destination) (not (eq (car destination) :file)))
                     (car destination)
                   destination))
         (directory (process--directory))
         (redirections
          (concat
           " < " (shell-quote-argument
                  (if infile (expand-file-name infile) "/dev/null"))
           (if (eq (car-safe target) :file)
               (concat " > " (shell-quote-argument
                              (expand-file-name (nth 1 target))))
             "")
           (cond ((eq target 0) " > /dev/null 2>&1")
                 ((null errors) " 2> /dev/null")
                 ((stringp errors)
                  (concat " 2> " (shell-quote-argument (expand-file-name errors))))
                 (t " 2>&1"))))
         (words (append (list "/bin/sh" "-c"
                              (concat (if (eq target 0) "" "exec ")
                                      "\"$0\" \"$@\"" redirections
                                      (if (eq target 0) " &" "")))
                        (cons found args)))
         (buffer (cond ((eq target t) (current-buffer))
                       ((or (stringp target) (bufferp target))
                        (get-buffer-create target)))))
    (if (eq target 0)
        (progn (process--run words directory nil) nil)
      (process--run words directory
                    (and buffer
                         (lambda (text)
                           (with-current-buffer buffer (insert text))
                           (when display (redisplay))))))))

(defun process-file (program &optional infile buffer display &rest args)
  "Process files synchronously in a separate process, as `call-process'."
  (apply #'call-process program infile buffer display args))

(defun call-process-shell-command (command &optional infile buffer display
                                           &rest args)
  "Execute the shell command COMMAND synchronously in separate process."
  (call-process shell-file-name infile buffer display shell-command-switch
                (mapconcat #'identity (cons command args) " ")))

(defun process-file-shell-command (command &optional infile buffer display
                                           &rest _args)
  "Process files synchronously in a separate process."
  (call-process-shell-command command infile buffer display))

(defun call-process-region (start end program &optional delete buffer display
                                  &rest args)
  "Send text from START to END to a synchronous process running PROGRAM.
START can be a string.  Delete the text if DELETE is non-nil."
  (let ((file (make-temp-file "glemax"))
        (text (cond ((stringp start) start)
                    ((null start) (buffer-string))
                    (t (buffer-substring-no-properties start end)))))
    (unwind-protect
        (progn
          (with-temp-buffer
            (insert text)
            (write-region (point-min) (point-max) file nil 'silent))
          (when (and delete (not (stringp start)))
            (if start (delete-region start end)
              (delete-region (point-min) (point-max))))
          (apply #'call-process program file buffer display args))
      (delete-file file))))

(defun call-shell-region (start end command &optional delete buffer)
  "Send text from START to END as input to an inferior shell running COMMAND."
  (call-process-region start end shell-file-name delete buffer nil
                       shell-command-switch command))

(defun process-lines-handling-status (program status-handler &rest args)
  "Execute PROGRAM with ARGS, returning its output as a list of lines."
  (with-temp-buffer
    (let ((status (apply #'call-process program nil (current-buffer) nil args)))
      (if status-handler (funcall status-handler status)
        (unless (eq status 0)
          (error "%s exited with status %s" program status)))
      (split-string (buffer-string) "\n" t))))

(defun process-lines (program &rest args)
  "Execute PROGRAM with ARGS, returning its output as a list of lines.
Signal an error if the program returns with a non-zero exit status."
  (apply #'process-lines-handling-status program nil args))

(defun process-lines-ignore-status (program &rest args)
  "Execute PROGRAM with ARGS, returning its output as a list of lines."
  (apply #'process-lines-handling-status program #'ignore args))

(defun shell-command-to-string (command)
  "Execute shell command COMMAND and return its output as a string."
  (with-temp-buffer
    (call-process shell-file-name nil t nil shell-command-switch command)
    (buffer-string)))

;;; The environment

(defun getenv-internal (variable &optional env)
  "Get the value of environment variable VARIABLE, a string, or nil."
  (let ((found (seq-find (lambda (entry)
                           (or (equal entry variable)
                               (string-prefix-p (concat variable "=") entry)))
                         (or env process-environment))))
    (cond ((null found) (and (null env) (process--getenv variable)))
          ((equal found variable) nil)
          (t (substring found (1+ (length variable)))))))

(defun getenv (variable &optional _frame)
  "Get the value of environment variable VARIABLE, or nil if undefined."
  (interactive (list (read-string "Get environment variable: ")))
  (let ((value (getenv-internal variable)))
    (when (called-interactively-p 'interactive)
      (message "%s" (or value "Not set")))
    value))

(defun setenv-internal (env variable value keep-empty)
  "Return ENV with VARIABLE set to VALUE, or without it."
  (let ((rest (seq-remove (lambda (entry)
                            (or (equal entry variable)
                                (string-prefix-p (concat variable "=") entry)))
                          env)))
    (cond (value (cons (concat variable "=" value) rest))
          (keep-empty (cons variable rest))
          (t rest))))

(defun setenv (variable &optional value substitute-env-vars)
  "Set the value of the environment variable named VARIABLE to VALUE."
  (interactive (list (read-string "Set environment variable: ")
                     (read-string "Value: ")))
  (when (and value substitute-env-vars)
    (setq value (substitute-in-file-name value)))
  (setq process-environment
        (setenv-internal process-environment variable value t))
  value)

(defun process--startup ()
  "Take what depends on the environment of this session."
  (setq shell-file-name (or (process--getenv "SHELL") "/bin/sh"))
  (setq exec-path (split-string (or (process--getenv "PATH") "/bin:/usr/bin")
                                ":" t)))

(defun executable-find (command &optional _remote)
  "Search for COMMAND in variable `exec-path' and return the absolute file name.
Return nil if COMMAND is not found anywhere in `exec-path'."
  (if (string-search "/" command)
      (let ((file (expand-file-name command)))
        (and (file-executable-p file) (not (file-directory-p file)) file))
    (let ((directories exec-path) (found nil))
      (while (and directories (not found))
        (let ((file (expand-file-name command (or (car directories) "."))))
          (when (and (file-executable-p file) (not (file-directory-p file)))
            (setq found file)))
        (setq directories (cdr directories)))
      found)))

(defun process--kill-all ()
  "Hang up all processes, as the editor ends."
  (dolist (process process--list)
    (when (process--number process)
      (subprocess-signal (process--number process) 1 t))))
(add-hook 'kill-emacs-hook #'process--kill-all)

(defun process--exit-query ()
  "Ask whether to exit although there are processes."
  (or (not (seq-find (lambda (process)
                       (and (process-live-p process)
                            (process-query-on-exit-flag process)))
                     process--list))
      (yes-or-no-p "Active processes exist; kill them and exit anyway? ")))

;;; Listing

(define-derived-mode process-menu-mode special-mode "Process Menu"
  "Major mode for listing the processes called by Emacs.")

(defun list-processes--insert ()
  (insert (format "%-15s %-7s %-7s %-20s %s\n"
                  "Process" "PID" "Status" "Buffer" "Command"))
  (dolist (process process--list)
    (insert (format "%-15s %-7s %-7s %-20s %s\n" (process-name process)
                    (or (process-id process) "--") (process-status process)
                    (if (buffer-live-p (process-buffer process))
                        (buffer-name (process-buffer process))
                      "--")
                    (mapconcat #'identity (process-command process) " ")))))

(defun list-processes (&optional _query-only buffer)
  "Display a list of all processes that are Emacs sub-processes."
  (interactive)
  (let ((buffer (get-buffer-create (or buffer "*Process List*"))))
    (with-current-buffer buffer
      (process-menu-mode)
      (let ((inhibit-read-only t))
        (erase-buffer)
        (list-processes--insert)
        (goto-char (point-min))))
    (display-buffer buffer)
    nil))

(provide 'process)
;;; process.el ends here
