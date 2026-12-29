(help-with-tutorial)
(princ (format "%s %s\n" (buffer-size) (mapcar (lambda (c) (nth 1 c)) (tutorial--find-changed-keys tutorial--default-keys))))
(princ (string-to-char "a"))
(princ (buffer-substring (point-min) (+ (point-min) 1700)))
