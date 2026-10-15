;;; -*- lexical-binding: t; -*-
;;; Load ERT fixtures as Elisp after removing Monad-only top-level metadata.

(defvar glemax-ert-test-directory
  (expand-file-name "ert" (file-name-directory load-file-name)))

(defun glemax-ert-load-fixture (file)
  (let ((temporary-file (make-temp-file "glemax-ert-native-" nil ".el")))
    (unwind-protect
        (progn
          (with-temp-buffer
            (insert-file-contents file)
            (goto-char (point-min))
            (while (re-search-forward "^:TEST-[A-Z-]+[ \t]+.*$" nil t)
              (replace-match ""))
            (write-region (point-min) (point-max) temporary-file nil 'silent))
          (load temporary-file nil t t))
      (when (file-exists-p temporary-file)
        (delete-file temporary-file)))))

(defun glemax-ert-run-native (selector)
  (let ((files (directory-files-recursively
                glemax-ert-test-directory "\\.el\\'")))
    (mapc #'glemax-ert-load-fixture files)
    (ert-run-tests-batch-and-exit selector)))
