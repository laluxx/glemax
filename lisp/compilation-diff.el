;;; compilation-diff.el --- Diffs in the output of a compilation  -*- lexical-binding: t -*-

;; For `compilation-mode-hook': (add-hook 'compilation-mode-hook 'compilation-diff-font-lock)

(defface compilation-diff-context
  '((t :inherit shadow))
  "Face for non-change context lines in compilation inline diffs.")

(defun compilation-diff--in-hunk-p (pos)
  "Return non-nil if the line starting at POS lies inside an active diff hunk.
First rejects POS's own line if it's a shallow-indent status line
\(exactly two leading spaces/tabs followed by content, e.g. \"  ↳ ...\"
or \"  ✓ ...\"), which marks the end of the diff block. Otherwise walks
backward until it finds the owning '@@ ... @@' hunk header (success)
or hits something that isn't part of a hunk body (failure)."
  (save-excursion
    (goto-char pos)
    (forward-line 0)
    (if (looking-at-p "^[ \t][ \t][^ \t\n]")
        nil                             ; the line itself ends the diff block
      (forward-line -1)
      (catch 'done
        (while t
          (cond
           ;; Found the hunk header that owns this line.
           ((looking-at-p "^@@ .* @@")
            (throw 'done t))
           ;; File headers always precede/close a hunk, never continue one.
           ((looking-at-p "^\\(---\\|\\+\\+\\+\\)[ \t]")
            (throw 'done nil))
           ;; A shallow-indent (exactly 2 spaces) status line above us also
           ;; ends the hunk boundary going upward.
           ((looking-at-p "^[ \t][ \t][^ \t\n]")
            (throw 'done nil))
           ;; Ordinary hunk-body line (context/added/removed/no-newline marker):
           ;; keep walking upward.
           ((looking-at-p "^[ \t+-]\\|^\\\\")
            (if (bobp)
                (throw 'done nil)
              (forward-line -1)))
           ;; Anything else means we've left the hunk.
           (t (throw 'done nil))))))))

(defun compilation-diff--context-matcher (limit)
  "Font-lock MATCHER: next context line that is really inside a hunk."
  (let (found)
    (while (and (not found)
                (re-search-forward "^[ \t][^\n]*\\(?:\n\\|\\'\\)" limit t))
      (when (compilation-diff--in-hunk-p (match-beginning 0))
        (setq found t)))
    found))

(defun compilation-diff--added-matcher (limit)
  "Font-lock MATCHER: next '+' line that is really inside a hunk."
  (let (found)
    (while (and (not found)
                (re-search-forward "^\\+\\(?:[ \t][^\n]*\\)?\\(?:\n\\|\\'\\)" limit t))
      (when (compilation-diff--in-hunk-p (match-beginning 0))
        (setq found t)))
    found))

(defun compilation-diff--removed-matcher (limit)
  "Font-lock MATCHER: next '-' line that is really inside a hunk."
  (let (found)
    (while (and (not found)
                (re-search-forward "^-\\(?:[ \t][^\n]*\\)?\\(?:\n\\|\\'\\)" limit t))
      (when (compilation-diff--in-hunk-p (match-beginning 0))
        (setq found t)))
    found))

(defun compilation-diff-font-lock ()
  "Inject diff-mode font-locking into compilation-mode buffers."
  (font-lock-add-keywords
   nil
   '(;; 1. File headers: '--- file' or '+++ actual'
     ("^\\(---\\|\\+\\+\\+\\)[ \t].*\n?" 0 'diff-file-header append)

     ;; 2. Hunk headers: '@@ -7,7 +7,7 @@'
     ("^@@ .* @@\n?" 0 'diff-hunk-header append)

     ;; 3. Added lines — only when actually inside a hunk.
     (compilation-diff--added-matcher 0 'diff-added append)

     ;; 4. Removed lines — only when actually inside a hunk.
     (compilation-diff--removed-matcher 0 'diff-removed append)

     ;; 5. Context lines — only when actually inside a hunk.
     (compilation-diff--context-matcher 0 'compilation-diff-context append)

     ;; 6. Tree Unicode characters: reset to default to pierce through leaking shadow faces
     ("[├└│─]+" 0 'default override)

     ;; 7. Variable names before '::' (e.g. fuzz-id-int ::)
     ("\\([a-zA-Z0-9_-]+\\)[ \t]*::" 1 'font-lock-variable-face override))))

(provide 'compilation-diff)
