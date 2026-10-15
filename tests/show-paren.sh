#!/bin/sh
set -eu

root=$(CDPATH= cd -- "$(dirname -- "$0")/.." && pwd)

printf 'show-paren-match\n' | "$root/glemax" --batch \
  --eval "(primitive-load \"$root/init.mon\")" \
  --eval '(describe-face)' \
  --eval '(set-buffer "*Face*")' \
  --eval '(let ((text (buffer-substring 0 (buffer-size))))
            (for-each
             (lambda (section)
               (unless (string-contains text section)
                 (error "show-paren-match face report is missing: ~a" section)))
             (list "Face: show-paren-match (sample) (customize this face)"
                   "Face used for a matching paren."
                   "Weight: bold"
                   "Foreground: #9587DD"
                   "Background: #2A2931")))'

"$root/glemax" --batch \
  --eval "(primitive-load \"$root/init.mon\")" \
  --eval '(setq show-paren-delay 0)' \
  --eval "(unless (minor-mode-active? 'show-paren-mode (current-buffer)) (error \"show-paren-mode is not enabled by init.mon\"))" \
  --eval "(unless (defined? 'show-paren--invalidate) (error \"show-paren hook function was lost during init\"))" \
  --eval '(unless (equal? (face-foreground '\''show-paren-match) "#9587dd") (error "active theme did not style show-paren-match foreground"))' \
  --eval '(unless (equal? (face-background '\''show-paren-match) "#2a2931") (error "active theme did not style show-paren-match background"))' \
  --eval '(unless (commandp show-paren-mode) (error "show-paren-mode is not an interactive command"))' \
  --eval '(unless (commandp show-paren-local-mode) (error "show-paren-local-mode is not an interactive command"))' \
  --eval '(set-buffer (get-buffer-create "*show-paren-test*"))' \
  --eval '(insert "(foo [bar])")' \
  --eval '(put-text-property 1 4 '\''face '\''font-lock-string-face)' \
  --eval '(goto-char 0)' \
  --eval '(run-hooks '\''post-command-hook)' \
  --eval '(unless (eq? (get-text-property 0 '\''face) '\''show-paren-match) (error "opening paren did not receive the actual face property"))' \
  --eval '(unless (eq? (get-text-property 10 '\''face) '\''show-paren-match) (error "matching paren did not receive the actual face property"))' \
  --eval '(unless (= (face-id-at-position 0) (face-id-from-name "show-paren-match")) (error "opening paren did not resolve to show-paren-match for rendering"))' \
  --eval '(unless (= (face-id-at-position 10) (face-id-from-name "show-paren-match")) (error "matching paren did not resolve to show-paren-match for rendering"))' \
  --eval '(show-paren-mode -1)' \
  --eval '(run-hooks '\''post-command-hook)' \
  --eval '(unless (= (face-id-at-position 0) (face-id-from-name "default")) (error "disabling show-paren left a rendered face behind"))' \
  --eval '(show-paren-mode 1)' \
  --eval '(run-hooks '\''post-command-hook)' \
  --eval '(unless (= (face-id-at-position 0) (face-id-from-name "show-paren-match")) (error "re-enabling show-paren did not restore the rendered face"))' \
  --eval '(goto-char 10)' \
  --eval '(run-hooks '\''post-command-hook)' \
  --eval '(unless (eq? (get-text-property 5 '\''face) '\''show-paren-match) (error "nested matching paren was not highlighted"))' \
  --eval '(unless (eq? (get-text-property 1 '\''face) '\''font-lock-string-face) (error "show-paren destroyed an existing face property"))'

"$root/glemax" --batch \
  --eval "(primitive-load \"$root/init.mon\")" \
  --eval '(setq show-paren-delay 0)' \
  --eval '(set-buffer (get-buffer-create "*show-paren-nested-backward-test*"))' \
  --eval '(insert "( .(   )  )")' \
  --eval '(goto-char 11)' \
  --eval '(run-hooks '\''post-command-hook)' \
  --eval '(unless (eq? (get-text-property 0 '\''face) '\''show-paren-match) (error "backward matching selected the inner opener instead of the outer opener"))' \
  --eval '(when (eq? (get-text-property 3 '\''face) '\''show-paren-match) (error "backward matching incorrectly highlighted the inner opener"))'

"$root/glemax" --batch \
  --eval "(primitive-load \"$root/init.mon\")" \
  --eval '(setq show-paren-delay 0)' \
  --eval '(set-buffer (get-buffer-create "*show-paren-mismatch-test*"))' \
  --eval '(insert "(]")' \
  --eval '(goto-char 0)' \
  --eval '(run-hooks '\''post-command-hook)' \
  --eval '(unless (eq? (get-text-property 0 '\''face) '\''show-paren-mismatch) (error "mismatched paren was not highlighted"))'

"$root/glemax" --batch \
  --eval "(primitive-load \"$root/init.mon\")" \
  --eval '(setq show-paren-delay 0)' \
  --eval '(set-buffer (get-buffer-create "*show-paren-expression-test*"))' \
  --eval '(insert "(x)")' \
  --eval '(setq show-paren-style '\''expression)' \
  --eval '(goto-char 0)' \
  --eval '(run-hooks '\''post-command-hook)' \
  --eval '(unless (eq? (get-text-property 1 '\''face) '\''show-paren-match-expression) (error "expression style was not highlighted"))'

echo "ok: show paren"

"$root/glemax" --batch \
  --eval "(primitive-load \"$root/init.mon\")" \
  --eval '(setq show-paren-delay 0)' \
  --eval '(set-buffer (get-buffer-create "*show-paren-face-property-test*"))' \
  --eval '(insert "(x)")' \
  --eval '(put-text-property 0 1 '\''face '\''font-lock-string-face)' \
  --eval '(goto-char 0)' \
  --eval '(run-hooks '\''post-command-hook)' \
  --eval '(let ((face (get-text-property 0 '\''face)))
            (unless (and (pair? face)
                         (eq? (car face) '\''show-paren-match)
                         (memq '\''font-lock-string-face face))
              (error "show-paren did not prepend its real face while preserving the original face")))'

"$root/glemax" --batch \
  --eval "(primitive-load \"$root/init.mon\")" \
  --eval '(setq show-paren-delay 0)' \
  --eval '(set-buffer (get-buffer-create "*show-paren-face-lifetime-test*"))' \
  --eval '(insert "() []")' \
  --eval '(put-text-property 0 1 '\''face '\''font-lock-string-face)' \
  --eval '(goto-char 0)' \
  --eval '(run-hooks '\''post-command-hook)' \
  --eval '(goto-char 3)' \
  --eval '(run-hooks '\''post-command-hook)' \
  --eval '(unless (eq? (get-text-property 3 '\''face) '\''show-paren-match) (error "moving Show Paren did not replace the old highlight"))'

"$root/glemax" --batch \
  --eval "(primitive-load \"$root/init.mon\")" \
  --eval '(setq show-paren-delay 0)' \
  --eval '(set-buffer (get-buffer-create "*show-paren-smoothness-test*"))' \
  --eval '(insert "()")' \
  --eval '(goto-char 0)' \
  --eval '(show-paren-function)' \
  --eval '(setq show-paren-delay 60)' \
  --eval '(goto-char 2)' \
  --eval '(run-hooks '\''post-command-hook)' \
  --eval '(unless (eq? (get-text-property 0 '\''face) '\''show-paren-match) (error "show-paren popped the old highlight before becoming idle"))'
