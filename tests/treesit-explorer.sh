#!/bin/sh
set -eu

root=$(CDPATH= cd -- "$(dirname -- "$0")/.." && pwd)

"$root/glemax" --batch \
  --eval "(primitive-load \"$root/init.mon\")" \
  --eval '(unless (treesit-language-available? '\''c) (error "C Tree-sitter grammar is unavailable"))' \
  --eval '(set-buffer (get-buffer-create "*treesit-source-test*"))' \
  --eval '(insert "int main(void) { return 0; }\n")' \
  --eval '(unless (treesit-parser-create '\''c) (error "could not create C parser"))' \
  --eval '(let ((dump (treesit-debug-tree-string)))
            (unless (and dump (string-contains dump "translation_unit"))
              (error "Tree-sitter string dump is missing the root node")))' \
  --eval '(treesit-debug-tree)' \
  --eval '(unless (eq? (buffer-local-value '\''major-mode (current-buffer))
                       '\''treesit-explorer-mode)
            (error "Tree-sitter Explorer did not enter its derived mode"))' \
  --eval '(unless (string-contains (buffer-substring 0 (buffer-size)) "RET/e: visit or edit node")
            (error "Tree-sitter Explorer controls are missing"))' \
  --eval '(goto-char 0)' \
  --eval '(next-line 3)' \
  --eval '(unless (= (get-text-property (point) '\''face)
                    (face-id-from-name "treesit-explorer-node"))
            (error "Tree-sitter Explorer node face was not applied"))'

echo "ok: treesit explorer"
