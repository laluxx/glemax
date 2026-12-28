#!/bin/sh
set -eu

root=$(CDPATH= cd -- "$(dirname -- "$0")/.." && pwd)

search_output=$("$root/glemax" --batch \
  --eval '(primitive-load "init.mon")' \
  --eval '(insert "alpha beta alpha")' \
  --eval '(keychord-process-key "C-s")' \
  --eval '(setq isearch-string "alpha")' \
  --eval '(isearch-update)' 2>&1)
if printf '%s\n' "$search_output" | grep -q 'variable set failed\|same-space value'; then
    printf '%s\n' "$search_output" >&2
    exit 1
fi

dired_output=$("$root/glemax" --batch \
  --eval '(primitive-load "init.mon")' \
  --eval '(unless (and (string=? (string-join (list) "/") "")
                       (string=? (string-join (list "one") "/") "one")
                       (string=? (string-join
                                  (list "first" "second" "third") "/")
                                 "first/second/third")
                       (string=? (Info--encode-info-node "First Node")
                                 "First-Node")
                       (string=? (Info--expand-search-whitespace
                                  "first second")
                                 "first\\s-+second"))
            (error "string-join must preserve input order"))' \
  --eval '(dired ".")' \
  --eval '(unless (> (buffer-size) 0) (error "dired produced an empty listing"))' \
  --eval '(unless (String? (buffer-local-value '\''dired-directory (current-buffer)))
            (error "dired-directory was not set"))' 2>&1)
printf '%s\n' "$dired_output" | grep -q '^'

"$root/glemax" --batch \
  --eval '(unless (procedure? read-file-name) (error "read-file-name is unavailable"))' \
  --eval '(unless (commandp '\''find-file) (error "find-file is not interactive"))'

"$root/glemax" --batch \
  --eval '(primitive-load "init.mon")' \
  --eval "(find-file \"$root/README.md\")" \
  --eval '(define dired-quit-test-origin (current-buffer))' \
  --eval '(dired-jump)' \
  --eval '(define dired-quit-test-listing (current-buffer))' \
  --eval '(unless (eq? (buffer-local-value '\''major-mode (current-buffer))
                       '\''dired-mode)
            (error "dired-jump did not enter Dired"))' \
  --eval '(call-interactively (keymap-binding-command dired-mode-map "q"))' \
  --eval '(unless (eq? (current-buffer) dired-quit-test-origin)
            (error "Dired q did not restore the previously visited file buffer"))' \
  --eval '(unless (buffer-live-p dired-quit-test-listing)
            (error "Dired q killed the reusable Dired listing"))'

tmp=$(mktemp -d)
trap 'rm -rf "$tmp"' EXIT HUP INT TERM
mkdir -p "$tmp/source/destination"
printf 'quoted filename payload\n' >"$tmp/source/file with spaces"
printf 'apostrophe payload\n' >"$tmp/source/quote' name"
printf 'move payload\n' >"$tmp/source/move me"
printf 'delete payload\n' >"$tmp/source/delete me"
mkdir "$tmp/source/child"
printf 'nested payload\n' >"$tmp/source/child/nested-file"
"$root/glemax" --batch \
  --eval '(primitive-load "init.mon")' \
  --eval "(dired \"$tmp/source\")" \
  --eval '(let* ([dir (buffer-local-value '\''dired-directory (current-buffer))]
                 [source (string-append dir "file with spaces")]
                 [target (string-append dir "destination/file with spaces")]
                 [apostrophe-source (string-append dir "quote'\'' name")]
                 [apostrophe-target
                  (string-append dir "destination/quote'\'' name")])
            (unless (dired-goto-file source)
              (error "Dired could not navigate to a quoted filename"))
            (dired-mark)
            (unless (member source (dired--all-marked-files))
              (error "Dired did not retain the marked file"))
            (dired-revert)
            (unless (member source (dired--all-marked-files))
              (error "Dired refresh did not preserve the marked file"))
            (dired--run-command
             (string-append "cp -- "
                            (dired--shell-quote apostrophe-source)
                            " "
                            (dired--shell-quote apostrophe-target)))
            (unless (file-exists? apostrophe-target)
              (error "Dired shell quoting failed for an apostrophe filename"))
            (let ([failures
                   (dired--run-file-command
                    "copy" (list source)
                    (string-append dir "destination") f)])
              (unless (nil? failures)
                (write (list dir source failures))
                (error "Dired copy helper reported a failure")))
            (unless (file-exists? target)
              (error "Dired copy operation missed its destination"))
            (let* ([move-source (string-append dir "move me")]
                   [move-target (string-append dir "destination/moved")]
                   [failures
                    (dired--run-file-command
                     "move" (list move-source) move-target f)])
              (unless (nil? failures)
                (write (list dir move-source move-target failures))
                (error "Dired rename helper reported a failure")))
            (unless (file-exists? (string-append dir "destination/moved"))
              (error "Dired rename did not create the destination"))
            (unless (not (file-exists? (string-append dir "move me")))
              (error "Dired rename left its source behind"))
            (let* ([delete-path (string-append dir "delete me")]
                   [failures
                    (dired--run-file-command "delete" (list delete-path) f f)])
              (unless (nil? failures)
                (write (list dir delete-path failures))
                (error "Dired delete helper reported a failure")))
            (unless (not (file-exists? (string-append dir "delete me")))
              (error "Dired delete did not remove its target"))
            (unless (dired-goto-file (string-append dir "child"))
              (error "Dired could not locate a directory entry"))
            (dired-maybe-insert-subdir)
            (unless (dired-goto-file (string-append dir "child/nested-file"))
              (error "inserted Dired subdirectory lost its path context"))
            (let* ([listing (buffer-substring 0 (buffer-size))]
                   [detail-position (+ (line-beginning-position) 1)])
              (call-interactively (keymap-binding-command dired-mode-map "("))
              (unless (buffer-local-value '\''dired-hide-details-mode--enabled
                                          (current-buffer))
                (error "Dired hide-details mode did not enable"))
              (unless (string=? listing (buffer-substring 0 (buffer-size)))
                (error "Dired hide-details mode discarded listing text"))
              (unless (eq? (get-text-property detail-position '\''invisible)
                           '\''dired-hide-details)
                (error "Dired detail fields were not marked invisible"))
              (call-interactively (keymap-binding-command dired-mode-map "("))
              (when (buffer-local-value '\''dired-hide-details-mode--enabled
                                        (current-buffer))
                (error "Dired hide-details mode did not restore details"))
              (unless (string=? listing (buffer-substring 0 (buffer-size)))
                (error "Dired detail toggle changed listing text"))
              (when (get-text-property detail-position '\''invisible)
                (error "Dired detail fields stayed invisible after toggling off")))
            (unless (dired-goto-file (string-append dir "child/nested-file"))
              (error "Dired details toggle discarded an inserted subdirectory"))
            (unless (commandp (keymap-binding-command dired-mode-map "!"))
              (error "Dired ! shell-command binding is missing"))
            (unless (commandp (keymap-binding-command dired-mode-map "("))
              (error "Dired ( hide-details binding is missing"))
            (unless (commandp (keymap-binding-command dired-mode-map "x"))
              (error "Dired x flagged-delete binding is missing")))' 
echo "ok: file, isearch, and reversible Dired detail visibility"
