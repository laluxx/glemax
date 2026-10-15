#!/bin/sh
set -eu

root=$(CDPATH= cd -- "$(dirname -- "$0")/.." && pwd)

"$root/glemax" --batch \
  --eval "(primitive-load \"$root/init.mon\")" \
  --eval "(define scale-a (get-buffer-create \"*scale-a*\"))" \
  --eval "(define scale-b (get-buffer-create \"*scale-b*\"))" \
  --eval "(define wheel-messages-buffer (get-buffer \"*Messages*\"))" \
  --eval "(define wheel-messages-size (buffer-size wheel-messages-buffer))" \
  --eval "(set-buffer scale-a)" \
  --eval "(mouse-wheel-text-scale 1)" \
  --eval "(unless (equal? (current-message) \"\") (error \"mouse-wheel zoom should not replace the minibuffer message with transient help\"))" \
  --eval "(unless (= wheel-messages-size (buffer-size wheel-messages-buffer)) (error \"mouse-wheel zoom should not append transient help to *Messages*\"))" \
  --eval "(unless (= (buffer-local-value 'text-scale-wheel-amount scale-a) 1) (error \"wheel scaling did not stay on buffer A\"))" \
  --eval "(unless (= (buffer-local-value 'text-scale-wheel-amount scale-b) 0) (error \"wheel scaling leaked into buffer B\"))" \
  --eval "(mouse-wheel-global-text-scale 1)" \
  --eval "(unless (equal? (current-message) \"\") (error \"global mouse-wheel zoom should not replace the minibuffer message with transient help\"))" \
  --eval "(unless (= global-text-scale-mode-amount 1) (error \"global wheel scaling did not update the global amount\"))" \
  --eval "(set-buffer scale-b)" \
  --eval "(unless (= (buffer-local-value 'text-scale-wheel-amount (current-buffer)) 0) (error \"buffer B inherited buffer A wheel scaling\"))" \
  --eval "(unless (= global-text-scale-mode-amount 1) (error \"global wheel scaling was not visible from buffer B\"))" \
  --eval "(setq last-command-event \"C-+\")" \
  --eval "(text-scale-adjust 1)" \
  --eval "(mouse-wheel-text-scale 1)" \
  --eval "(unless (and (= (buffer-local-value 'text-scale-mode-amount (current-buffer)) 1) (= (buffer-local-value 'text-scale-wheel-amount (current-buffer)) 1)) (error \"Ctrl-wheel did not update zoom independently while the text-scale transient map was active\"))" \
  --eval "(text-scale-set 0)" \
  --eval "(unless (and (= (buffer-local-value 'text-scale-mode-amount (current-buffer)) 0) (= (buffer-local-value 'text-scale-wheel-amount (current-buffer)) 0)) (error \"reset did not clear both scale inputs\"))" \
  --eval "(mouse-wheel-text-scale -1)" \
  --eval "(unless (= (buffer-local-value 'text-scale-wheel-amount (current-buffer)) -1) (error \"negative Ctrl-wheel scaling did not reduce the buffer zoom\"))" \
  --eval "(text-scale-set 100)" \
  --eval "(unless (= (buffer-local-value 'text-scale-mode-amount (current-buffer)) 8) (error \"text-scale-set exceeded the configured maximum\"))"

echo "ok: scoped and global text scaling"
