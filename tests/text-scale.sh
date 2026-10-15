#!/bin/sh
set -eu

root=$(CDPATH= cd -- "$(dirname -- "$0")/.." && pwd)

"$root/glemax" --batch \
  --eval "(primitive-load \"$root/init.mon\")" \
  --eval "(set-buffer (get-buffer-create \"*text-scale-test*\"))" \
  --eval "(text-scale-adjust 1)" \
  --eval "(unless (= (buffer-local-value 'text-scale-mode-amount (current-buffer)) 1) (error \"text-scale-adjust did not increase the local amount\"))" \
  --eval "(setq last-command-event \"C--\")" \
  --eval "(text-scale-adjust 1)" \
  --eval "(unless (= (buffer-local-value 'text-scale-mode-amount (current-buffer)) 0) (error \"negative text-scale-adjust did not decrease the local amount\"))" \
  --eval "(text-scale-adjust 2)" \
  --eval "(setq last-command-event \"C-0\")" \
  --eval "(text-scale-adjust-reset)" \
  --eval "(unless (= (buffer-local-value 'text-scale-mode-amount (current-buffer)) 0) (error \"text-scale-adjust-reset did not reset the local amount\"))" \
  --eval "(setq-impl 'text-scale-wheel-amount 2)" \
  --eval "(text-scale-set 3)" \
  --eval "(unless (= (buffer-local-value 'text-scale-mode-amount (current-buffer)) 3) (error \"text-scale-set did not set the local amount\"))" \
  --eval "(text-scale-increase 1)" \
  --eval "(unless (= (buffer-local-value 'text-scale-mode-amount (current-buffer)) 4) (error \"text-scale-increase did not add steps\"))" \
  --eval "(text-scale-decrease 2)" \
  --eval "(unless (= (buffer-local-value 'text-scale-mode-amount (current-buffer)) 2) (error \"text-scale-decrease did not subtract steps\"))" \
  --eval "(text-scale-set 0)" \
  --eval "(unless (and (= (buffer-local-value 'text-scale-mode-amount (current-buffer)) 0) (= (buffer-local-value 'text-scale-wheel-amount (current-buffer)) 0)) (error \"text-scale-set 0 did not clear effective zoom\"))"

echo "ok: text scaling"
