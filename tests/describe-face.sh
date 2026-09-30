#!/bin/sh
set -eu

root=$(CDPATH= cd -- "$(dirname -- "$0")/.." && pwd)

printf 'default\n' | "$root/glemax" --batch \
  --eval "(unless (memq 'default (face-names)) (error \"face-names omitted default\"))" \
  --eval "(describe-face)" \
  --eval "(set-buffer \"*Face*\")" \
  --eval "(unless (= (get-text-property 23 'face) 0) (error \"describe-face sample did not carry the selected face\"))"

echo "ok: describe-face"

"$root/glemax" --batch \
  --eval "(primitive-load \"$root/init.scm\")" \
  --eval "(unless (= (face-shader-on-delete 'default) 0) (error \"default deletion shader was not disabled\"))" \
  --eval "(unless (= (face-shader 'glemax-shader-wave) 1) (error \"wave example face was not defined\"))" \
  --eval "(unless (= (face-shader 'glemax-shader-insert) 2) (error \"insert example preview shader was not defined\"))" \
  --eval "(unless (= (face-shader-on-insert 'glemax-shader-insert) 2) (error \"insert example face was not defined\"))" \
  --eval "(unless (= (face-shader 'glemax-shader-delete) 3) (error \"delete example preview shader was not defined\"))" \
  --eval "(unless (= (face-shader-on-delete 'glemax-shader-delete) 3) (error \"delete example face was not defined\"))"
