#!/bin/sh
set -eu

root=$(CDPATH= cd -- "$(dirname -- "$0")/.." && pwd)

"$root/glemax" --batch \
  --eval "(set-face-attribute 'default nil :shader 42 :shader-on-insert 43 :shader-on-delete 44 :shader-target 'foreground-background :shader-params '(0.25 2.0 -1.0 0.5))" \
  --eval "(unless (= (face-shader 'default) 42) (error \"face shader id was not retained\"))" \
  --eval "(unless (= (face-shader-on-insert 'default) 43) (error \"insert shader hook was not retained\"))" \
  --eval "(unless (= (face-shader-on-delete 'default) 44) (error \"delete shader hook was not retained\"))" \
  --eval "(unless (eq? (face-shader-target 'default) 'foreground-background) (error \"shader target was not retained\"))" \
  --eval "(unless (equal? (face-shader-params 'default) '(0.25 2.0 -1.0 0.5)) (error \"face shader params were not retained\"))" \
  --eval "(deftheme 'shader-contract \"face shader test\")" \
  --eval "(custom-theme-set-faces 'shader-contract '(default ((t (:shader 7 :shader-on-insert 8 :shader-on-delete 9 :shader-target foreground-background :shader-params (0.1 0.2 0.3 0.4))))))" \
  --eval "(load-theme 'shader-contract)" \
  --eval "(unless (= (face-shader 'default) 7) (error \"theme shader was not applied\"))" \
  --eval "(unless (= (face-shader-on-insert 'default) 8) (error \"theme insert shader was not applied\"))" \
  --eval "(unless (= (face-shader-on-delete 'default) 9) (error \"theme delete shader was not applied\"))" \
  --eval "(make-face 'shader-test)" \
  --eval "(set-face-attribute 'shader-test nil :shader 11 :shader-on-insert 12 :shader-on-delete 13 :shader-target 'foreground :shader-params '(0.4 0.5 0.6 0.7))" \
  --eval "(insert \"abc\")" \
  --eval "(put-text-property 0 3 'face 'shader-test)" \
  --eval "(unless (eq? (get-text-property 1 'face) 'shader-test) (error \"custom shader face was not applied to text\"))" \
  --eval "(make-face 'shader-background-test)" \
  --eval "(set-face-attribute 'shader-background-test nil :shader 14 :shader-target 'background)" \
  --eval "(unless (eq? (face-shader-target 'shader-background-test) 'background) (error \"background-only shader target was not retained\"))" \
  --eval "(goto-char 2) (insert \"X\") (delete-char 1)"

echo "ok: face shader API"
