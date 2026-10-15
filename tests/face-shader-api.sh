#!/bin/sh
set -eu

root=$(CDPATH= cd -- "$(dirname -- "$0")/.." && pwd)

"$root/glemax" --batch \
  --eval "(set-face-attribute 'default nil :shader 42 :shader-on-insert 43 :shader-on-delete 44 :shader-target 'foreground-background :shader-params '(0.25 2.0 -1.0 0.5))" \
  --eval "(if (= (face-shader 'default) 42) True (error \"face shader id was not retained\"))" \
  --eval "(if (= (face-shader-on-insert 'default) 43) True (error \"insert shader hook was not retained\"))" \
  --eval "(if (= (face-shader-on-delete 'default) 44) True (error \"delete shader hook was not retained\"))" \
  --eval "(if (eq? (face-shader-target 'default) 'foreground-background) True (error \"shader target was not retained\"))" \
  --eval "(if (equal? (face-shader-params 'default) '(0.25 2.0 -1.0 0.5)) True (error \"face shader params were not retained\"))" \
  --eval "(if (= (face-shader-id 'prism_flow) 1) True (error \"prism_flow did not resolve to its shader\"))" \
  --eval "(if (= (face-shader-id 'warning_bloom) 2) True (error \"warning_bloom did not resolve to its shader\"))" \
  --eval "(if (= (face-shader-id 'ember_dissolve) 3) True (error \"ember_dissolve did not resolve to its shader\"))" \
  --eval "(if (= (face-shader-id 'soft_bloom) 4) True (error \"soft_bloom did not resolve to its shader\"))" \
  --eval "(if (= (face-shader-id 'glass_proximity) 5) True (error \"glass_proximity did not resolve to its shader\"))" \
  --eval "(deftheme 'shader-contract \"face shader test\")" \
  --eval "(custom-theme-set-faces 'shader-contract '((default ((True (:shader soft_bloom :shader-on-insert 8 :shader-on-delete 9 :shader-target foreground-background :shader-params (0.1 0.2 0.3 0.4)))))))" \
  --eval "(load-theme 'shader-contract)" \
  --eval "(if (= (face-shader 'default) 4) True (error \"theme shader name was not resolved\"))" \
  --eval "(if (= (face-shader-on-insert 'default) 8) True (error \"theme insert shader was not applied\"))" \
  --eval "(if (= (face-shader-on-delete 'default) 9) True (error \"theme delete shader was not applied\"))" \
  --eval "(make-face 'shader-test)" \
  --eval "(set-face-attribute 'shader-test nil :shader 11 :shader-on-insert 12 :shader-on-delete 13 :shader-target 'foreground :shader-params '(0.4 0.5 0.6 0.7))" \
  --eval "(insert \"abc\")" \
  --eval "(put-text-property 0 3 'face 'shader-test)" \
  --eval "(if (eq? (get-text-property 1 'face) 'shader-test) True (error \"custom shader face was not applied to text\"))" \
  --eval "(make-face 'shader-inherited-parent)" \
  --eval "(set-face-attribute 'shader-inherited-parent nil :shader 'glass_proximity :shader-on-insert 'soft_bloom :shader-on-delete 'ember_dissolve :shader-target 'background :shader-params '(96 0.75 0.0 0.0))" \
  --eval "(make-face 'shader-inherited-child)" \
  --eval "(set-face-attribute 'shader-inherited-child nil :inherit 'shader-inherited-parent)" \
  --eval "(if (= (face-shader 'shader-inherited-child) 5) True (error \"inherited shader face was not resolved\"))" \
  --eval "(if (= (face-shader-on-insert 'shader-inherited-child) 4) True (error \"inherited insertion shader was not resolved\"))" \
  --eval "(if (= (face-shader-on-delete 'shader-inherited-child) 3) True (error \"inherited deletion shader was not resolved\"))" \
  --eval "(if (eq? (face-shader-target 'shader-inherited-child) 'background) True (error \"inherited shader target was not resolved\"))" \
  --eval "(if (equal? (face-shader-params 'shader-inherited-child) '(96.0 0.75 0.0 0.0)) True (error \"inherited shader parameters were not resolved\"))" \
  --eval "(set-face-attribute 'shader-inherited-child nil :shader-on-insert nil :shader-target 'foreground)" \
  --eval "(if (= (face-shader-on-insert 'shader-inherited-child) 0) True (error \"explicitly disabled inherited insertion shader was not respected\"))" \
  --eval "(if (eq? (face-shader-target 'shader-inherited-child) 'foreground) True (error \"child shader target override was not respected\"))" \
  --eval "(if (= (face-shader-on-delete 'shader-inherited-child) 3) True (error \"independent inherited deletion shader was lost during override\"))" \
  --eval "(make-face 'shader-bloom-test)" \
  --eval "(set-face-attribute 'shader-bloom-test nil :shader 'soft_bloom :shader-params '(0.5 0.7 1.0 0.8))" \
  --eval "(if (= (face-shader 'shader-bloom-test) 4) True (error \"soft bloom face was not selected\"))" \
  --eval "(make-face 'shader-background-test)" \
  --eval "(set-face-attribute 'shader-background-test nil :shader 14 :shader-target 'background)" \
  --eval "(if (eq? (face-shader-target 'shader-background-test) 'background) True (error \"background-only shader target was not retained\"))" \
  --eval "(goto-char 2)" \
  --eval "(insert \"X\")" \
  --eval "(delete-char 1)"

echo "ok: face shader API"
