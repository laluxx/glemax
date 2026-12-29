;;; A line begins after the prompt in it: the same in Emacs.  -*- lexical-binding: t -*-

(require 'ert)

(ert-deftest fields-line-beginning ()
  (with-temp-buffer
    (insert (propertize "Find file: " 'field t 'rear-nonsticky t) "~/abc")
    (let ((start (+ (point-min) 11)))
      (should (= (line-beginning-position) start))
      (should (= (pos-bol) (point-min)))
      (move-beginning-of-line 1)
      (should (= (point) start))
      (should (= (line-beginning-position) start)) ; At the edge, too
      (goto-char (+ (point-min) 4))                ; In the prompt itself
      (should (= (line-beginning-position) (point-min)))
      (goto-char (point-max))
      (insert "\nnext line")
      (should (= (line-beginning-position) (pos-bol))))))

(ert-run-tests-batch-and-exit)
