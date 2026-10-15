;;; -*- lexical-binding: t; -*-
:TEST-ID tests.ert.core.test-result-expected
:TEST-CONTEXT emacs.test.lisp.emacs-lisp.ert-tests.ert-test-test-result-expected-p
:TEST-PURPOSE Match ERT results against atomic and composed expected result types.
:TEST-ATOM expected-result-type
:TEST-EXPECT Atomic pass/fail expectations and and/or/not compositions match results.
:TEST-TIER regression
:TEST-CATEGORY ert.core
;;; Adapted from Emacs test/lisp/emacs-lisp/ert-tests.el: ert-test-test-result-expected-p.

(ert-deftest ert-core-test-result-expected-p ()
  (let ((passing (make-ert-test :body (lambda () t))))
    (should (ert-test-result-expected-p passing (ert-run-test passing)))
    (let ((failing (make-ert-test :body (lambda () (ert-fail "failed")))))
      (should-not (ert-test-result-expected-p failing (ert-run-test failing))))
    (let ((expected-failure
           (make-ert-test :body (lambda () (ert-fail "failed"))
                          :expected-result-type :failed)))
      (should (ert-test-result-expected-p expected-failure
                                         (ert-run-test expected-failure)))
      (should-not (ert-test-result-expected-p expected-failure
                                             (ert-run-test passing))))
    (should
     (ert-test-result-expected-p
      passing
      (ert-run-test passing)))
    (let ((composed
           (make-ert-test :body (lambda () t)
                          :expected-result-type '(and :passed (not :failed)))))
      (should (ert-test-result-expected-p composed (ert-run-test composed))))
    (let ((disjunction
           (make-ert-test :body (lambda () t)
                          :expected-result-type '(or (and :passed :failed)
                                                     :passed))))
      (should (ert-test-result-expected-p disjunction
                                         (ert-run-test disjunction))))
    (let ((empty-conjunction
           (make-ert-test :body (lambda () t)
                          :expected-result-type '(and))))
      (should (ert-test-result-expected-p
               empty-conjunction (ert-run-test empty-conjunction))))
    (let ((empty-disjunction
           (make-ert-test :body (lambda () t)
                          :expected-result-type '(or))))
      (should-not (ert-test-result-expected-p
                   empty-disjunction (ert-run-test empty-disjunction))))
    (let ((negated-match
           (make-ert-test :body (lambda () t)
                          :expected-result-type '(not :passed))))
      (should-not (ert-test-result-expected-p
                   negated-match (ert-run-test negated-match))))))
