(defpackage #:cartulary.tests
  (:use #:cl)
  (:export #:run-suite))

(in-package #:cartulary.tests)

(fiveam:def-suite cartulary)
(fiveam:def-suite contract :in cartulary)
(fiveam:in-suite contract)

#+sbcl
(fiveam:test lisp-packages-locked-after-load
  (fiveam:is (sb-ext:package-locked-p :common-lisp))
  (fiveam:is (sb-ext:package-locked-p :cl-user)))

(defun run-suite (name)
  "Run a registered Cartulary FiveAM suite and return true if it passes."
  (let ((suite (find-symbol (string-upcase name) :cartulary.tests)))
    (unless (and suite (fiveam:get-test suite))
      (error "Unknown Cartulary test suite ~S." name))
    (fiveam:run! suite)))
