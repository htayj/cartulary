(defpackage #:cartulary.engine
  (:use #:cl #:cartulary.core))

(defpackage #:cartulary.rules
  (:use #:lisa-lisp)
  (:shadowing-import-from #:lisa #:assert))

(in-package #:cartulary.engine)

;; Lisa unlocks these packages while its ASDF definition loads.
#+sbcl
(eval-when (:compile-toplevel :load-toplevel :execute)
  (sb-ext:lock-package :common-lisp)
  (sb-ext:lock-package :cl-user))
