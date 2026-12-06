;;;; Variant: lock CL and CL-USER *before* loading LISA, then load, re-lock, define and run rules.
(defpackage #:spike (:use #:cl))
(in-package #:spike)
(defparameter *dir* (make-pathname :name nil :type nil :defaults *load-truename*))
(defun check (name ok &optional detail) (format t "[~A] ~A~@[ -- ~A~]~%" (if ok "PASS" "FAIL") name detail) ok)
(sb-ext:lock-package :common-lisp)
(sb-ext:lock-package :cl-user)
(format t "locked before load: ~S~%" (list (sb-ext:package-locked-p :cl) (sb-ext:package-locked-p :cl-user)))
(check "asdf:load-system lisa succeeds with both packages pre-locked"
       (handler-case (progn (asdf:load-system "lisa") t)
         (error (c) (format t "load error: ~A~%" c) nil)))
(format t "after load: cl locked ~S, cl-user locked ~S~%" (sb-ext:package-locked-p :cl) (sb-ext:package-locked-p :cl-user))
(sb-ext:lock-package :common-lisp)
(sb-ext:lock-package :cl-user)
(load (merge-pathnames "rules.lisp" *dir*))
(load (merge-pathnames "lib.lisp" *dir*))
(let ((e (build-engine)) (fx (make-fixture 1000)))
  (load-records e fx) (run-engine e)
  (check "rules run correctly in re-locked image" (equal (finding-keys e) (oracle fx))))
(check "cl and cl-user still locked at exit"
       (and (sb-ext:package-locked-p :cl) (sb-ext:package-locked-p :cl-user)))
(check "naming a new template symbol in cl-user is rejected at read time while locked"
       (handler-case (progn (read-from-string "(lisa:deftemplate cl-user::bad-template () (lisa:slot x))") nil)
         (sb-ext:package-lock-violation () t)))
