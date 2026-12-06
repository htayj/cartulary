(in-package #:cartulary.seeders)

(defparameter +usage+
  "Usage: seed-anchors.sh SOURCE [options] [--out FILE]
  herdr-core [--schema-out FILE]             Read hc schema --json
  common-term [--repo DIR] [--revision REV]  Inspect ~/projects/lispterm at HEAD
  texinfo FILE...                            Read StumpWM .texi or .texi.in
  info FILE... [--subtree NODE]...           Read GNU Elisp Info, optionally gzip/split
  clim-spec FILE... [--repo DIR --system SYSTEM --package PACKAGE --revision REV]
Output is a seed_source_anchors request. The default destination is stdout.")

(defun main (args)
  (when (member (first args) '("-h" "--help") :test #'equal)
    (write-line +usage+) (return-from main))
  (let* ((source (pop args))
         (options (make-hash-table :test 'equal))
         (files nil) (roots nil)
         (allowed (cdr (assoc source '(("herdr-core" "--schema-out")
                                       ("common-term" "--repo" "--revision")
                                       ("texinfo") ("info" "--subtree")
                                       ("clim-spec" "--repo" "--system" "--package" "--revision"))
                              :test #'equal))))
    (loop while args for arg = (pop args) do
      (cond ((equal arg "--") (setf files (nconc (reverse args) files) args nil))
            ((uiop:string-prefix-p "-" arg)
             (unless (or (equal arg "--out") (member arg allowed :test #'equal))
               (error "Unknown ~A option ~A.~%~A" source arg +usage+))
             (unless args (error "~A requires a value." arg))
             (if (equal arg "--subtree") (push (pop args) roots)
                 (setf (gethash arg options) (pop args))))
            (t (push arg files))))
    (setf files (nreverse files))
    (flet ((opt (name &optional default) (gethash name options default)))
      (when (and files (member source '("herdr-core" "common-term") :test #'equal))
        (error "~A does not take manual files." source))
      (multiple-value-bind (cluster rows)
          (cond ((equal source "herdr-core")
                 (multiple-value-bind (anchors digest raw) (herdr-core-anchors)
                   (declare (ignore digest))
                   (when (opt "--schema-out")
                     (with-open-file (out (opt "--schema-out") :direction :output :if-exists :supersede
                                                              :external-format :utf-8)
                       (write-string raw out)))
                   (values "source/herdr-core" anchors)))
                ((equal source "common-term")
                 (values "source/common-term"
                         (asdf-anchors (opt "--repo" (merge-pathnames "projects/lispterm/" (user-homedir-pathname)))
                                       :revision (opt "--revision" "HEAD"))))
                ((equal source "texinfo") (values "source/stumpwm" (mapcan #'texinfo-anchors files)))
                ((equal source "info")
                 (values "source/gnu-emacs" (info-anchors files :roots (or roots +elisp-subtrees+))))
                ((equal source "clim-spec")
                 (values "source/clim-2" (clim-spec-anchors files :repository (opt "--repo")
                                          :system (opt "--system" "clim") :package (opt "--package" "CLIM")
                                          :revision (opt "--revision" "HEAD"))))
                (t (error "~A" +usage+)))
        (let ((json (json-string (anchor-document cluster rows))))
          (if (opt "--out")
              (with-open-file (out (opt "--out") :direction :output :if-exists :supersede :external-format :utf-8)
                (write-line json out))
              (write-line json)))))))
