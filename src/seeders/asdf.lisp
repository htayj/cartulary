(in-package #:cartulary.seeders)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (require :sb-introspect))

(defun dependency-name (dependency)
  (etypecase dependency
    (string dependency)
    (symbol (string-downcase dependency))
    (cons (case (first dependency)
            (:version (dependency-name (second dependency)))
            (:feature (when (uiop:featurep (second dependency))
                        (dependency-name (third dependency))))))))

(defun project-systems (root system-name)
  ;; Include declarations for optional entry points, but load only the selected
  ;; runtime. Follow project dependencies into subsidiary ASDs and keep vendored
  ;; third-party symbol tables out of the source catalog.
  (let ((definitions (uiop:directory-files root "*.asd"))
        (vendor (merge-pathnames "vendor/" root))
        (systems nil))
    (dolist (file definitions) (asdf:load-asd file))
    (asdf:load-system system-name :verbose nil)
    (labels ((visit (system)
               (let ((path (and system (asdf:system-source-file system))))
                 (when (and path (uiop:subpathp path root) (not (uiop:subpathp path vendor))
                            (not (member system systems)))
                   (push system systems)
                   (dolist (spec (asdf:system-depends-on system))
                     (let ((name (dependency-name spec)))
                       (when name (visit (asdf:find-system name nil)))))))))
      (dolist (name (asdf:registered-systems))
        (let ((system (asdf:registered-system name)))
          (when (member (asdf:system-source-file system) definitions :test #'equal)
            (visit system)))))
    systems))

(defun component-files (component)
  (typecase component
    (asdf:parent-component (mapcan #'component-files (asdf:component-children component)))
    (asdf:source-file (list (asdf:component-pathname component)))))

(defun git-locator (revision root path &optional line)
  (format nil "git:~A:~A~@[#L~D~]" revision (enough-namestring path root) line))

(defun asdf-definition-line (name path)
  (let ((pattern (format nil "(?i)^\\s*\\((?:asdf:)?defsystem\\s+\"~A\""
                         (cl-ppcre:quote-meta-chars name))))
    (with-open-file (in path :external-format :utf-8)
      (loop for text = (read-line in nil) for line from 1 while text
            when (cl-ppcre:scan pattern text) return line))))

(defun owned-definition (name types files)
  (loop for type in types
        thereis (find-if (lambda (source)
                           (gethash (sb-introspect:definition-source-pathname source) files))
                         (sb-introspect:find-definition-sources-by-name name type))))

(defun definition-locator (source root revision)
  (let ((path (sb-introspect:definition-source-pathname source))
        (offset (sb-introspect:definition-source-character-offset source)))
    (git-locator revision root path
                 (when offset
                   (with-open-file (in path :external-format :utf-8)
                     ;; SBCL records the reader position before inter-form whitespace.
                     (1+ (loop for i from 0 for ch = (read-char in nil)
                               while (and ch (or (< i offset) (member ch '(#\Space #\Tab #\Newline #\Return))))
                               count (char= ch #\Newline))))))))

(defun package-anchors (package declaration files root revision clim-p)
  (let ((rows nil))
    (do-external-symbols (symbol package rows)
      (let* ((class (find-class symbol nil))
             (generic (and (fboundp symbol) (typep (fdefinition symbol) 'generic-function)))
             (types (if clim-p '(:class :generic-function)
                        '(:function :generic-function :macro :class :structure :variable :constant :type)))
             (name (format nil "~A:~A" (package-name package) (symbol-name symbol))))
        (when (or (not clim-p) class generic)
          (push (anchor (format nil "export:~A" name) :package-symbol
                        (definition-locator (or (owned-definition symbol types files) declaration) root revision)
                        (if clim-p (format nil "~A ~A" (if class "Class" "Generic function") name) name))
                rows))))))

(defun inspect-asdf-project (root revision system-name clim-package)
  "Child only. Inspect ASDF metadata for every sibling system, then load the scoped runtime."
  (let ((bootstrap (merge-pathnames "scripts/bootstrap.lisp" root))
        (files (make-hash-table :test 'equal))
        (rows nil))
    (pushnew root asdf:*central-registry* :test #'equal)
    (when (probe-file bootstrap) (load bootstrap))
    (dolist (system (project-systems root system-name))
      (let* ((name (asdf:component-name system))
             (path (asdf:system-source-file system))
             (dependencies (asdf:system-depends-on system)))
        (push (anchor (format nil "asdf:~A" name) :source-file
                      (git-locator revision root path (asdf-definition-line name path))
                      (format nil "~A~@[ depends on ~{~A~^, ~}~]" name dependencies)) rows)
        (dolist (path (component-files system))
          (unless (gethash path files)
            (setf (gethash path files) t)
            (let ((name (enough-namestring path root)))
              (push (anchor (format nil "file:~A" name) :source-file
                            (git-locator revision root path) name) rows))))))
    (when clim-package (setf rows nil))
    (dolist (package (if clim-package (list (or (find-package clim-package)
                                                (error "Missing package ~A" clim-package)))
                         (list-all-packages)))
      (let ((decl (owned-definition (package-name package) '(:package) files)))
        (when (and clim-package (null decl))
          (error "Package ~A has no declaration in ~A's project components." clim-package system-name))
        (when decl
          (setf rows (nconc (package-anchors package decl files root revision clim-package) rows)))))
    rows))

(defun asdf-child-main ()
  (destructuring-bind (root revision system-name result &optional package) (uiop:command-line-arguments)
    (let ((rows (inspect-asdf-project (uiop:ensure-directory-pathname root) revision system-name package)))
      (with-open-file (out result :direction :output :if-exists :supersede :external-format :utf-8)
        (write-json (coerce rows 'vector) out)))))

(defun asdf-anchors (repository &key (system "common-term") (revision "HEAD") clim-package)
  "Resolve REVISION once. Load only that tree, in a fresh SBCL, so dirty files,
target packages, and target ASDF definitions cannot perturb the gateway."
  (let* ((repo (truename (uiop:ensure-directory-pathname repository)))
         (sha (trim-text (command-text (list "git" "rev-parse" "--verify" "--end-of-options"
                                            (concatenate 'string revision "^{commit}")) :directory repo)))
         (temp (uiop:ensure-directory-pathname (trim-text (command-text '("mktemp" "-d")))))
         (root (merge-pathnames "source/" temp))
         (archive (namestring (merge-pathnames "source.tar" temp)))
         (result (merge-pathnames "anchors.json" temp)))
    (unwind-protect
         (progn
           (ensure-directories-exist root)
           (command-text (list "git" "archive" "--format=tar" "-o" archive sha) :directory repo)
           (command-text (list "tar" "-xf" archive "-C" (namestring root)))
           (uiop:run-program
            (append (list "env" (format nil "XDG_CACHE_HOME=~A" (merge-pathnames "cache/" temp))
                          (namestring (asdf:system-relative-pathname "cartulary" "scripts/sbcl"))
                          "--non-interactive" "--eval" "(setf *compile-verbose* nil *load-verbose* nil)"
                          "--eval" "(asdf:load-system \"cartulary/seeders\" :verbose nil)"
                          "--eval" "(cartulary.seeders::asdf-child-main)" "--end-toplevel-options"
                          (namestring root) sha system (namestring result))
                    (when clim-package (list clim-package)))
            :directory root :output *error-output* :error-output *error-output*)
           (coerce (parse-json (uiop:read-file-string result :external-format :utf-8)) 'list))
      (uiop:delete-directory-tree temp :validate t))))
