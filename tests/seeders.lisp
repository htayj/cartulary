(in-package #:cartulary.tests)

(fiveam:def-suite seeders :in cartulary)
(fiveam:in-suite seeders)

(defun seeder-cli (&rest args)
  (uiop:run-program (cons (namestring (asdf:system-relative-pathname "cartulary" "scripts/seed-anchors.sh"))
                          (mapcar #'princ-to-string args))
                    :output :string :error-output *error-output* :external-format :utf-8))

(defun anchor-keys (rows) (map 'list (lambda (a) (gethash "anchor_key" a)) rows))

(defun anchor-named (name rows)
  (find name rows :test #'equal :key (lambda (a) (gethash "anchor_key" a))))

(defun fixture-file (root path text)
  (let ((path (merge-pathnames path root)))
    (ensure-directories-exist path)
    (with-open-file (out path :direction :output :if-exists :supersede :external-format :utf-8)
      (write-string text out))
    path))

(defmacro with-seeder-directory ((root) &body body)
  `(let ((,root (uiop:ensure-directory-pathname
                 (uiop:run-program '("mktemp" "-d") :output '(:string :stripped t)))))
     (unwind-protect (progn ,@body)
       (uiop:delete-directory-tree ,root :validate t))))

(fiveam:test herdr-schema-evidence-and-deterministic-cli
  (with-seeder-directory (dir)
    (let* ((schema-file (merge-pathnames "openrpc.json" dir))
           (out (merge-pathnames "input.json" dir))
           (first (seeder-cli "herdr-core" "--schema-out" schema-file))
           (stdout (seeder-cli "herdr-core" "--out" out))
           (second (uiop:read-file-string out :external-format :utf-8))
           (doc (parse-json first))
           (rows (gethash "anchors" doc))
           (keys (anchor-keys rows))
           (raw (uiop:read-file-string schema-file :external-format :utf-8))
           (schema (parse-json raw)))
      (fiveam:is (equal "" stdout))
      (fiveam:is (equal first second))
      (fiveam:is (equal "source/herdr-core" (gethash "cluster" doc)))
      (fiveam:is (null (instance-errors doc (gw::tool-input-schema (tool "seed_source_anchors") :catalog))))
      (fiveam:is (equal keys (sort (copy-list keys) #'string<)))
      (fiveam:is (equal 75 (length (remove-duplicates keys :test #'equal))))
      (fiveam:is (= 36 (count-if (lambda (k) (uiop:string-prefix-p "rpc:" k)) keys)))
      (fiveam:is (= 39 (count-if (lambda (k) (uiop:string-prefix-p "schema:" k)) keys)))
      (fiveam:is (every (lambda (row)
                          (and (equal '("anchor_key" "kind" "locator" "title")
                                      (sort (alexandria:hash-table-keys row) #'string<))
                               (equal "cli-schema" (gethash "kind" row)))) rows))
      (fiveam:is (equal "52f03b8cf1021043b9a962b3fb891dfc06b1806754ff49ef81d4ef62afdbe6bb"
                        (nth-value 1 (cartulary.seeders:herdr-core-anchors raw))))
      (loop for method across (gethash "methods" schema) for i from 0
            for row = (anchor-named (format nil "rpc:~A" (gethash "name" method)) rows)
            do (fiveam:is (equal (format nil "hc-schema:0.1.22#/methods/~D" i) (gethash "locator" row))))
      (loop for name being the hash-keys of (gethash "schemas" (gethash "components" schema))
            for row = (anchor-named (format nil "schema:~A" name) rows)
            do (fiveam:is (equal (format nil "hc-schema:0.1.22#/components/schemas/~A" name)
                                 (gethash "locator" row))))
      (setf (gethash "title" (gethash "info" schema)) "schema drift")
      (fiveam:signals error (cartulary.seeders:herdr-core-anchors (json-string schema))))))

(fiveam:test headless-common-term-project
  (let* ((repo (merge-pathnames "projects/lispterm/" (user-homedir-pathname)))
         (sha "c654244e4f618d1ae7c0f91962ad0897e60ec839")
         (before-pkg (find-package "LISPTERM"))
         (before-asd (asdf:registered-system "lispterm"))
         (rows (cartulary.seeders:asdf-anchors repo :revision sha))
         (keys (anchor-keys rows)))
    (fiveam:is (eq before-pkg (find-package "LISPTERM")))
    (fiveam:is (eq before-asd (asdf:registered-system "lispterm")))
    (fiveam:is (= 672 (count-if (lambda (k) (uiop:string-prefix-p "export:" k)) keys)))
    (fiveam:is (= 24 (count-if (lambda (k) (uiop:string-prefix-p "export:LISPTERM:" k)) keys)))
    (fiveam:is (notany (lambda (k) (or (uiop:string-prefix-p "export:XCLHB:" k)
                                       (uiop:string-prefix-p "export:COMMON-TERM:" k))) keys))
    (fiveam:is (every (lambda (r) (uiop:string-prefix-p (format nil "git:~A:" sha) (gethash "locator" r))) rows))
    (dolist (key '("asdf:common-term/pty" "asdf:lispterm/pty" "asdf:common-term/autolith"
                   "file:src/autolith-adapter.lisp" "file:src/pty/process.lisp" "file:engine/nerimux/src/package.lisp"
                   "export:LISPTERM:RETRY-GEOMETRY" "export:LISPTERM:HOST-CLEANUP-PENDING"))
      (fiveam:is (find key keys :test #'equal)))
    (let ((row (anchor-named "asdf:common-term/pty" rows)))
      (fiveam:is (search "lispterm/pty" (gethash "title" row)))
      (fiveam:is (search ":common-term.asd#L" (gethash "locator" row))))
    (fiveam:is (search ":src/host.lisp#L" (gethash "locator" (anchor-named "export:LISPTERM:RETRY-GEOMETRY" rows))))
    (fiveam:is (null (instance-errors (cartulary.seeders:anchor-document "source/common-term" rows)
                                     (gw::tool-input-schema (tool "seed_source_anchors") :catalog))))))

(fiveam:test texinfo-structure-and-locators
  (with-seeder-directory (dir)
    (let* ((source "@setfilename stumpwm.info
@node Commands, Groups, Top, Top
@chapter Commands
@section Names
@subsection Details
@ignore
@section Invisible
@end ignore
@node Groups
@chapter Groups
@section Names
")
           (file (fixture-file dir "stumpwm.texi.in" source))
           (doc (parse-json (seeder-cli "texinfo" file)))
           (rows (gethash "anchors" doc))
           (keys (anchor-keys rows)))
      (fiveam:is (equal "source/stumpwm" (gethash "cluster" doc)))
      (fiveam:is (= 7 (length keys)))
      (fiveam:is (find "texinfo:stumpwm.texi.in:section/Commands/Names/Details" keys :test #'equal))
      (fiveam:is (find "texinfo:stumpwm.texi.in:section/Groups/Names" keys :test #'equal))
      (fiveam:is (equal (format nil "sha256:~A:stumpwm.texi.in#L2" (cartulary.seeders:sha256-text source))
                        (gethash "locator" (anchor-named "texinfo:stumpwm.texi.in:node/Commands" rows))))
      (fiveam:is (equal "ba7816bf8f01cfea414140de5dae2223b00361a396177a9cb410ff61f20015ad"
                        (cartulary.seeders:sha256-text "abc"))))))

(fiveam:test split-info-selects-descendants-across-files
  (with-seeder-directory (dir)
    (let* ((sep (code-char 31))
           (master (fixture-file dir "elisp.info" (format nil "Split manual~%~C~%Indirect:~%elisp-1: 0~%elisp-2: 500~%" sep)))
           (first (fixture-file dir "elisp-1" (format nil "~C~%File: elisp,  Node: Names,  Up: Buffer Names~%A child before its parent.~%~C~%File: elisp,  Node: Elsewhere,  Up: Top~%" sep sep)))
           (second (fixture-file dir "elisp-2" (format nil "~C~%File: elisp,  Node: Buffers,  Up: Top~%File: fake,  Node: Body text,  Up: Buffers~%~C~%File: elisp,  Node: Buffer Names,  Prev: Other,  Up: Buffers~%" sep sep))))
      (declare (ignore first))
      (uiop:run-program (list "gzip" (namestring second)))
      (let ((rows (gethash "anchors" (parse-json (seeder-cli "info" master)))))
        (fiveam:is (equal '("info:Buffer Names" "info:Buffers" "info:Names") (anchor-keys rows))))
      (let ((doc (parse-json (seeder-cli "info" "--subtree" "Elsewhere" master))))
        (fiveam:is (equal "source/gnu-emacs" (gethash "cluster" doc)))
        (fiveam:is (equal '("info:Elsewhere") (anchor-keys (gethash "anchors" doc))))))))

(fiveam:test clim-manual-formats-and-runtime-api
  (with-seeder-directory (dir)
    (let* ((html (fixture-file dir "clim.html" "<!-- <h2>hidden</h2> -->
<h1>CLIM II</h1>
<h2 id='sheets'>Sheet <i>protocol</i>
&amp; geometry</h2>
<script>let x='<h2>hidden</h2>';</script>"))
           (org (fixture-file dir "design.org" "* Protocols
** Grafts
#+begin_src lisp
* Fake heading
#+end_src
"))
           (texi (fixture-file dir "spec.texi" "@chapter Presentation Types
"))
           (doc (parse-json (seeder-cli "clim-spec" html org texi)))
           (rows (gethash "anchors" doc)))
      (fiveam:is (= 5 (length rows)))
      (fiveam:is (equal "source/clim-2" (gethash "cluster" doc)))
      (fiveam:is (equal "Sheet protocol & geometry" (gethash "title" (anchor-named "clim:clim.html:sheets" rows))))
      (fiveam:is (search ":clim.html#L3" (gethash "locator" (anchor-named "clim:clim.html:sheets" rows))))
      (fiveam:is (anchor-named "clim:design.org:Protocols/Grafts" rows))
      (fiveam:is (anchor-named "texinfo:spec.texi:section/Presentation Types" rows)))
    (fixture-file dir "w19-clim.asd" "(asdf:defsystem \"w19-clim\" :components ((:file \"api\")))")
    (fixture-file dir "api.lisp" "(defpackage #:w19-clim (:use #:cl) (:export #:sheet #:graft #:paint))
(in-package #:w19-clim)
(defclass sheet () ())
(defgeneric graft (sheet))
(defun paint () nil)")
    (flet ((git (&rest args) (uiop:run-program (cons "git" args) :directory dir)))
      (git "init" "-q") (git "add" "w19-clim.asd" "api.lisp")
      (git "-c" "user.name=Fixture" "-c" "user.email=fixture@localhost"
           "-c" "commit.gpgsign=false" "commit" "-qm" "CLIM fixture"))
    ;; Only the committed file supplies evidence; a dirty target cannot affect HEAD's anchors.
    (fixture-file dir "api.lisp" "(error \"Seeder read uncommitted source\")")
    (let ((rows (gethash "anchors" (parse-json (seeder-cli "clim-spec" "--repo" dir
                                              "--system" "w19-clim" "--package" "W19-CLIM")))))
      (fiveam:is (equal '("export:W19-CLIM:GRAFT" "export:W19-CLIM:SHEET") (anchor-keys rows)))
      (fiveam:is (equal "Generic function W19-CLIM:GRAFT" (gethash "title" (aref rows 0))))
      (fiveam:is (null (find-package "W19-CLIM"))))))
