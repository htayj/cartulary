(defpackage #:cartulary.seeders
  (:use #:cl #:cartulary.core)
  (:export #:anchor-document #:sha256-text #:herdr-core-anchors #:asdf-anchors
           #:texinfo-anchors #:info-anchors #:clim-spec-anchors #:main))

(in-package #:cartulary.seeders)

(defun anchor (key kind locator title)
  (json-object "anchor_key" key "kind" (vocab-string (check-vocab 'anchor-kind kind))
               "locator" locator "title" title))

(defun anchor-document (cluster anchors)
  "Build the seed_source_anchors tool input. Sorting never mutates the caller's list."
  (let ((rows (sort (map 'list #'identity anchors) #'string< :key (lambda (a) (gethash "anchor_key" a)))))
    (unless (<= 1 (length rows) 5000)
      (error "Tool #12 takes 1 to 5000 anchors per request, got ~D." (length rows)))
    (loop for (a b) on rows while b
          when (equal (gethash "anchor_key" a) (gethash "anchor_key" b))
            do (error "Duplicate anchor key ~S." (gethash "anchor_key" a)))
    (json-object "cluster" (check-cluster-id cluster) "anchors" (coerce rows 'vector))))

(defun command-text (argv &key input directory)
  (uiop:run-program argv :input input :directory directory :output :string
                         :error-output *error-output* :external-format :utf-8))

(defun sha256-text (text)
  "Digest the exact UTF-8 evidence consumed by a seeder, including final newlines."
  (with-input-from-string (in text)
    (subseq (command-text '("sha256sum") :input in) 0 64)))

(defun manual-text (path)
  (if (string-equal (pathname-type path) "gz")
      (command-text (list "gzip" "-dc" "--" (namestring path)))
      (uiop:read-file-string path :external-format :utf-8)))

(defun manual-locator (digest path line)
  ;; Lines and digest both address the uncompressed UTF-8 manual.
  (format nil "sha256:~A:~A#L~D" digest
          (if (string-equal (pathname-type path) "gz") (pathname-name path) (file-namestring path)) line))

(defun pointer-segment (name)
  (cl-ppcre:regex-replace-all "/" (cl-ppcre:regex-replace-all "~" name "~0") "~1"))

(defun trim-text (text)
  (string-trim '(#\Space #\Tab #\Return #\Newline #\Page) text))
