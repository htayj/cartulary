(in-package #:cartulary.seeders)

(defparameter +elisp-subtrees+ '("Buffers" "Windows" "Frames" "Markers" "Processes" "Keymaps" "Modes" "Display"))

(defstruct info-node name up locator)

(defun info-field (header field)
  (cl-ppcre:register-groups-bind (value)
      ((format nil "(?:^|,\\s+)~A:\\s*(.*?)(?=,\\s+(?:File|Node|Next|Prev|Up):|$)" field) header)
    (trim-text value)))

(defun read-info-file (path nodes)
  "Parse only real Info records following a unit separator. Return indirect part files."
  (let* ((text (manual-text path)) (digest (sha256-text text))
         (in-header nil) (indirect nil) (parts nil))
    (with-input-from-string (in text)
      (loop for line = (read-line in nil) for n from 1 while line do
        (cond ((and (plusp (length line)) (char= (char line 0) (code-char 31)))
               (setf in-header t indirect nil))
              (in-header
               (unless (zerop (length (trim-text line)))
                 (setf in-header nil indirect (equal (trim-text line) "Indirect:"))
                 (when (uiop:string-prefix-p "File:" line)
                   (let ((name (info-field line "Node")))
                     (when name
                       (when (gethash name nodes) (error "Duplicate Info node ~S." name))
                       (setf (gethash name nodes)
                             (make-info-node :name name :up (info-field line "Up")
                                             :locator (manual-locator digest path n))))))))
              (indirect
               (cl-ppcre:register-groups-bind (basename) ("^([^/:]+):\\s*[0-9]+\\s*$" line)
                 (let ((part (merge-pathnames basename (uiop:pathname-directory-pathname path))))
                   (push (or (probe-file part) (probe-file (concatenate 'string (namestring part) ".gz"))
                             (error "Missing indirect Info part ~A" part)) parts)))))))
    parts))

(defun in-info-subtree-p (node nodes roots)
  (let ((seen nil))
    (loop while node for name = (info-node-name node)
          when (member name roots :test #'equal) return t
          when (member name seen :test #'equal) return nil
          do (push name seen)
             (setf node (gethash (info-node-up node) nodes)))))

(defun info-anchors (paths &key (roots +elisp-subtrees+))
  "Follow Up links across split Info files. ROOTS = NIL selects the whole manual."
  (let ((nodes (make-hash-table :test 'equal))
        (pending (mapcar #'truename (uiop:ensure-list paths)))
        (seen nil))
    (loop while pending for file = (pop pending)
          unless (member file seen :test #'equal)
            do (push file seen)
               (setf pending (nconc (read-info-file file nodes) pending)))
    (loop for node being the hash-values of nodes
          when (or (null roots) (in-info-subtree-p node nodes roots))
            collect (anchor (format nil "info:~A" (info-node-name node)) :manual-section
                            (info-node-locator node) (info-node-name node)))))
