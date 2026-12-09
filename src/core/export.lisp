(in-package #:cartulary.core)

(defun record-line (record)
  (with-output-to-string (out)
    (write-record-json record out :include-record-type t)))

(defun write-record-line (record stream)
  (write-record-json record stream :include-record-type t)
  (write-char #\Newline stream))

(defun snapshot->jsonl (snapshot stream &key (include-justifications t))
  "One canonical JSON object per line: the cluster first, then records in
+SNAPSHOT-RECORD-SLOTS+ order, each group sorted by key. Byte-identical for equal snapshots."
  (write-record-line (snapshot-cluster snapshot) stream)
  (loop for (class-name . slot) in +snapshot-record-slots+
        unless (and (not include-justifications) (eq class-name 'justification))
          do (dolist (record (stable-sort (copy-list (slot-value snapshot slot))
                                          #'string< :key #'record-sort-key))
               (write-record-line record stream)))
  snapshot)

(defun snapshot->jsonl-string (snapshot &key (include-justifications t))
  (with-output-to-string (out)
    (snapshot->jsonl snapshot out :include-justifications include-justifications)))

(defmethod write-snapshot ((format (eql :jsonl)) snapshot stream &key (include-justifications t))
  (snapshot->jsonl snapshot stream :include-justifications include-justifications))

(defun jsonl->snapshot (source)
  "Read a SNAPSHOT->JSONL export from a stream or string."
  (if (stringp source)
      (with-input-from-string (in source) (jsonl->snapshot in))
      (let ((cluster nil)
            (groups (make-hash-table :test 'eq)))
        (loop for line = (read-line source nil)
              while line
              unless (string= (string-trim " " line) "")
                do (let* ((json (parse-json line))
                          (spec (record-spec-by-wire-name (gethash "record" json)))
                          (class-name (record-spec-name spec)))
                     (remhash "record" json)
                     (cond ((eq class-name 'cluster)
                            (when cluster
                              (invalid "record" "Export contains two cluster lines."))
                            (setf cluster (json->cluster json)))
                           ((assoc class-name +snapshot-record-slots+)
                            (push (json->record class-name json) (gethash class-name groups)))
                           (t (invalid "record" "~A records do not belong in a snapshot."
                                       (record-spec-wire-name spec))))))
        (apply #'make-cluster-snapshot
               :cluster cluster
               (loop for (class-name . slot) in +snapshot-record-slots+
                     append (list (alexandria:make-keyword slot)
                                  (nreverse (gethash class-name groups))))))))
