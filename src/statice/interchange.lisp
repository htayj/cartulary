(in-package #:cartulary.statice)

;;; Logical dump and restore delegating directly to Cartulary EXPORT-CLUSTER (:statice / :jsonl)
;;; and IMPORT-CLUSTER!

(defun dump-database (pathname-or-db destination &key (format :statice) (profile :reified-466) kb)
  "Dump a Statice database via Cartulary EXPORT-CLUSTER (:STATICE or :JSONL).
When DESTINATION is NIL, returns the dump as a string.
When DESTINATION is a stream, writes to it and returns T.
When DESTINATION is a pathname or string, writes to that file and returns the pathname."
  (let* ((db-obj (when (statice-database-p pathname-or-db) pathname-or-db))
         (kb (or kb (and db-obj (database-kb db-obj)) (ensure-default-kb)))
         (cid (pathname->cluster-id pathname-or-db))
         (backend (engine:kb-backend kb)))
    (flet ((write-to (stream)
             (if (eq format :statice)
                 (core:export-cluster backend cid :statice stream :profile profile)
                 (core:export-cluster backend cid format stream))))
      (cond ((null destination)
             (with-output-to-string (out) (write-to out)))
            ((streamp destination)
             (write-to destination)
             t)
            ((or (pathnamep destination) (stringp destination))
             (with-open-file (out destination :direction :output :if-exists :supersede
                                              :external-format :utf-8)
               (write-to out))
             destination)
            (t
             (error 'statice-error :message (format nil "Unsupported DUMP-DATABASE destination ~S." destination)))))))

(defun detect-dump-format (text)
  (let ((trimmed (string-left-trim '(#\Space #\Tab #\Newline #\Return) text)))
    (if (and (plusp (length trimmed)) (char= (char trimmed 0) #\{))
        :jsonl
        :statice-dump)))

(defun read-dump-source (source)
  (cond ((streamp source)
         (with-output-to-string (out)
           (loop for line = (read-line source nil nil)
                 while line
                 do (write-line line out))))
        ((pathnamep source)
         (alexandria:read-file-into-string source :external-format :utf-8))
        ((stringp source)
         (if (and (not (find #\Newline source))
                  (ignore-errors (probe-file source)))
             (alexandria:read-file-into-string source :external-format :utf-8)
             source))
        (t
         (error 'statice-error :message (format nil "Unsupported RESTORE-DATABASE source ~S." source)))))

(defun restore-database (source target-pathname &key (format :auto) (if-exists :replace) kb)
  "Restore a Statice dump (Statice 466 logical dump or JSONL) into TARGET-PATHNAME via Cartulary IMPORT-CLUSTER.
Returns the opened STATICE-DATABASE."
  (let* ((kb (or kb (ensure-default-kb)))
         (cid (pathname->cluster-id target-pathname))
         (text (read-dump-source source))
         (eff-fmt (case format
                    (:auto (detect-dump-format text))
                    (:statice :statice-dump)
                    (otherwise format)))
         (policy (case if-exists
                   ((:supersede :create :overwrite :replace) :replace)
                   (otherwise if-exists))))
    (terminate-database target-pathname :kb kb)
    (core:import-cluster kb cid text :format eff-fmt :if-exists policy :agent-id "statice")
    (open-database target-pathname t :kb kb)))
