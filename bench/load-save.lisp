(defpackage #:cartulary.bench
  (:use #:cl #:cartulary.core)
  (:local-nicknames (#:engine #:cartulary.engine) (#:gw #:cartulary.gateway))
  (:export #:run-bakeoff #:record-call #:replay-session #:gateway-client))

(in-package #:cartulary.bench)

(defun project-file (name) (asdf:system-relative-pathname "cartulary" name))

(defun read-json-lines (file)
  (with-open-file (in file :external-format :utf-8)
    (loop for line = (read-line in nil) while line collect (parse-json line))))

(defun monotonic-ns ()
  (multiple-value-bind (seconds nanos) (sb-unix:clock-gettime sb-unix:clock-monotonic)
    (+ (* 1000000000 seconds) nanos)))

(defun elapsed-ms (start) (/ (- (monotonic-ns) start) 1d6))

(defun latency (samples)
  "Nearest-rank percentiles in milliseconds, including the sample count."
  (let* ((sorted (sort (copy-list samples) #'<)) (n (length sorted)))
    (flet ((percentile (p) (if (plusp n) (nth (1- (ceiling (* p n) 100)) sorted) 'null)))
      (json-object "samples_ms" (coerce samples 'vector) "n" n "p50_ms" (percentile 50) "p95_ms" (percentile 95)))))

(defun read-fixture (size id)
  ;; Two fixture sizes share QIDs and fact UUIDs. Give the scaled set its own cluster
  ;; and fresh fact IDs so both can coexist even on a backend with globally unique UUIDs.
  (let* ((dir (project-file "fixtures/historical-computing/"))
         (schema (parse-json (uiop:read-file-string (merge-pathnames "schema.json" dir))))
         (scaled (not (equal id "historical-computing"))))
    (labels ((decode (json)
               (let ((class (record-spec-name (record-spec-by-wire-name (gethash "record" json)))))
                 (remhash "record" json)
                 (if (eq class 'cluster)
                     (setf (gethash "id" json) id)
                     (setf (gethash "cluster" json) id))
                 (when scaled
                   (case class
                     (entity (setf (gethash "qid" json) (make-qid id (gethash "slug" json))))
                     (fact
                      (setf (gethash "id" json) (make-uuid-v7)
                            (gethash "subject" json) (make-qid id (qid-slug (gethash "subject" json))))
                      (let ((object (gethash "object" json)))
                        (when (gethash "entity" object)
                          (setf (gethash "entity" object) (make-qid id (qid-slug (gethash "entity" object)))))))))
                 (json->record class json)))
             (records (name)
               (mapcar #'decode (read-json-lines (merge-pathnames (format nil "~A-~D.jsonl" name size) dir)))))
      (make-cluster-snapshot :cluster (decode (gethash "cluster" schema))
                             :entities (records "entities") :facts (records "facts")
                             :schema-cards (map 'list #'decode (gethash "schema_cards" schema))
                             :predicate-defs (map 'list #'decode (gethash "predicate_defs" schema))))))

(defun import-snapshot (backend snapshot)
  (let ((cs (make-changeset :cluster-id (snapshot-cluster-id snapshot) :expected-version 0
                            :cluster-record (snapshot-cluster snapshot) :agent-id "bakeoff")))
    (dolist (record (snapshot-records snapshot))
      (if (some (lambda (type) (typep record type)) +upsert-record-types+)
          (changeset-upsert cs record)
          (changeset-insert cs record)))
    (commit-changeset backend cs)))

(defun make-bench-cluster (kb id)
  (engine:create-cluster kb :id id :layer-kind :general :description "Stage 1 bake-off" :agent-id "bakeoff"))

(defun persist-source-justifications (backend snapshot)
  (let* ((id (snapshot-cluster-id snapshot))
         (cs (make-changeset :cluster-id id :expected-version 1 :agent-id "bakeoff")))
    (dolist (fact (snapshot-facts snapshot))
      (changeset-insert cs (make-instance 'justification :id (make-uuid-v7) :fact-id (fact-id fact)
                                           :support :source :created-at (fact-created-at fact))))
    (commit-changeset backend cs)
    (length (snapshot-facts snapshot))))

(defun cold-loads (kb snapshot runs &optional (justifications 0))
  (let ((id (snapshot-cluster-id snapshot)))
    ;; Populate durable derived vectors once. Each timed load discards both process caches.
    (let ((loaded (engine:state-snapshot (engine:refresh-cluster-state kb id))))
      (assert (= justifications (length (snapshot-justifications loaded)))))
    (json-object "justifications" justifications "cluster" id "entities" (length (snapshot-entities snapshot))
                 "facts" (length (snapshot-facts snapshot))
                 "latency" (latency
                            (loop repeat runs
                                  do (engine:drop-cluster-state kb id)
                                     (drop-cluster-index (engine:kb-resolver kb) id)
                                  collect (let ((start (monotonic-ns)))
                                            (engine:ensure-cluster-state kb id)
                                            (elapsed-ms start)))))))

(defun tell-fact (subject value)
  (json-object "subject" subject "predicate" "observation" "object" (json-object "literal" value)))

(defun load-save (kb runs commits)
  (let* ((backend (engine:kb-backend kb))
         (small (read-fixture 300 "historical-computing"))
         (large (read-fixture 1000 "scaled-computing")))
    (import-snapshot backend small)
    (let ((start (monotonic-ns)))
      (import-snapshot backend large)
      (let ((bulk-ms (elapsed-ms start)))
        (make-bench-cluster kb "save")
        (values
         (json-object "cache_scope" "KB cluster state and resolver index"
                      "loads" (coerce
                               (append (loop for s in (list small large) collect (cold-loads kb s runs))
                                       (loop for s in (list small large)
                                             collect (cold-loads kb s runs (persist-source-justifications backend s))))
                               'vector))
         (json-object
          "facts_per_tell" 10
          "tell_latency" (latency
                          (loop for i below commits
                                for facts = (loop for j below 10 collect (tell-fact "writer" (+ (* i 10) j)))
                                collect (let ((start (monotonic-ns)))
                                          (let ((result (tell kb "save" facts :agent-id "bakeoff" :source-ref "M2")))
                                            (assert (= 10 (length (getf result :fact-ids)))))
                                          (elapsed-ms start))))
          "bulk_entities" (length (snapshot-entities large)) "bulk_facts" (length (snapshot-facts large))
          "bulk_commit_ms" bulk-ms))))))
