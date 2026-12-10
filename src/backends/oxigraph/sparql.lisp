(in-package #:cartulary.oxigraph)

(defun construct (backend pattern)
  (parse-n-quads (query-store backend
                              (format nil "CONSTRUCT { ?s ?p ?o } WHERE { ~A }" pattern)
                              "application/n-triples")))

(defun graph-quads (backend graph)
  (parse-n-quads (or (http backend (cat "/store?graph=" (quri:url-encode graph))
                           :accept "application/n-quads" :missing-ok t) "")
                 graph))

(defun read-cluster (backend id)
  (first (decode-records
          (construct backend (format nil "VALUES ?s { ~A } GRAPH <~A> { ?s ?p ?o }"
                                     (term-text (cluster-iri id)) +meta+))
          id)))

(defmethod list-cluster-records ((backend oxigraph-backend) &key layer)
  (when layer (check-vocab 'layer-kind layer :field "layer"))
  (let* ((quads (construct backend
                           (format nil "GRAPH <~A> { ?s a <~A> ; ?p ?o }" +meta+ (class-iri 'cluster))))
         (clusters (decode-records quads nil)))
    (sort (if layer (remove-if-not (lambda (cluster) (eq layer (cluster-layer-kind cluster))) clusters) clusters)
          #'string< :key #'cluster-id)))

(defun load-state (backend id)
  ;; Separate Graph Store GETs need a version fence. Decode only after the
  ;; second read, so even a layer move during the fetch is safe to retry.
  (loop repeat 12
        for cluster = (read-cluster backend id)
        unless cluster do (return (values nil nil))
        do (let* ((quads (append (graph-quads backend (main-graph cluster))
                                 (graph-quads backend (prov-graph id))
                                 (graph-quads backend (work-graph id))))
                  (after (read-cluster backend id)))
             (when (and after (= (cluster-version after) (cluster-version cluster))
                        (equal (cluster-last-commit after) (cluster-last-commit cluster)))
               (return (values cluster (decode-records quads id)))))
        finally (error 'backend-error :backend "oxigraph" :message "Snapshot changed during 12 consecutive reads.")))

(defmethod load-cluster-snapshot ((backend oxigraph-backend) cluster-id &key (include-justifications t))
  (multiple-value-bind (cluster records) (load-state backend cluster-id)
    (unless cluster (error 'cluster-not-found :id cluster-id))
    (records-snapshot cluster
                      (if include-justifications
                          records
                          (remove-if (lambda (r) (typep r 'justification)) records)))))

(defun check-owner (record id)
  (let* ((spec (record-spec-for record))
         (field (find-if (lambda (f) (member (field-wire-key f) '("cluster" "synth_cluster") :test #'equal))
                         (record-spec-fields spec))))
    (when (and field (not (equal id (slot-value record (field-slot field)))))
      (invalid "cluster" "Record ~A belongs to a different cluster." (record-sort-key record)))))

(defun update-record (update table cluster)
  (destructuring-bind (op &rest args) update
    (flet ((arg (key) (getf args key))
           (row (iri kind)
             (or (gethash iri table)
                 (error (case kind (fact 'fact-not-found) (entity 'entity-not-found) (t 'not-found))
                        :kind (string-downcase (symbol-name kind)) :id (subseq iri (1+ (position #\: iri :from-end t)))))))
      (ecase op
        (:fact-status
         (let ((r (row (cat "fact:" (arg :fact-id)) 'fact)))
           (setf (fact-status r) (arg :status)
                 (fact-retracted-at r) (arg :retracted-at) (fact-retraction-cause r) (arg :cause))))
        (:justification-detail
         (setf (justification-detail (row (cat "just:" (arg :justification-id)) 'justification))
               (arg :detail)))
        (:entity-define
         (let* ((s (entity-iri (arg :qid))) (new (arg :entity)))
           (row s 'entity)
           (unless (equal (entity-qid new) (arg :qid)) (invalid "qid" "Entity definition changes its QID."))
           (setf (gethash s table) (json->record 'entity (wire-form new)))))
        (:entity-aliases
         (setf (entity-aliases (row (entity-iri (arg :qid)) 'entity)) (arg :aliases)))
        (:entity-tombstone
         (setf (entity-tombstoned-p (row (entity-iri (arg :qid)) 'entity)) (and (arg :tombstoned) t)))
        (:entity-rename
         (let* ((old-qid (arg :old-qid))
                (new-qid (arg :new-qid))
                (new-slug (arg :new-slug))
                (cid (cluster-id cluster))
                (old-iri (entity-iri old-qid))
                (new-iri (entity-iri new-qid))
                (old-ent (row old-iri 'entity)))
           (unless (and (string= (qid-cluster-id old-qid) cid)
                        (string= (qid-cluster-id new-qid) cid)
                        (string= new-qid (make-qid cid new-slug)))
             (invalid "new_slug" "Rename must stay within cluster ~A." cid))
           (when (gethash new-iri table)
             (error 'duplicate-entity :field "new_slug" :existing-qid new-qid
                                      :message (format nil "Entity ~A already exists." new-qid)))
           (remhash old-iri table)
           (setf (gethash new-iri table)
                 (make-entity :cluster-id cid :slug new-slug
                              :canonical-name (entity-canonical-name old-ent)
                              :aliases (copy-list (arg :aliases))
                              :summary (entity-summary old-ent)
                              :type-slug (entity-type-slug old-ent)
                              :meta-kind (entity-meta-kind old-ent)
                              :stub-p (entity-stub-p old-ent)
                              :tombstoned-p (entity-tombstoned-p old-ent)
                              :created-by (entity-created-by old-ent)
                              :created-at (entity-created-at old-ent)))
           (maphash (lambda (k r)
                      (declare (ignore k))
                      (typecase r
                        (fact
                         (when (string= (fact-subject r) old-qid)
                           (setf (fact-subject r) new-qid))
                         (when (and (entity-object-p (fact-object r))
                                    (string= (object-qid (fact-object r)) old-qid))
                           (setf (fact-object r) (make-entity-object new-qid))))
                        (alignment
                         (when (string= (alignment-left-qid r) old-qid)
                           (setf (alignment-left-qid r) new-qid))
                         (when (string= (alignment-right-qid r) old-qid)
                           (setf (alignment-right-qid r) new-qid))
                         (when (member old-qid (alignment-distinguishing-invariant-qids r) :test #'string=)
                           (setf (alignment-distinguishing-invariant-qids r)
                                 (mapcar (lambda (q) (if (string= q old-qid) new-qid q))
                                         (alignment-distinguishing-invariant-qids r)))))))
                    table)))
        (:anchor-coverage
         (let ((r (row (cat "anchor:" (arg :anchor-id)) 'source-anchor)))
           (setf (source-anchor-coverage-status r) (arg :status))
           (when (arg :rationale) (setf (source-anchor-scope-rationale r) (arg :rationale)))))
        (:derivation-status
         (setf (derivation-status (row (cat "urn:cartulary:derivation:" (arg :derivation-id)) 'derivation))
               (arg :status)))
        (:profile-active
         (setf (synthesis-profile-active-p
                (row (cat "urn:cartulary:synthesis-profile:" (arg :profile-id)) 'synthesis-profile))
               (arg :active)))
        (:cluster-gate
         (unless (equal (arg :cluster-id) (cluster-id cluster)) (invalid "cluster" "Gate targets another cluster."))
         (setf (cluster-gate-status cluster) (arg :gate-status)))
        (:rule-delete
         (unless (equal (arg :cluster-id) (cluster-id cluster))
           (invalid "cluster" "Rule delete targets another cluster."))
         (let ((iri (cat "urn:cartulary:rule:"
                         (quri:url-encode (format nil "~A ~A" (arg :cluster-id) (arg :name))))))
           (row iri 'rule)
           (remhash iri table)))))))

(defun apply-changes (cs cluster records)
  (let ((table (make-hash-table :test 'equal)) (anchor-keys (make-hash-table :test 'equal))
        (id (cluster-id cluster)))
    (dolist (r records)
      (setf (gethash (resource r id) table) r)
      (when (typep r 'source-anchor) (setf (gethash (source-anchor-anchor-key r) anchor-keys) t)))
    (dolist (r (changeset-inserts cs))
      (check-owner r id)
      (let ((s (resource r id)))
        (when (gethash s table)
          (if (typep r 'entity)
              (error 'duplicate-entity :field "qid" :existing-qid (entity-qid r))
              (invalid "insert" "Resource ~A already exists." s)))
        (when (typep r 'source-anchor)
          (let ((key (source-anchor-anchor-key r)))
            (when (gethash key anchor-keys) (invalid "anchor_key" "Duplicate anchor ~A." key))
            (setf (gethash key anchor-keys) t)))
        ;; UPDATEs in this changeset must not mutate the caller's insert records.
        (setf (gethash s table) (json->record (record-spec-name (record-spec-for r)) (wire-form r)))))
    (dolist (r (changeset-inserts cs))
      (when (and (typep r 'justification) (not (gethash (cat "fact:" (justification-fact-id r)) table)))
        (error 'backend-error :backend "oxigraph" :cause "missing fact"
               :message (format nil "Justification ~A references missing fact ~A."
                                (justification-id r) (justification-fact-id r)))))
    (dolist (r (changeset-upserts cs))
      (check-owner r id)
      (setf (gethash (resource r id) table) r))
    (dolist (op (changeset-updates cs)) (update-record op table cluster))
    (alexandria:hash-table-values table)))

(defun update-subject (update)
  (let ((args (cdr update)))
    (ecase (car update)
      (:fact-status (cat "fact:" (getf args :fact-id)))
      (:justification-detail (cat "just:" (getf args :justification-id)))
      ((:entity-define :entity-aliases :entity-tombstone) (entity-iri (getf args :qid)))
      (:entity-rename (entity-iri (getf args :old-qid)))
      (:anchor-coverage (cat "anchor:" (getf args :anchor-id)))
      (:derivation-status (cat "urn:cartulary:derivation:" (getf args :derivation-id)))
      (:profile-active (cat "urn:cartulary:synthesis-profile:" (getf args :profile-id)))
      (:cluster-gate nil)
      (:rule-delete (cat "urn:cartulary:rule:"
                         (quri:url-encode (format nil "~A ~A" (getf args :cluster-id) (getf args :name))))))))

(defun commit-inputs (backend cs cluster)
  ;; Read only resources that could change, including every peer reifying a
  ;; status update's triple and any anchor colliding on its natural key.
  (let* ((id (cluster-id cluster)) (replacement (changeset-cluster-record cs))
         (inserts (changeset-inserts cs)) (ops (changeset-updates cs))
         (subjects (remove-duplicates
                    (append (mapcar (lambda (r) (resource r id)) (append inserts (changeset-upserts cs)))
                            (remove nil (mapcar #'update-subject ops))
                            (loop for r in inserts when (typep r 'justification)
                                  collect (cat "fact:" (justification-fact-id r)))) :test #'equal))
         (facts (loop for op in ops when (eq (car op) :fact-status) collect (update-subject op)))
         (keys (loop for record in inserts when (typep record 'source-anchor)
                     collect (literal (source-anchor-anchor-key record)))))
    (when (and replacement (not (eq (cluster-layer-kind replacement) (cluster-layer-kind cluster))))
      (invalid "layer_kind" "The layer kind of ~A cannot change." id))
    (when (some (lambda (op) (eq (car op) :entity-rename)) ops)
      (let* ((quads (append (graph-quads backend (main-graph cluster))
                            (graph-quads backend (prov-graph id))
                            (graph-quads backend (work-graph id))))
             (current (read-cluster backend id)))
        (unless (and current (equal (cluster-last-commit cluster) (cluster-last-commit current))
                     (= (cluster-version cluster) (cluster-version current)))
          (error 'stale-cluster-version :expected (cluster-version cluster)
                 :actual (if current (cluster-version current) 0)))
        (return-from commit-inputs (decode-records quads id))))
    (when subjects
      (let* ((pattern
               (with-output-to-string (out)
                 (format out "{ SELECT DISTINCT ?s WHERE { { VALUES ?s { ~{~A~^ ~} } }"
                         (mapcar #'term-text subjects))
                 (when facts
                   (format out " UNION { VALUES ?f { ~{~A~^ ~} } GRAPH <~A> {
                                ?f <~A> ?term . ?s <~A> ?term } }"
                           (mapcar #'term-text facts) (prov-graph id) (rdf "reifies") (rdf "reifies")))
                 (when keys
                   (format out " UNION { VALUES ?key { ~{~A~^ ~} } GRAPH <~A> { ?s <~A> ?key } }"
                           (mapcar #'term-text keys) (work-graph id) (cy "anchorKey")))
                 (format out " } } VALUES ?g { <~A> <~A> <~A> } GRAPH ?g { ?s ?p ?o }"
                         (main-graph cluster) (prov-graph id) (work-graph id))))
             (quads (construct backend pattern))
             (current (read-cluster backend id)))
        (unless (and current (equal (cluster-last-commit cluster) (cluster-last-commit current))
                     (= (cluster-version cluster) (cluster-version current)))
          (error 'stale-cluster-version :expected (cluster-version cluster)
                 :actual (if current (cluster-version current) 0)))
        (decode-records quads id)))))

(defun removed-fact-properties (before after main)
  ;; Oxigraph canonicalizes some XSD lexicals (e.g. "01" and "1"). When
  ;; deleting one spelling, reinsert surviving objects of that subject and
  ;; predicate in the same DELETE/INSERT, even if their CL terms did not change.
  (let ((properties (make-hash-table :test 'equal)))
    (loop for q being the hash-keys of before
          when (and (equal (first q) main) (not (gethash q after))
                    (alexandria:starts-with-subseq "urn:cartulary:p:" (third q)))
            do (setf (gethash (butlast q) properties) t))
    properties))

(defun write-difference (set other stream &optional reassert)
  (let ((graphs (make-hash-table :test 'equal)))
    (loop for quad being the hash-keys of set
          when (or (not (gethash quad other)) (and reassert (gethash (butlast quad) reassert)))
          do (push (rest quad) (gethash (first quad) graphs)))
    (maphash (lambda (graph triples)
               (format stream "GRAPH ~A {~%" (term-text graph))
               (dolist (spo triples) (write-spo spo stream))
               (write-line "}" stream))
             graphs)))

(defmethod commit-changeset ((backend oxigraph-backend) cs)
  (let* ((id (changeset-cluster-id cs)) (expected (changeset-expected-version cs))
         (version (1+ expected)) (commit (changeset-commit-id cs))
         (subject (term-text (cluster-iri id))) (commit-lit (term-text (literal commit))))
    (let ((old (read-cluster backend id)))
      (unless (if (zerop expected) (null old) (and old (= expected (cluster-version old))))
        (error 'stale-cluster-version :expected expected :actual (if old (cluster-version old) 0)))
      (let* ((records (when old (commit-inputs backend cs old)))
             (before (quad-set (if old (cons old records) nil) old))
             (cluster (json->record 'cluster (wire-form (or (changeset-cluster-record cs) old))))
             (updated (apply-changes cs cluster records))
             (guard (if old
                        (format nil "GRAPH <~A> { ~A <~A> ?v . FILTER(?v = ~D) ~A }"
                                +meta+ subject (cy "version") expected
                                (if (cluster-last-commit old)
                                    (format nil "~A <~A> ~A" subject (cy "lastCommit")
                                            (term-text (literal (cluster-last-commit old))))
                                    (format nil "FILTER NOT EXISTS { ~A <~A> ?prior }" subject (cy "lastCommit"))))
                        (format nil "FILTER NOT EXISTS { GRAPH <~A> { ~A <~A> ?v } }"
                                +meta+ subject (cy "version")))))
        (when old (setf (cluster-created-at cluster) (cluster-created-at old)))
        (setf (cluster-version cluster) version (cluster-last-commit cluster) commit)
        ;; Set subtraction handles multiple reifiers and simultaneous status changes
        ;; against the final transaction state. Unrelated triples are never deleted.
        (let ((after (quad-set (cons cluster updated) cluster))
              (renamed-old-qids (loop for (op . args) in (changeset-updates cs)
                                      when (eq op :entity-rename)
                                        collect (getf args :old-qid))))
          (update-store backend
                        (with-output-to-string (out)
                          (write-line "DELETE {" out) (write-difference before after out)
                          (write-line "} INSERT {" out)
                          (write-difference after before out
                                            (removed-fact-properties before after (main-graph cluster)))
                          (format out "} WHERE { ~A }" guard)
                          (when renamed-old-qids
                            (let ((vg (vec-graph id))
                                  (iris (mapcar (lambda (q) (term-text (entity-iri q))) renamed-old-qids)))
                              (format out " ;~%DELETE { GRAPH <~A> { ?e ?vp ?vo } } WHERE { GRAPH <~A> { ~A <~A> ~A } VALUES ?e { ~{~A~^ ~} } GRAPH <~A> { ?e ?vp ?vo } }"
                                      vg +meta+ subject (cy "lastCommit") commit-lit iris vg)
                              (format out " ;~%DELETE { GRAPH <~A> { ?vrow ?vrp ?vro } } WHERE { GRAPH <~A> { ~A <~A> ~A } VALUES ?e { ~{~A~^ ~} } GRAPH <~A> { ?vrow <~A> ?e . ?vrow ?vrp ?vro } }"
                                      vg +meta+ subject (cy "lastCommit") commit-lit iris vg (cy "entity")))))))
        (unless (ask-store backend
                           (format nil "GRAPH <~A> { ~A <~A> ~A ; <~A> ~D }"
                                   +meta+ subject (cy "lastCommit") commit-lit (cy "version") version))
          (let ((current (read-cluster backend id)))
            (error 'stale-cluster-version :expected expected :actual (if current (cluster-version current) 0))))
        version))))

(defun check-justification-targets (snapshot)
  (let ((fact-ids (make-hash-table :test 'equal)))
    (dolist (f (snapshot-facts snapshot))
      (setf (gethash (fact-id f) fact-ids) t))
    (dolist (j (snapshot-justifications snapshot))
      (unless (gethash (justification-fact-id j) fact-ids)
        (error 'backend-error :backend "oxigraph" :cause "missing fact"
               :message (format nil "Justification ~A references missing fact ~A."
                                (justification-id j) (justification-fact-id j)))))))

(defmethod replace-cluster-snapshot ((backend oxigraph-backend) cluster-id snapshot &key (if-exists :error))
  (check-cluster-id cluster-id)
  (check-vocab 'import-if-exists if-exists :field "if_exists")
  (bt:with-lock-held ((writer-lock cluster-id))
    (let* ((cluster (json->record 'cluster (wire-form (snapshot-cluster snapshot))))
           (old (read-cluster backend cluster-id)))
      (unless (string= (cluster-id cluster) cluster-id)
        (invalid "cluster" "Snapshot cluster ~A does not match target cluster ~A."
                 (cluster-id cluster) cluster-id))
      (when (and old (eq if-exists :error))
        (invalid "cluster" "Cluster ~A already exists." cluster-id))
      (when (zerop (cluster-version cluster))
        (setf (cluster-version cluster) 1))
      (let* ((records (snapshot-records snapshot :include-justifications t))
             (after (quad-set (cons cluster records) cluster))
             (empty (make-hash-table :test 'equal)))
        (dolist (r records) (check-owner r cluster-id))
        (check-justification-targets snapshot)
        ;; Single atomic SPARQL Update: preserve review_events in prov-graph (never DROP prov-graph!)
        ;; while clearing old cluster graphs and inserting the new snapshot.
        (update-store backend
                      (with-output-to-string (out)
                        (when old
                          (format out "DROP SILENT GRAPH <~A> ;~%" (main-graph old))
                          (format out "DELETE { GRAPH <~A> { ?s ?p ?o } } WHERE { GRAPH <~A> { ?s ?p ?o . FILTER NOT EXISTS { ?s a <~A> } } } ;~%"
                                  (prov-graph cluster-id) (prov-graph cluster-id) (class-iri 'event))
                          (format out "DROP SILENT GRAPH <~A> ;~%" (work-graph cluster-id))
                          (format out "DROP SILENT GRAPH <~A> ;~%" (vec-graph cluster-id))
                          (format out "DELETE WHERE { GRAPH <~A> { ~A ?p ?o } } ;~%"
                                  +meta+ (term-text (cluster-iri cluster-id))))
                        (write-line "INSERT DATA {" out)
                        (write-difference after empty out)
                        (write-line "}" out)))
        (cluster-version cluster)))))

(defmethod ensure-competency-pack ((backend oxigraph-backend) pack)
  (let ((questions (remove-duplicates (competency-pack-questions pack)
                                     :key #'competency-question-cq-code :test #'equal)))
    (when questions
      (update-store backend
        (with-output-to-string (out)
          (format out "DELETE { GRAPH <~A> { ?s ?p ?o } } INSERT { GRAPH <~A> {~%" +meta+ +meta+)
          (dolist (q questions)
            (unless (equal (competency-pack-name pack) (competency-question-domain-pack q))
              (invalid "domain_pack" "Question belongs to another pack."))
            (dolist (quad (record-quads q nil)) (write-spo (rest quad) out)))
          (format out "} } WHERE { VALUES ?s { ~{~A~^ ~} } OPTIONAL { GRAPH <~A> { ?s ?p ?o } } }"
                  (mapcar (lambda (q) (term-text (resource q nil))) questions) +meta+))))
    pack))

(defmethod list-events ((backend oxigraph-backend) &key since cluster-id limit)
  (when limit
    (unless (and (integerp limit) (>= limit 0))
      (invalid "limit" "~S is not a non-negative integer." limit)))
  ;; LIMIT the event subjects before expanding their properties.
  (let* ((graph (if cluster-id (term-text (prov-graph (check-cluster-id cluster-id))) "?g"))
         (pattern (format nil "{ SELECT ?s ~A WHERE { GRAPH ~A { ?s a <~A> . OPTIONAL { ?s <~A> ?time } }
                                ~A } ORDER BY ?time ?s ~A } GRAPH ~A { ?s ?p ?o }"
                          (if cluster-id "" "?g") graph (class-iri 'event) (cy "createdAt")
                          (if since (format nil "FILTER (?time > ~A)" (term-text (literal since))) "")
                          (if limit (format nil "LIMIT ~D" limit) "") graph)))
    (sort (decode-records (construct backend pattern) cluster-id)
          (lambda (a b)
            (let ((ta (or (event-created-at a) "")) (tb (or (event-created-at b) "")))
              (if (string= ta tb) (string< (event-id a) (event-id b)) (string< ta tb)))))))

(defun pack-vector (vector)
  (unless (typep vector '(simple-array single-float (384)))
    (invalid "embedding" "Expected 384 single-floats."))
  (let ((bytes (make-array 1536 :element-type '(unsigned-byte 8))))
    (dotimes (i 384)
      (let ((bits (sb-kernel:single-float-bits (aref vector i))))
        (dotimes (j 4) (setf (aref bytes (+ (* i 4) j)) (ldb (byte 8 (* j 8)) bits)))))
    (base64:usb8-array-to-base64-string bytes)))

(defun unpack-vector (text matrix offset)
  (let ((bytes (base64:base64-string-to-usb8-array text)))
    (unless (= (length bytes) 1536) (error "Invalid cy:f32vec byte length ~D" (length bytes)))
    (dotimes (i 384)
      (let ((bits 0))
        (dotimes (j 4) (setf (ldb (byte 8 (* j 8)) bits) (aref bytes (+ (* i 4) j))))
        (setf (aref matrix (+ offset i))
              (sb-kernel:make-single-float (if (logbitp 31 bits) (- bits #x100000000) bits)))))))

(defmethod store-entity-vectors ((backend oxigraph-backend) cluster-id model rows)
  (let ((graph (vec-graph (check-cluster-id cluster-id)))
        (model-term (term-text (literal model))))
    (when rows
      ;; The entity exposes its latest embedding directly. A keyed cache row
      ;; keeps each model's value available even after a second model is loaded.
      (update-store backend
        (with-output-to-string (out)
          (format out "PREFIX cy: <urn:cartulary:v:> DELETE { GRAPH <~A> { ?e ?ep ?eo . ?row ?rp ?ro } }
            INSERT { GRAPH <~A> { ?e cy:embedding ?v ; cy:embeddingModel ~A ; cy:textHash ?h .
              ?row cy:entity ?e ; cy:embedding ?v ; cy:embeddingModel ~A ; cy:textHash ?h } }
            WHERE { VALUES (?e ?row ?v ?h) {" graph graph model-term model-term)
          (dolist (row (remove-duplicates rows :key #'first :test #'equal))
            (destructuring-bind (qid hash vector) row
              (unless (equal cluster-id (qid-cluster-id qid)) (invalid "qid" "Vector targets another cluster."))
              (format out "(~A ~A ~A ~A)~%" (term-text (entity-iri qid))
                      (term-text (cat "urn:cartulary:vector:" (quri:url-encode qid) ":" (quri:url-encode model)))
                      (term-text (literal (pack-vector vector) (cy "f32vec"))) (term-text (literal hash)))))
          (format out "} OPTIONAL { GRAPH <~A> { ?e ?ep ?eo } VALUES ?ep { cy:embedding cy:embeddingModel cy:textHash } }
                       OPTIONAL { GRAPH <~A> { ?row ?rp ?ro } } }" graph graph))))
    (length rows)))

(defmethod load-entity-vectors ((backend oxigraph-backend) cluster-id model)
  (let* ((query (format nil "PREFIX cy: <urn:cartulary:v:> SELECT ?e ?v ?hash WHERE {
                              GRAPH <~A> { ?row cy:entity ?e ; cy:embeddingModel ~A ; cy:embedding ?v ; cy:textHash ?hash }
                            } ORDER BY ?e" (vec-graph (check-cluster-id cluster-id)) (term-text (literal model))))
         (rows (gethash "bindings" (gethash "results" (parse-json (query-store backend query)))))
         (matrix (make-array (* 384 (length rows)) :element-type 'single-float)))
    (values
     (loop for row across rows for offset from 0 by 384
           do (unpack-vector (gethash "value" (gethash "v" row)) matrix offset)
           collect (strip-prefix "urn:cartulary:e:" (gethash "value" (gethash "e" row))))
     matrix
     (map 'simple-vector (lambda (row) (gethash "value" (gethash "hash" row))) rows))))
