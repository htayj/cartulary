(in-package #:cartulary.engine)

;;; Knowledge base: backend + resolver + per-cluster state cache and locks (ACTION_PLAN §2.3)

(defclass knowledge-base ()
  ((backend :initarg :backend :reader kb-backend)
   (resolver :initarg :resolver :initform nil :reader kb-resolver)
   (max-retries :initarg :max-retries :initform 10 :reader kb-max-retries)
   (retry-count :initform 0 :accessor kb-retry-count)
   (states :initform (make-hash-table :test 'equal) :reader kb-states)
   (locks :initform (make-hash-table :test 'equal) :reader kb-locks)
   (lock :initform (bt:make-lock "cartulary-kb") :reader kb-lock))
  (:documentation "Engine entry point. Every operation on one cluster runs under that cluster's
recursive lock; cluster states are rebuilt after each commit and never persisted."))

(defun make-kb (&key backend resolver (max-retries 10))
  (unless (typep backend 'storage-backend)
    (error "MAKE-KB needs a STORAGE-BACKEND, not ~S." backend))
  (make-instance 'knowledge-base :backend backend :resolver resolver :max-retries max-retries))

(defun cluster-lock (kb cluster-id)
  (bt:with-lock-held ((kb-lock kb))
    (or (gethash cluster-id (kb-locks kb))
        (setf (gethash cluster-id (kb-locks kb))
              (bt:make-recursive-lock (format nil "cluster ~A" cluster-id))))))

(defmacro with-cluster-lock ((kb cluster-id) &body body)
  `(bt:with-recursive-lock-held ((cluster-lock ,kb ,cluster-id))
     ,@body))

(defmacro with-read-state ((state kb cluster) &body body)
  "Lazily memoized indexes and the JTMS are not thread-safe: reads hold the cluster lock too.
CLUSTER may be a CLUSTER record or a cluster-id string."
  (alexandria:once-only (kb cluster)
    (let ((cid (gensym "CID")))
      `(let ((,cid (if (stringp ,cluster) ,cluster (cluster-id ,cluster))))
         (with-cluster-lock (,kb ,cid)
           (let ((,state (ensure-cluster-state ,kb ,cid)))
             ,@body))))))

(defmacro with-cluster-transaction ((kb cluster-id state &key (retry-on-stale t)) &body body)
  "Bind STATE to the current state of CLUSTER-ID and run BODY with lock and CAS retries."
  (alexandria:once-only (kb cluster-id)
    `(call-with-cluster-retries ,kb ,cluster-id
                                (lambda ()
                                  (let ((,state (ensure-cluster-state ,kb ,cluster-id)))
                                    ,@body))
                                :retry-on-stale ,retry-on-stale)))

(defun cached-state (kb cluster-id)
  (bt:with-lock-held ((kb-lock kb))
    (gethash cluster-id (kb-states kb))))

(defun install-state (kb state)
  "Cache STATE and drop cached states of clusters that import it (their imports are stale)."
  (let ((cluster-id (state-cluster-id state)))
    (bt:with-lock-held ((kb-lock kb))
      (loop for other being the hash-values of (kb-states kb)
            when (member cluster-id (cluster-imported-cluster-ids (state-cluster other)) :test #'string=)
              collect (state-cluster-id other) into dependents
            finally (dolist (dependent dependents) (remhash dependent (kb-states kb))))
      (setf (gethash cluster-id (kb-states kb)) state))))

(defun drop-cluster-state (kb cluster-id)
  (bt:with-lock-held ((kb-lock kb))
    (remhash cluster-id (kb-states kb))))

(defun import-snapshots (kb cluster)
  "Snapshots of CLUSTER's imports, from cache when loaded. Never takes another cluster's lock."
  (mapcar (lambda (import-id)
            (let ((state (cached-state kb import-id)))
              (if state
                  (state-snapshot state)
                  (load-cluster-snapshot (kb-backend kb) import-id))))
          (cluster-imported-cluster-ids cluster)))

(defun ensure-cluster-state (kb cluster-id)
  "The cached CLUSTER-STATE for CLUSTER-ID, loading it (and indexing it in the resolver) if needed."
  (or (cached-state kb cluster-id)
      (with-cluster-lock (kb cluster-id)
        (or (cached-state kb cluster-id)
            (let ((state (build-cluster-state kb (load-cluster-snapshot (kb-backend kb) cluster-id))))
              (alexandria:when-let ((resolver (kb-resolver kb)))
                (index-cluster resolver (kb-backend kb) (state-snapshot state)))
              (install-state kb state))))))

(defun refresh-cluster-state (kb cluster-id)
  "Reload CLUSTER-ID from the backend (after a lost compare-and-swap)."
  (drop-cluster-state kb cluster-id)
  (ensure-cluster-state kb cluster-id))

(defun reset-cluster-snapshot (kb cluster-id snapshot &key (if-exists :replace))
  "Atomically replace CLUSTER-ID's snapshot under its cluster lock, drop cached state and resolver index,
and reload fresh state."
  (let ((cid (check-cluster-id cluster-id)))
    (with-cluster-lock (kb cid)
      (replace-cluster-snapshot (kb-backend kb) cid snapshot :if-exists if-exists)
      (drop-cluster-state kb cid)
      (alexandria:when-let ((resolver (kb-resolver kb)))
        (drop-cluster-index resolver cid))
      (ensure-cluster-state kb cid))))

(defun find-cluster (kb cluster-id)
  "The current cluster record of CLUSTER-ID, an instance of its layer class."
  (state-cluster (ensure-cluster-state kb (check-cluster-id cluster-id))))

;;; Request parsing: wire JSON objects or Lisp plists

(defun input-get (input key &optional default)
  "Field KEY (a keyword) of a plist or a JSON object keyed by its snake_case name."
  (cond ((hash-table-p input)
         (multiple-value-bind (value present) (gethash (kebab->snake key) input)
           (if (and present (not (json-null-p value))) value default)))
        ((listp input) (getf input key default))
        (t (invalid (kebab->snake key) "~S is not an object." input))))

(defun input-present-p (input key)
  "True when KEY is explicitly present on plist or JSON object INPUT."
  (cond ((hash-table-p input) (nth-value 1 (gethash (kebab->snake key) input)))
        ((listp input) (not (null (get-properties input (list key)))))
        (t nil)))

(defun as-vocab (vocabulary value field)
  (if (stringp value)
      (parse-vocab vocabulary value :field field)
      (check-vocab vocabulary value :field field)))

(defun as-list (value)
  (if (and (vectorp value) (not (stringp value))) (coerce value 'list) value))

(defstruct (assertion (:constructor make-assertion (subject predicate object)) (:copier nil))
  (subject "" :type string)
  (predicate "" :type string)
  (object nil :type list))

(defun parse-object-ref (input cluster-id)
  (cond ((and (consp input) (eq (first input) :entity))
         (make-entity-object (resolve-ref (second input) cluster-id :field "object.entity")))
        ((and (consp input) (eq (first input) :literal))
         (make-literal-object (second input) (third input)))
        ((and (consp input) (eq (first input) :absent) (null (rest input)))
         (make-absent-object))
        ((hash-table-p input)
         (let ((keys (sort (alexandria:hash-table-keys input) #'string<)))
           (cond ((equal keys '("entity"))
                  (make-entity-object (resolve-ref (gethash "entity" input) cluster-id :field "object.entity")))
                 ((or (equal keys '("literal")) (equal keys '("datatype" "literal")))
                  (make-literal-object (gethash "literal" input)
                                       (alexandria:when-let ((datatype (input-get input :datatype)))
                                         (as-vocab 'literal-datatype datatype "object.datatype"))))
                 ((equal keys '("absent"))
                  (unless (eq (gethash "absent" input) t)
                    (invalid "object" "absent object ref requires absent to be true, not ~S." (gethash "absent" input)))
                  (make-absent-object))
                 (t (invalid "object" "An object is {entity}, {literal, datatype?}, or {absent: true}.")))))
        (t (invalid "object" "~S is not an object ref." input))))

(defun parse-assertion (input cluster-id)
  "An ASSERTION with refs resolved inside CLUSTER-ID."
  (if (assertion-p input)
      input
      (make-assertion (resolve-ref (input-get input :subject) cluster-id :field "subject")
                      (check-slug (input-get input :predicate) :field "predicate")
                      (parse-object-ref (input-get input :object) cluster-id))))

(defstruct (entity-spec (:copier nil))
  (slug "" :type string)
  (canonical-name nil)
  (aliases '() :type list)
  (type nil)
  (summary nil)
  (force-new nil))

(defun parse-entity-spec (input)
  (if (entity-spec-p input)
      input
      (make-entity-spec :slug (check-slug (input-get input :slug) :field "entities.slug")
                        :canonical-name (input-get input :canonical-name)
                        :aliases (as-list (input-get input :aliases))
                        :type (alexandria:when-let ((type (input-get input :type)))
                                (check-slug type :field "entities.type"))
                        :summary (input-get input :summary)
                        :force-new (input-get input :force-new))))

(defun parse-pattern (input cluster-id)
  "→ plist (:subject qid :predicate slug :object object-ref :subject-type slug), absent keys NIL."
  (let ((input (or input '())))
    (list :subject (alexandria:when-let ((ref (input-get input :subject)))
                     (resolve-ref ref cluster-id :field "pattern.subject"))
          :predicate (alexandria:when-let ((predicate (input-get input :predicate)))
                       (check-slug predicate :field "pattern.predicate"))
          :object (alexandria:when-let ((object (input-get input :object)))
                    (parse-object-ref object cluster-id))
          :subject-type (alexandria:when-let ((type (input-get input :subject-type)))
                          (check-slug type :field "pattern.subject_type")))))

;;; Cluster lifecycle, review feed, and export wrappers

(defvar *derivation-context* nil
  "Bound by apply-derivation (W4.1); TELL into a synthesis cluster requires it.")

(defun list-clusters (kb &key layer-kind)
  (list :clusters (list-cluster-records (kb-backend kb)
                                        :layer (and layer-kind (as-vocab 'layer-kind layer-kind "layer_kind")))))

(defgeneric attach-competency-packs (kb cluster changeset packs)
  (:documentation "Add unanswered cq-resolution rows for PACKS to CHANGESET. The catalog module specializes this.")
  (:method (kb cluster changeset packs)
    (declare (ignore kb cluster changeset))
    (when packs
      (invalid "cq_packs" "Competency packs are not available for this cluster."))))

(defun weights-alist (weights)
  (sort (if (hash-table-p weights)
            (loop for cluster-id being the hash-keys of weights using (hash-value weight)
                  collect (cons (check-cluster-id cluster-id :field "source_weights")
                                (if (json-null-p weight) nil weight)))
            (mapcar (lambda (pair) (cons (check-cluster-id (car pair) :field "source_weights") (cdr pair)))
                    weights))
        #'string< :key #'car))

(defun create-cluster (kb &key id description layer-kind prefix imports profile cq-packs
                            allow-draft-imports agent-id)
  "Create a cluster. A synthesis id without @rev becomes @rev1; imports must be ready
unless ALLOW-DRAFT-IMPORTS. → (:cluster cluster)."
  (let* ((layer-kind (as-vocab 'layer-kind layer-kind "layer_kind"))
         (id (check-cluster-id id :field "id"))
         (id (if (and (eq layer-kind :synthesis) (null (cluster-id-revision id)))
                 (cluster-id-at-revision id 1)
                 id))
         (imports (mapcar (lambda (import) (check-cluster-id import :field "imports")) (as-list imports)))
         (backend (kb-backend kb))
         (now (now-timestamp)))
    (dolist (import imports)
      (let ((imported (snapshot-cluster (load-cluster-snapshot backend import))))
        (unless (or allow-draft-imports (eq (cluster-gate-status imported) :ready))
          (error 'gate-not-ready :cluster-id import
                                 :message (format nil "Import ~A is not ready (~(~A~))."
                                                  import (cluster-gate-status imported))))))
    (let* ((cluster (make-cluster-instance :layer-kind layer-kind :id id :description description
                                           :prefix prefix :imported-cluster-ids imports
                                           :gate-status :draft :created-at now))
           (changeset (make-changeset :cluster-id id :expected-version 0 :agent-id agent-id
                                      :cluster-record cluster)))
      (when profile
        (unless (eq layer-kind :synthesis)
          (invalid "profile" "Only synthesis clusters carry a profile."))
        (changeset-insert changeset
                          (make-instance 'synthesis-profile
                                         :id (make-uuid-v7) :synth-cluster-id id
                                         :profile-name (input-get profile :name)
                                         :source-weights (weights-alist (input-get profile :source-weights))
                                         :design-axes (input-get profile :design-axes)
                                         :active-p t :created-at now)))
      (attach-competency-packs kb cluster changeset (as-list cq-packs))
      (changeset-insert changeset
                        (make-instance 'event :id (make-uuid-v7) :cluster-id id :kind :cluster-created
                                              :actor agent-id :created-at now
                                              :payload (json-object "layer_kind" (vocab-string layer-kind)
                                                                    "imports" (coerce imports 'vector)
                                                                    "allow_draft_imports"
                                                                    (and allow-draft-imports t)
                                                                    "cluster_version" 1)))
      (handler-case (commit-changeset backend changeset)
        (stale-cluster-version ()
          (invalid "id" "Cluster ~A already exists." id)))
      (list :cluster (state-cluster (refresh-cluster-state kb id))))))

(defun get-review-feed (kb &key since cluster limit)
  "→ (:events :next-since)."
  (let ((events (list-events (kb-backend kb) :since since
                                             :cluster-id (and cluster (check-cluster-id cluster))
                                             :limit (or limit 200))))
    (list :events events
          :next-since (or (and events (event-created-at (car (last events)))) :null))))

(defun export-cluster-text (kb cluster-id format &rest args
                            &key (include-justifications t) status encoding
                                 subgraph hops closed since-revision
                                 dedup-anchors justifications profile mode tms scope)
  (declare (ignore include-justifications status encoding subgraph hops closed
                   since-revision dedup-anchors justifications profile mode tms scope))
  (with-output-to-string (out)
    (apply #'export-cluster (kb-backend kb) (check-cluster-id cluster-id)
           (as-vocab 'export-format format "format") out args)))
