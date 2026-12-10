(in-package #:cartulary.statice)

;;; Database context & lifecycle

(defvar *current-database* nil
  "Dynamically bound active Statice database.")

(defvar *default-kb* nil
  "Default shared in-memory Cartulary knowledge-base when callers omit :KB.")

(defvar *open-databases* (make-hash-table :test 'equal)
  "Active statice-database instances keyed by (kb . cluster-id).")

(defvar *db-lock* (bt:make-lock "statice-databases"))

(defstruct (statice-database (:conc-name database-) (:copier nil))
  (pathname nil)
  (cluster-id "" :type string)
  (kb nil)
  (schema-name nil)
  (handles (make-hash-table :test 'equal))
  (terminated-p nil :type boolean)
  (id-counter 0 :type integer)
  (lock (bt:make-lock "statice-db")))

(defun ensure-default-kb ()
  (or *default-kb*
      (bt:with-lock-held (*db-lock*)
        (or *default-kb*
            (let ((backend (mem:make-memory-backend)))
              (core:backend-open backend)
              (setf *default-kb* (engine:make-kb :backend backend)))))))

(defun current-database ()
  *current-database*)

(defun require-database (&optional (db *current-database*))
  (unless db
    (error 'no-current-database))
  (when (database-terminated-p db)
    (error 'database-terminated
           :database db
           :message (format nil "Statice database ~A has been terminated." (database-cluster-id db))))
  db)

(defun pathname->cluster-id (pathname)
  "Normalize a Statice database pathname/name into a valid Cartulary cluster-id."
  (let ((raw (typecase pathname
               (statice-database (return-from pathname->cluster-id (database-cluster-id pathname)))
               (string pathname)
               (pathname (namestring pathname))
               (symbol (symbol-name pathname))
               (t (princ-to-string pathname)))))
    (if (core:valid-cluster-id-p raw)
        raw
        (let* ((lower (string-downcase raw))
               (clean (with-output-to-string (out)
                        (loop for c across lower
                              do (cond ((or (char<= #\a c #\z) (char<= #\0 c #\9) (char= c #\-))
                                        (write-char c out))
                                       (t (write-char #\- out))))))
               (trimmed (string-trim "-" clean)))
          (if (and (plusp (length trimmed)) (core:valid-cluster-id-p trimmed))
              trimmed
              (format nil "statice-~A" (if (plusp (length trimmed)) trimmed "db")))))))

(defun encode-schema-marker (schema-name)
  (format nil "statice-schema:~A:~A"
          (package-name (symbol-package schema-name))
          (symbol-name schema-name)))

(defun decode-schema-marker (description)
  (when (and (stringp description)
             (>= (length description) (length "statice-schema:"))
             (string= description "statice-schema:" :end1 (length "statice-schema:")))
    (let* ((rest (subseq description (length "statice-schema:")))
           (colon (position #\: rest)))
      (when colon
        (let* ((pkg-name (subseq rest 0 colon))
               (sym-name (subseq rest (1+ colon)))
               (pkg (find-package pkg-name)))
          (when pkg
            (intern sym-name pkg)))))))

(defun cluster-exists-p (kb cluster-id)
  (handler-case (progn (engine:find-cluster kb cluster-id) t)
    (core:cluster-not-found () nil)))

(defun instantiate-schema-into-cluster (kb cluster-id schema)
  "Define all entity types of SCHEMA into CLUSTER-ID in parent-before-child topological order."
  (let ((ordered (topo-sort-entity-types (template-schema-type-names schema))))
    (dolist (tn ordered)
      (let* ((et (get-template-entity-type tn))
             (slug (template-entity-type-slug et))
             (parent-slugs (mapcar (lambda (p) (template-entity-type-slug (get-template-entity-type p)))
                                   (remove-if-not (lambda (p) (gethash p *template-entity-types*))
                                                  (template-entity-type-parent-names et))))
             (pred-specs (mapcar (lambda (a) (template-attribute->cartulary-spec a slug))
                                 (template-entity-type-attributes et))))
        (engine:define-type kb cluster-id slug
                            :parent-types parent-slugs
                            :meta-kind :general
                            :expected-predicates pred-specs
                            :agent-id "statice")))))

(defun make-database (pathname schema-name &key databases (if-exists :error) kb)
  "Create a new Statice database backed by a Cartulary cluster and instantiate SCHEMA-NAME.
Returns T on success, NIL if IF-EXISTS is NIL and the database already exists (S466 contract)."
  (declare (ignore databases))
  (let* ((schema (get-template-schema schema-name))
         (kb (or kb (ensure-default-kb)))
         (cluster-id (pathname->cluster-id pathname)))
    ;; Validate topological order / cycles before mutating storage.
    (topo-sort-entity-types (template-schema-type-names schema))
    (when (cluster-exists-p kb cluster-id)
      (case if-exists
        ((nil) (return-from make-database nil))
        ((:supersede :create :overwrite)
         ;; Terminate any cached handle & replace with fresh empty cluster.
         (terminate-database pathname :kb kb)
         (let* ((cluster (core:make-cluster-instance :layer-kind :general
                                                     :id cluster-id
                                                     :description (encode-schema-marker schema-name)
                                                     :version 1
                                                     :created-at (core:now-timestamp)))
                (snap (core:make-cluster-snapshot :cluster cluster)))
           (core:replace-cluster-snapshot (engine:kb-backend kb) cluster-id snap :if-exists :replace)
           (engine:drop-cluster-state kb cluster-id)
           (engine:ensure-cluster-state kb cluster-id)
           (instantiate-schema-into-cluster kb cluster-id schema)
           (return-from make-database t)))
        (otherwise
         (error 'database-already-exists
                :pathname pathname
                :message (format nil "Statice database ~A already exists." pathname)))))
    (engine:create-cluster kb
                           :id cluster-id
                           :layer-kind :general
                           :description (encode-schema-marker schema-name)
                           :agent-id "statice")
    (instantiate-schema-into-cluster kb cluster-id schema)
    t))

(defun open-database (pathname &rest args)
  "Open an existing Statice database, returning a STATICE-DATABASE object.
Accepts optional positional OK-IF-NOT-FOUND and/or keyword :OK-IF-NOT-FOUND, :KB."
  (let* ((ok-if-not-found nil)
         (plist args))
    (when (and args (not (keywordp (first args))))
      (setf ok-if-not-found (first args)
            plist (rest args)))
    (destructuring-bind (&key (ok-if-not-found ok-if-not-found) kb) plist
      (let* ((kb (or kb (ensure-default-kb)))
             (cluster-id (pathname->cluster-id pathname))
             (key (cons kb cluster-id)))
        (bt:with-lock-held (*db-lock*)
          (let ((existing (gethash key *open-databases*)))
            (when (and existing (not (database-terminated-p existing)))
              (return-from open-database existing))))
        (let* ((cluster (handler-case (engine:find-cluster kb cluster-id)
                          (core:cluster-not-found ()
                            (error 'statice-error
                                   :message (format nil "Statice database ~A does not exist." pathname)))))
               (schema-name (decode-schema-marker (core:cluster-description cluster))))
          (unless ok-if-not-found
            (when schema-name
              (get-template-schema schema-name)))
          (let* ((state (engine:ensure-cluster-state kb cluster-id))
                 (ent-count (length (core:snapshot-entities (engine:state-snapshot state))))
                 (db (make-statice-database :pathname pathname
                                            :cluster-id cluster-id
                                            :kb kb
                                            :schema-name schema-name
                                            :id-counter ent-count)))
            (bt:with-lock-held (*db-lock*)
              (setf (gethash key *open-databases*) db))
            db))))))

(defun terminate-database (pathname-or-db &key kb)
  "Close and invalidate an open Statice database. Returns T if an active opening was removed, NIL otherwise."
  (let* ((db-obj (when (statice-database-p pathname-or-db) pathname-or-db))
         (kb (or kb (and db-obj (database-kb db-obj)) (ensure-default-kb)))
         (cluster-id (pathname->cluster-id pathname-or-db))
         (key (cons kb cluster-id)))
    (bt:with-lock-held (*db-lock*)
      (let ((active (or (gethash key *open-databases*)
                        (when (and db-obj (not (database-terminated-p db-obj))) db-obj))))
        (cond (active
               (remhash key *open-databases*)
               (setf (database-terminated-p active) t)
               (clrhash (database-handles active))
               t)
              (t nil))))))

(defmacro with-current-database ((database) &body body)
  `(let ((*current-database* ,database))
     ,@body))

(defmacro with-database ((variable pathname &key kb) &body body)
  `(let* ((,variable (open-database ,pathname nil ,@(when kb `(:kb ,kb))))
          (*current-database* ,variable))
     ,@body))

;;; Real schema inspection & UPDATE-SCHEMA

(defun get-real-schema-name (pathname &key kb)
  (let* ((kb (or kb (ensure-default-kb)))
         (cluster-id (pathname->cluster-id pathname))
         (cluster (engine:find-cluster kb cluster-id)))
    (decode-schema-marker (core:cluster-description cluster))))

(defun get-real-schema (pathname &key kb)
  "Return a plist summarizing the stored Cartulary schema cards and predicate defs for PATHNAME."
  (let* ((kb (or kb (ensure-default-kb)))
         (cluster-id (pathname->cluster-id pathname))
         (snap (engine:state-snapshot (engine:ensure-cluster-state kb cluster-id))))
    (list :schema-name (decode-schema-marker (core:cluster-description (core:snapshot-cluster snap)))
          :schema-cards (core:snapshot-schema-cards snap)
          :predicate-defs (core:snapshot-predicate-defs snap))))

(defun update-schema-diff-nonempty-p (diff-json)
  (and (hash-table-p diff-json)
       (or (plusp (length (gethash "added_predicates" diff-json)))
           (plusp (length (gethash "removed_predicates" diff-json)))
           (plusp (length (gethash "added_parents" diff-json)))
           (plusp (length (gethash "removed_parents" diff-json)))
           (plusp (length (gethash "predicate_changes" diff-json))))))

(defun update-schema (&key (database (current-database)) no-effect silent force)
  "Compare the loaded template schema against DATABASE's Cartulary schema and evolve via UPDATE-TYPE.
Returns NIL when no schema changes are needed, or (values T report) when changes exist (or were previewed with :NO-EFFECT T)."
  (declare (ignore silent force))
  (let* ((db (require-database database))
         (kb (database-kb db))
         (cid (database-cluster-id db))
         (schema-name (or (database-schema-name db)
                          (error 'schema-not-loaded :message "Database has no associated schema name.")))
         (schema (get-template-schema schema-name))
         (ordered (topo-sort-entity-types (template-schema-type-names schema)))
         (wm (engine:state-wm (engine:ensure-cluster-state kb cid)))
         (report '()))
    (dolist (tn ordered)
      (let* ((et (get-template-entity-type tn))
             (slug (template-entity-type-slug et))
             (parent-slugs (mapcar (lambda (p) (template-entity-type-slug (get-template-entity-type p)))
                                   (remove-if-not (lambda (p) (gethash p *template-entity-types*))
                                                  (template-entity-type-parent-names et))))
             (pred-specs (mapcar (lambda (a) (template-attribute->cartulary-spec a slug))
                                 (template-entity-type-attributes et)))
             (existing-card (engine::wm-schema-card wm slug)))
        (if (null existing-card)
            (progn
              (unless no-effect
                (engine:define-type kb cid slug
                                    :parent-types parent-slugs
                                    :meta-kind :general
                                    :expected-predicates pred-specs
                                    :agent-id "statice"))
              (push (list :type slug :action :added :preview (and no-effect t)) report))
            (let* ((old-expected (core:schema-card-expected-predicates existing-card))
                   (new-expected (mapcar (lambda (s) (getf s :slug)) pred-specs))
                   (removed (set-difference old-expected new-expected :test #'string=))
                   (res (core:update-type kb cid slug
                                          :parent-types parent-slugs
                                          :expected-predicates pred-specs
                                          :remove-predicates removed
                                          :predicates pred-specs
                                          :preview (and no-effect t)
                                          :agent-id "statice")))
              (when (update-schema-diff-nonempty-p (getf res :diff))
                (push res report))))))
    (setf report (nreverse report))
    (if (null report)
        nil
        (values t report))))
