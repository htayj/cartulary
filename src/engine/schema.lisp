(in-package #:cartulary.engine)

;;; Schema authoring & evolution: define_type, update_type, and unified predicate-spec parsing/building

(defun parse-predicate-spec (input &key update-p)
  "Parse a predicate specification from JSON or plist INPUT.
When UPDATE-P is NIL (define_type), cardinality defaults to :multi and value-kind to :entity.
When UPDATE-P is T (update_type), omitted fields preserve existing values."
  (let ((allowed (as-list (input-get input :allowed-values))))
    (unless (every #'stringp allowed)
      (invalid "allowed_values" "allowed_values must be strings."))
    (list :slug (check-slug (input-get input :slug)
                            :field (if update-p "predicates.slug" "expected_predicates.slug"))
          :cardinality (if update-p
                           (alexandria:when-let ((c (input-get input :cardinality)))
                             (as-vocab 'cardinality c "cardinality"))
                           (as-vocab 'cardinality (input-get input :cardinality :multi) "cardinality"))
          :cardinality-present (if update-p (input-present-p input :cardinality) t)
          :value-kind (if update-p
                          (alexandria:when-let ((vk (input-get input :value-kind)))
                            (as-vocab 'value-kind vk "value_kind"))
                          (as-vocab 'value-kind (input-get input :value-kind :entity) "value_kind"))
          :value-kind-present (if update-p (input-present-p input :value-kind) t)
          :inverse (alexandria:when-let ((inv (input-get input :inverse)))
                     (check-slug inv :field "inverse"))
          :inverse-present (input-present-p input :inverse)
          :description (input-get input :description)
          :description-present (input-present-p input :description)
          :literal-datatype (alexandria:when-let ((dt (input-get input :literal-datatype)))
                              (as-vocab 'literal-datatype dt "literal_datatype"))
          :literal-datatype-present (input-present-p input :literal-datatype)
          :domain-types (mapcar (lambda (s) (check-slug s :field "domain_types"))
                                (as-list (input-get input :domain-types)))
          :domain-types-present (input-present-p input :domain-types)
          :range-types (mapcar (lambda (s) (check-slug s :field "range_types"))
                               (as-list (input-get input :range-types)))
          :range-types-present (input-present-p input :range-types)
          :allowed-values allowed
          :allowed-values-present (input-present-p input :allowed-values)
          :unique (and (input-get input :unique) t)
          :unique-present (input-present-p input :unique)
          :read-only (and (input-get input :read-only) t)
          :read-only-present (input-present-p input :read-only)
          :default-value (input-get input :default-value)
          :default-value-present (input-present-p input :default-value))))

(defun build-predicate-def (cluster-id spec existing &key update-p)
  "Construct a validated PREDICATE-DEF merging SPEC over EXISTING.
When UPDATE-P is NIL (define_type), rejects cardinality changes on an existing predicate and
preserves existing inverse/description when omitted or NIL.
When UPDATE-P is T (update_type), allows evolving cardinality and explicitly clearing nullable fields."
  (let* ((slug (getf spec :slug))
         (cardinality (cond ((getf spec :cardinality-present) (getf spec :cardinality))
                            (existing (predicate-def-cardinality existing))
                            (t :multi)))
         (value-kind (cond ((getf spec :value-kind-present) (getf spec :value-kind))
                           (existing (predicate-def-value-kind existing))
                           (t :entity)))
         (inverse (if (if update-p (getf spec :inverse-present) (getf spec :inverse))
                      (getf spec :inverse)
                      (and existing (predicate-def-inverse-slug existing))))
         (description (if (if update-p (getf spec :description-present) (getf spec :description))
                          (getf spec :description)
                          (and existing (predicate-def-description existing))))
         (literal-datatype (if (getf spec :literal-datatype-present)
                               (getf spec :literal-datatype)
                               (and existing (predicate-def-literal-datatype existing)))))
    (when (and (not update-p) existing (not (eq (predicate-def-cardinality existing) cardinality)))
      (invalid "expected_predicates" "~A is already ~(~A~)-valued."
               slug (predicate-def-cardinality existing)))
    (when (and (eq value-kind :literal) inverse)
      (invalid "inverse" "Literal-valued predicate ~A cannot declare an inverse." slug))
    (when (and (eq value-kind :entity) literal-datatype)
      (invalid "literal_datatype" "Entity-valued predicate ~A cannot declare a literal_datatype." slug))
    (make-instance 'predicate-def
                   :cluster-id cluster-id :slug slug
                   :cardinality cardinality :value-kind value-kind :inverse-slug inverse
                   :description description
                   :literal-datatype literal-datatype
                   :domain-types (if (getf spec :domain-types-present)
                                     (getf spec :domain-types)
                                     (and existing (predicate-def-domain-types existing)))
                   :range-types (if (getf spec :range-types-present)
                                    (getf spec :range-types)
                                    (and existing (predicate-def-range-types existing)))
                   :allowed-values (if (getf spec :allowed-values-present)
                                       (getf spec :allowed-values)
                                       (and existing (predicate-def-allowed-values existing)))
                   :unique-p (if (getf spec :unique-present)
                                 (getf spec :unique)
                                 (and existing (predicate-def-unique-p existing)))
                   :read-only-p (if (getf spec :read-only-present)
                                    (getf spec :read-only)
                                    (and existing (predicate-def-read-only-p existing)))
                   :default-value (if (getf spec :default-value-present)
                                      (getf spec :default-value)
                                      (and existing (predicate-def-default-value existing))))))

(defun check-schema-parent-cycles (wm type-slug parent-slugs &optional (field "parent_types"))
  "Reject direct self-inheritance or indirect inheritance cycles at write time."
  (dolist (parent parent-slugs)
    (when (string= parent type-slug)
      (invalid field "Inheritance cycle detected: type ~A cannot be its own parent." type-slug))
    (when (member type-slug (wm-type-ancestors wm parent) :test #'string=)
      (invalid field "Inheritance cycle detected: ~A cannot inherit from ~A because ~A already inherits from ~A."
               type-slug parent parent type-slug))))

(defun normalize-parent-types (raw field)
  (let ((items (as-list raw)))
    (unless (listp items)
      (invalid field "~S is not a list of type slugs." raw))
    (remove-duplicates (mapcar (lambda (p) (check-slug p :field field)) items)
                       :test #'string= :from-end t)))

(defun define-type (kb cluster-id type &key parent-type parent-types meta-kind expected-predicates agent-id expected-version)
  "Create or extend TYPE's schema card and the predicate definitions it expects.
Supports singular PARENT-TYPE and/or multiple PARENT-TYPES, rejecting inheritance cycles at write time.
→ (:type :inherited-expected :cluster-version)."
  (let* ((type (check-slug type :field "type"))
         (parent-type (and parent-type (check-slug parent-type :field "parent_type")))
         (parent-types-list (when parent-types (normalize-parent-types parent-types "parent_types")))
         (meta-kind (and meta-kind (as-vocab 'meta-kind meta-kind "meta_kind")))
         (specs (mapcar #'parse-predicate-spec (as-list expected-predicates))))
    (with-cluster-transaction (kb cluster-id state :retry-on-stale (null expected-version))
      (check-revision-mutable kb (state-cluster state))
      (check-expected-version state expected-version)
      (let* ((wm (state-wm state))
             (existing (wm-schema-card wm type))
             (merged-multi (if parent-types-list
                               (remove-duplicates
                                (append (when parent-type (list parent-type)) parent-types-list)
                                :test #'string= :from-end t)
                               (and existing (schema-card-parent-type-slugs existing))))
             (eff-parent-single (cond (parent-type parent-type)
                                      (parent-types-list (first merged-multi))
                                      (t (and existing (schema-card-parent-type-slug existing)))))
             (eff-all-parents (remove-duplicates
                               (if eff-parent-single
                                   (cons eff-parent-single merged-multi)
                                   (copy-list merged-multi))
                               :test #'string= :from-end t))
             (changeset (make-changeset :cluster-id cluster-id :expected-version (state-version state)
                                        :agent-id agent-id))
             (now (now-timestamp)))
        (check-schema-parent-cycles wm type eff-all-parents
                                    (if parent-types-list "parent_types" "parent_type"))
        (dolist (spec specs)
          (let ((definition (wm-predicate-def wm (getf spec :slug))))
            (changeset-upsert changeset
                              (build-predicate-def cluster-id spec definition :update-p nil))))
        (changeset-upsert changeset
                          (make-instance 'schema-card
                                         :cluster-id cluster-id :type-slug type
                                         :parent-type-slug eff-parent-single
                                         :parent-type-slugs merged-multi
                                         :meta-kind (or meta-kind (if existing (schema-card-meta-kind existing) :general))
                                         :expected-predicates
                                         (sort (remove-duplicates
                                                (append (and existing (schema-card-expected-predicates existing))
                                                        (mapcar (lambda (spec) (getf spec :slug)) specs))
                                                :test #'string=)
                                               #'string<)
                                         :updated-at now))
        (let ((new-state (commit-to-state kb state changeset)))
          (list :type type
                :inherited-expected (wm-expected-predicates (state-wm new-state) type)
                :cluster-version (state-version new-state)))))))

;;; Schema evolution: update_type (with optional dry-run :preview)

(defun predicate-def-diff-json (old new)
  (cond
    ((null old)
     (json-object "slug" (predicate-def-slug new)
                  "action" "added"
                  "changes" (record->json new)))
    ((string= (json-string (record->json old)) (json-string (record->json new)))
     nil)
    (t
     (let ((old-j (record->json old))
           (new-j (record->json new))
           (changes (json-object)))
       (maphash (lambda (k nv)
                  (let ((ov (gethash k old-j)))
                    (unless (string= (json-string ov) (json-string nv))
                      (setf (gethash k changes) (json-object "from" ov "to" nv)))))
                new-j)
       (json-object "slug" (predicate-def-slug new)
                    "action" "modified"
                    "changes" changes)))))

(defmethod update-type ((kb knowledge-base) (cluster string) type-slug
                        &rest args
                        &key expected-version parent-type parent-types meta-kind
                             expected-predicates remove-predicates predicates preview agent-id)
  (declare (ignore expected-version parent-type parent-types meta-kind
                   expected-predicates remove-predicates predicates preview agent-id))
  (apply #'update-type kb (find-cluster kb cluster) type-slug args))

(defmethod update-type ((kb knowledge-base) (cluster cluster) type-slug
                        &key expected-version
                             (parent-type nil parent-type-p)
                             (parent-types nil parent-types-p)
                             meta-kind
                             expected-predicates
                             remove-predicates
                             predicates
                             preview
                             agent-id)
  (let* ((cluster-id (cluster-id cluster))
         (type (check-slug type-slug :field "type"))
         (clean-parent-type (when (and parent-type-p parent-type (not (json-null-p parent-type)))
                              (check-slug parent-type :field "parent_type")))
         (clean-parent-types (when (and parent-types-p parent-types (not (json-null-p parent-types)))
                               (normalize-parent-types parent-types "parent_types")))
         (clean-meta-kind (when (and meta-kind (not (json-null-p meta-kind)))
                            (as-vocab 'meta-kind meta-kind "meta_kind")))
         (remove-slugs (mapcar (lambda (s) (check-slug s :field "remove_predicates"))
                               (as-list remove-predicates)))
         (add-expected-slugs '())
         (pdef-specs '()))
    ;; expected-predicates may contain bare slug strings OR predicate spec objects
    (dolist (item (as-list expected-predicates))
      (if (stringp item)
          (push (check-slug item :field "expected_predicates") add-expected-slugs)
          (let ((spec (parse-predicate-spec item :update-p t)))
            (push (getf spec :slug) add-expected-slugs)
            (push spec pdef-specs))))
    (dolist (item (as-list predicates))
      (push (parse-predicate-spec item :update-p t) pdef-specs))
    (setf add-expected-slugs (nreverse add-expected-slugs)
          pdef-specs (nreverse pdef-specs))
    (with-cluster-transaction (kb cluster-id state :retry-on-stale (and (not preview) (null expected-version)))
      (unless preview
        (check-revision-mutable kb (state-cluster state)))
      (check-expected-version state expected-version)
      (let* ((wm (state-wm state))
             (existing (or (wm-schema-card wm type)
                           (error 'not-found :kind "type" :id type
                                             :message (format nil "Schema card ~A does not exist in ~A."
                                                              type cluster-id))))
             (new-parent-single
               (cond (parent-types-p (or clean-parent-type (first clean-parent-types)))
                     (parent-type-p clean-parent-type)
                     (t (schema-card-parent-type-slug existing))))
             (new-parent-multi
               (cond (parent-types-p
                      (remove-duplicates
                       (append (when clean-parent-type (list clean-parent-type)) clean-parent-types)
                       :test #'string= :from-end t))
                     (parent-type-p nil)
                     (t (copy-list (schema-card-parent-type-slugs existing)))))
             (new-parents (remove-duplicates
                           (if new-parent-single
                               (cons new-parent-single new-parent-multi)
                               (copy-list new-parent-multi))
                           :test #'string= :from-end t))
             (old-parents (schema-card-parents existing))
             (new-meta (or clean-meta-kind (schema-card-meta-kind existing)))
             (old-expected (copy-list (schema-card-expected-predicates existing)))
             (new-expected (sort (remove-duplicates
                                  (set-difference (append old-expected add-expected-slugs)
                                                  remove-slugs :test #'string=)
                                  :test #'string=)
                                 #'string<))
             (added-preds (sort (set-difference new-expected old-expected :test #'string=) #'string<))
             (removed-preds (sort (set-difference old-expected new-expected :test #'string=) #'string<))
             (added-parents (sort (set-difference new-parents old-parents :test #'string=) #'string<))
             (removed-parents (sort (set-difference old-parents new-parents :test #'string=) #'string<))
             (evolved-pdefs '())
             (pred-changes '())
             (changed-pred-slugs (make-hash-table :test 'equal))
             (now (now-timestamp)))
        (check-schema-parent-cycles wm type new-parents
                                    (if parent-types-p "parent_types" "parent_type"))
        ;; Deduplicate predicate specs by slug (last wins) while building evolved predicate-defs
        (let ((by-slug (make-hash-table :test 'equal)))
          (dolist (spec pdef-specs)
            (let* ((slug (getf spec :slug))
                   (base (or (gethash slug by-slug) (wm-predicate-def wm slug)))
                   (evolved (build-predicate-def cluster-id spec base :update-p t)))
              (setf (gethash slug by-slug) evolved)))
          (dolist (slug (sort (alexandria:hash-table-keys by-slug) #'string<))
            (let* ((old-pd (wm-predicate-def wm slug))
                   (new-pd (gethash slug by-slug))
                   (delta (predicate-def-diff-json old-pd new-pd)))
              (push new-pd evolved-pdefs)
              (when delta
                (push delta pred-changes)
                (setf (gethash slug changed-pred-slugs) t)))))
        (setf evolved-pdefs (nreverse evolved-pdefs)
              pred-changes (nreverse pred-changes))
        (dolist (s added-preds) (setf (gethash s changed-pred-slugs) t))
        (dolist (s removed-preds) (setf (gethash s changed-pred-slugs) t))
        ;; Compute impact on entities and live facts
        (let* ((affected-ents (wm-entities-of-type wm type :include-subtypes t))
               (affected-fact-ids (make-hash-table :test 'equal))
               (sim-inherited
                 (sort (remove-duplicates
                        (append new-expected
                                (loop for p in new-parents
                                      append (wm-expected-predicates wm p)))
                        :test #'string=)
                       #'string<))
               (diff-json (json-object
                           "added_predicates" (coerce added-preds 'vector)
                           "removed_predicates" (coerce removed-preds 'vector)
                           "added_parents" (coerce added-parents 'vector)
                           "removed_parents" (coerce removed-parents 'vector)
                           "old_parents" (coerce old-parents 'vector)
                           "new_parents" (coerce new-parents 'vector)
                           "old_meta_kind" (vocab-string (schema-card-meta-kind existing))
                           "new_meta_kind" (vocab-string new-meta)
                           "predicate_changes" (coerce pred-changes 'vector))))
          (dolist (e affected-ents)
            (dolist (f (wm-facts-about wm (entity-qid e)))
              (setf (gethash (fact-id f) affected-fact-ids) t)))
          (maphash (lambda (pslug v)
                     (declare (ignore v))
                     (dolist (f (wm-facts-with-predicate wm pslug))
                       (setf (gethash (fact-id f) affected-fact-ids) t)))
                   changed-pred-slugs)
          (if preview
              (list :type type
                    :preview t
                    :applied :false
                    :diff diff-json
                    :affected-entities (length affected-ents)
                    :affected-facts (hash-table-count affected-fact-ids)
                    :inherited-expected sim-inherited
                    :cluster-version (state-version state))
              (let ((changeset (make-changeset :cluster-id cluster-id
                                               :expected-version (state-version state)
                                               :agent-id agent-id)))
                (dolist (pd evolved-pdefs)
                  (changeset-upsert changeset pd))
                (changeset-upsert changeset
                                  (make-instance 'schema-card
                                                 :cluster-id cluster-id :type-slug type
                                                 :parent-type-slug new-parent-single
                                                 :parent-type-slugs new-parent-multi
                                                 :meta-kind new-meta
                                                 :expected-predicates new-expected
                                                 :updated-at now))
                (changeset-insert changeset
                                  (make-instance 'event :id (make-uuid-v7) :cluster-id cluster-id
                                                        :kind :entity-defined :actor agent-id :created-at now
                                                        :payload (json-object "action" "update_type"
                                                                              "type" type
                                                                              "diff" diff-json
                                                                              "cluster_version" (1+ (state-version state)))))
                (let ((new-state (commit-to-state kb state changeset)))
                  (list :type type
                        :preview :false
                        :applied t
                        :diff diff-json
                        :affected-entities (length affected-ents)
                        :affected-facts (hash-table-count affected-fact-ids)
                        :inherited-expected (wm-expected-predicates (state-wm new-state) type)
                        :cluster-version (state-version new-state))))))))))
