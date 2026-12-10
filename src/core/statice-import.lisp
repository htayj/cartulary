(in-package #:cartulary.core)

;;; Round-Trip Statice 466 (:reified-466) Logical Dump Parser -> CLUSTER-SNAPSHOT

(defstruct (statice-dump-index (:conc-name sdi-) (:copier nil))
  (cluster-row nil)
  (cluster-imports '() :type list)
  (card-rows '() :type list)
  (card-rid->slug (make-hash-table :test 'eql))
  (card-expected (make-hash-table :test 'eql))
  (pdef-rows '() :type list)
  (anchor-rows '() :type list)
  (anchor-rid->id (make-hash-table :test 'eql))
  (batch-anchors (make-hash-table :test 'eql))
  (entity-rows '() :type list)
  (ent-rid->qid (make-hash-table :test 'eql))
  (ent-aliases (make-hash-table :test 'eql))
  (fact-rows '() :type list)
  (fact-rid->id (make-hash-table :test 'eql))
  (just-rows '() :type list)
  (just-ants (make-hash-table :test 'eql)))

(defun index-statice-dump-forms (forms)
  "Index (:RELATION-DATA ...) rows from parsed S-expression FORMS into a STATICE-DUMP-INDEX."
  (let ((idx (make-statice-dump-index)))
    (dolist (form forms idx)
      (when (and (consp form) (eq (first form) :relation-data))
        (let ((rel (second form))
              (vals (fourth form)))
          (when (and (stringp rel) (listp vals))
            (cond
              ((string= rel "NH-CLUSTER")
               (setf (sdi-cluster-row idx) vals))
              ((string= rel "%$NH-CLUSTER-IMPORTS")
               (when (stringp (second vals)) (push (second vals) (sdi-cluster-imports idx))))
              ((string= rel "NH-SCHEMA-CARD")
               (push vals (sdi-card-rows idx))
               (setf (gethash (first vals) (sdi-card-rid->slug idx)) (second vals)))
              ((string= rel "%$NH-SCHEMA-CARD-EXPECTED-PREDICATES")
               (push (second vals) (gethash (first vals) (sdi-card-expected idx))))
              ((string= rel "NH-PREDICATE-DEF")
               (push vals (sdi-pdef-rows idx)))
              ((string= rel "NH-SOURCE-ANCHOR")
               (push vals (sdi-anchor-rows idx))
               (setf (gethash (first vals) (sdi-anchor-rid->id idx)) (second vals)))
              ((string= rel "%$NH-ANCHOR-BATCH-ANCHORS")
               (push (second vals) (gethash (first vals) (sdi-batch-anchors idx))))
              ((string= rel "NH-ENTITY")
               (push vals (sdi-entity-rows idx))
               (setf (gethash (first vals) (sdi-ent-rid->qid idx)) (second vals)))
              ((string= rel "%$NH-ENTITY-ALIASES")
               (push (second vals) (gethash (first vals) (sdi-ent-aliases idx))))
              ((string= rel "NH-FACT")
               (push vals (sdi-fact-rows idx))
               (setf (gethash (first vals) (sdi-fact-rid->id idx)) (second vals)))
              ((string= rel "NH-JUSTIFICATION")
               (push vals (sdi-just-rows idx)))
              ((string= rel "%$NH-JUSTIFICATION-ANTECEDENTS")
               (push (second vals) (gethash (first vals) (sdi-just-ants idx)))))))))))

(defun statice-reconstruct-object (obj-kind obj-ent-rid obj-str obj-int obj-bool obj-absent obj-dt ent-rid->qid)
  "Reconstruct a Cartulary OBJECT-REF from NH-FACT relation-data columns."
  (cond
    ((or (equal obj-kind "absent") (eq obj-absent t))
     (make-absent-object))
    ((equal obj-kind "entity")
     (let ((qid (gethash obj-ent-rid ent-rid->qid)))
       (unless qid
         (invalid "statice-dump" "NH-FACT references unknown object entity rid ~S." obj-ent-rid))
       (make-entity-object qid)))
    ((equal obj-kind "literal:integer")
     (make-literal-object obj-int :integer))
    ((equal obj-kind "literal:boolean")
     (make-literal-object (and obj-bool (not (eq obj-bool :statice-null)) t) :boolean))
    ((equal obj-kind "literal:decimal")
     (let ((num (if (stringp obj-str)
                    (multiple-value-bind (n ok) (sexp-parse-number obj-str)
                      (if ok n (invalid "statice-dump" "Invalid decimal literal ~S." obj-str)))
                    obj-int)))
       (make-literal-object num :decimal)))
    ((equal obj-kind "literal:string")
     (make-literal-object (or obj-str "") :string))
    ((equal obj-kind "literal:date")
     (make-literal-object (or obj-str "") :date))
    ((equal obj-kind "literal:json")
     (make-literal-object (if (stringp obj-str) (parse-json obj-str) obj-str) :json))
    (t
     (let ((dt (when (and (stringp obj-dt) (plusp (length obj-dt)))
                 (ignore-errors (parse-vocab 'literal-datatype obj-dt)))))
       (cond ((eq dt :integer) (make-literal-object obj-int :integer))
             ((eq dt :boolean) (make-literal-object (and obj-bool (not (eq obj-bool :statice-null)) t) :boolean))
             ((eq dt :json) (make-literal-object (if (stringp obj-str) (parse-json obj-str) obj-str) :json))
             (t (make-literal-object (or obj-str "") dt)))))))

(defun decode-statice-cluster (idx)
  (let ((row (sdi-cluster-row idx)))
    (unless row
      (invalid "statice-dump" "Statice dump does not contain an NH-CLUSTER relation-data row."))
    (destructuring-bind (crid cid prefix layer-str gate-str desc version last-commit parent-rev created-at) row
      (declare (ignore crid))
      (make-cluster-instance
       :layer-kind (parse-vocab 'layer-kind (or layer-str "general") :field "layer_kind")
       :id (check-cluster-id cid :field "cluster")
       :prefix prefix
       :gate-status (parse-vocab 'gate-status (or gate-str "draft") :field "gate_status")
       :description desc
       :version (if (integerp version) (max 1 version) 1)
       :last-commit last-commit
       :parent-revision-id parent-rev
       :imported-cluster-ids (sort (remove-duplicates (copy-list (sdi-cluster-imports idx)) :test #'string=) #'string<)
       :created-at created-at))))

(defun decode-statice-schema-cards (idx cid)
  (loop for row in (reverse (sdi-card-rows idx))
        collect (destructuring-bind (rid type-slug crid2 mk-str parent-rid updated-at) row
                  (declare (ignore crid2))
                  (make-instance 'schema-card
                                 :cluster-id cid
                                 :type-slug type-slug
                                 :parent-type-slug (when (and (integerp parent-rid) (plusp parent-rid))
                                                     (gethash parent-rid (sdi-card-rid->slug idx)))
                                 :meta-kind (parse-vocab 'meta-kind (or mk-str "general") :field "meta_kind")
                                 :expected-predicates (sort (remove-duplicates
                                                             (copy-list (gethash rid (sdi-card-expected idx)))
                                                             :test #'string=)
                                                            #'string<)
                                 :updated-at updated-at))))

(defun decode-statice-predicate-defs (idx cid)
  (loop for row in (reverse (sdi-pdef-rows idx))
        when (eq (fourth row) t) ; declared-p = T
        collect (destructuring-bind (rid slug crid2 declared-p vk-str card-str pdesc inv-slug) row
                  (declare (ignore rid crid2 declared-p))
                  (make-instance 'predicate-def
                                 :cluster-id cid
                                 :slug slug
                                 :value-kind (parse-vocab 'value-kind (or vk-str "entity") :field "value_kind")
                                 :cardinality (parse-vocab 'cardinality (or card-str "multi") :field "cardinality")
                                 :description pdesc
                                 :inverse-slug inv-slug))))

(defun decode-statice-anchors (idx cid)
  (loop for row in (reverse (sdi-anchor-rows idx))
        collect (destructuring-bind (rid aid akey crid2 kind-str loc title cov-str rat) row
                  (declare (ignore rid crid2))
                  (make-instance 'source-anchor
                                 :id aid
                                 :cluster-id cid
                                 :anchor-key akey
                                 :kind (parse-vocab 'anchor-kind kind-str :field "kind")
                                 :locator loc
                                 :title title
                                 :coverage-status (parse-vocab 'coverage-status (or cov-str "uncataloged")
                                                               :field "coverage_status")
                                 :scope-rationale rat))))

(defun decode-statice-entities (idx cid)
  (loop for row in (reverse (sdi-entity-rows idx))
        for qid = (second row)
        ;; Only include own-cluster entities in snapshot-entities; external stubs stay in ent-rid->qid
        when (and (valid-qid-p qid) (string= (qid-cluster-id qid) cid))
        collect (destructuring-bind (rid eqid eslug crid2 cname etype card-rid mk-str summary is-stub cat cby) row
                  (declare (ignore eqid crid2 card-rid))
                  (make-entity :cluster-id cid
                               :slug eslug
                               :canonical-name cname
                               :aliases (sort (remove-duplicates
                                               (copy-list (gethash rid (sdi-ent-aliases idx)))
                                               :test #'string=)
                                              #'string<)
                               :summary summary
                               :type-slug etype
                               :meta-kind (parse-vocab 'meta-kind (or mk-str "general") :field "meta_kind")
                               :stub-p (eq is-stub t)
                               :created-by cby
                               :created-at cat))))

(defun decode-statice-facts-and-justifications (idx cid)
  "Decode NH-JUSTIFICATION and NH-FACT rows (including inlined justifications).
Returns (values facts justifications)."
  (let ((explicit-just-ids (make-hash-table :test 'equal))
        (justifications '())
        (facts '())
        (fact-rid->id (sdi-fact-rid->id idx))
        (ent-rid->qid (sdi-ent-rid->qid idx))
        (anchor-rid->id (sdi-anchor-rid->id idx)))
    ;; Parse explicit NH-JUSTIFICATION rows first
    (dolist (row (reverse (sdi-just-rows idx)))
      (destructuring-bind (rid jid frid sup-str rname detail-str cat) row
        (let ((fid (gethash frid fact-rid->id)))
          (when fid
            (setf (gethash jid explicit-just-ids) t)
            (let ((ants (sort (remove nil (mapcar (lambda (arid) (gethash arid fact-rid->id))
                                                  (gethash rid (sdi-just-ants idx))))
                              #'string<)))
              (push (make-instance 'justification
                                   :id jid
                                   :fact-id fid
                                   :support (parse-vocab 'support-type sup-str :field "support")
                                   :rule-name rname
                                   :antecedents ants
                                   :detail (when (and (stringp detail-str) (plusp (length detail-str)))
                                             (parse-json detail-str))
                                   :created-at cat)
                    justifications))))))
    ;; Parse NH-FACT rows and reconstruct any inlined justifications
    (dolist (row (reverse (sdi-fact-rows idx)))
      (destructuring-bind (rid fid crid2 subj-rid pred pdef-rid obj-kind obj-ent-rid
                           obj-str obj-int obj-bool obj-absent obj-dt obj-disp
                           status-str conf sref aby cat rat rcause batch-rid inl-jid inl-jsup)
          row
        (declare (ignore rid crid2 pdef-rid obj-disp))
        (let* ((subj-qid (or (gethash subj-rid ent-rid->qid)
                             (invalid "statice-dump" "NH-FACT ~A references unknown subject rid ~S." fid subj-rid)))
               (obj (statice-reconstruct-object obj-kind obj-ent-rid obj-str obj-int obj-bool obj-absent obj-dt ent-rid->qid))
               (aids (when (and (integerp batch-rid) (plusp batch-rid))
                       (sort (remove nil (mapcar (lambda (arid) (gethash arid anchor-rid->id))
                                                 (gethash batch-rid (sdi-batch-anchors idx))))
                             #'string<)))
               (eff-conf (if (realp conf) (min 1 (max 0 (if (= conf (round conf)) (round conf) conf))) 1)))
          (push (make-instance 'fact
                               :id fid
                               :cluster-id cid
                               :subject subj-qid
                               :predicate pred
                               :object obj
                               :status (parse-vocab 'fact-status (or status-str "active") :field "status")
                               :asserted-by aby
                               :source-ref sref
                               :anchor-ids aids
                               :confidence eff-conf
                               :created-at cat
                               :retracted-at rat
                               :retraction-cause rcause)
                facts)
          (when (and (stringp inl-jid) (not (gethash inl-jid explicit-just-ids)))
            (setf (gethash inl-jid explicit-just-ids) t)
            (push (make-instance 'justification
                                 :id inl-jid
                                 :fact-id fid
                                 :support (parse-vocab 'support-type (or inl-jsup "source") :field "support")
                                 :detail (let ((d (json-object)))
                                           (when sref (setf (gethash "source_ref" d) sref))
                                           (when aby (setf (gethash "asserted_by" d) aby))
                                           (when aids (setf (gethash "anchor_ids" d) (coerce aids 'vector)))
                                           d)
                                 :created-at cat)
                  justifications)))))
    (values (nreverse facts) (nreverse justifications))))

(defun statice-dump->snapshot (source)
  "Parse a Cartulary Statice 466 (:reified-466) logical dump from string or stream SOURCE
back into a CLUSTER-SNAPSHOT."
  (let* ((idx (index-statice-dump-forms (read-sexp-forms source)))
         (cluster (decode-statice-cluster idx))
         (cid (cluster-id cluster)))
    (multiple-value-bind (facts justifications)
        (decode-statice-facts-and-justifications idx cid)
      (make-cluster-snapshot :cluster cluster
                             :entities (decode-statice-entities idx cid)
                             :facts facts
                             :justifications justifications
                             :schema-cards (decode-statice-schema-cards idx cid)
                             :predicate-defs (decode-statice-predicate-defs idx cid)
                             :anchors (decode-statice-anchors idx cid)))))
