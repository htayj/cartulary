(in-package #:cartulary.engine)

;;; Entity lifecycle & resolution: delete_entity, rename_entity, resolve_entity

;;; Entity soft-delete / tombstoning (delete_entity)

(defmethod delete-entity ((kb knowledge-base) (cluster string) qid
                          &rest args &key expected-version on-references agent-id reason)
  (declare (ignore expected-version on-references agent-id reason))
  (apply #'delete-entity kb (find-cluster kb cluster) qid args))

(defmethod delete-entity ((kb knowledge-base) (cluster cluster) qid
                          &key expected-version (on-references :reject) agent-id reason)
  (let* ((cluster-id (cluster-id cluster))
         (resolved-qid (resolve-ref qid cluster-id :field "qid"))
         (policy (as-vocab 'on-references-policy (or on-references :reject) "on_references")))
    (unless (string= (qid-cluster-id resolved-qid) cluster-id)
      (invalid "qid" "Entity ~A does not belong to cluster ~A." resolved-qid cluster-id))
    (with-cluster-transaction (kb cluster-id state :retry-on-stale (null expected-version))
      (check-revision-mutable kb (state-cluster state))
      (check-expected-version state expected-version)
      (let* ((wm (state-wm state))
             (jtms (state-jtms state))
             (entity (or (gethash resolved-qid (wm-entities wm))
                         (error 'entity-not-found :id resolved-qid
                                                  :message (format nil "Entity ~A does not exist in ~A."
                                                                   resolved-qid cluster-id)))))
        (when (entity-tombstoned-p entity)
          (invalid "qid" "Entity ~A is already tombstoned." resolved-qid))
        (let* ((live-refs (sort (remove-duplicates
                                 (append (wm-facts-about wm resolved-qid)
                                         (wm-facts-referencing wm resolved-qid))
                                 :key #'fact-id :test #'string=)
                                #'string< :key #'fact-id))
               (ref-ids (mapcar #'fact-id live-refs))
               (persisted-ref-ids (remove-if-not (lambda (fid) (wm-persisted-fact-p wm fid)) ref-ids))
               (now (now-timestamp))
               (changeset (make-changeset :cluster-id cluster-id
                                          :expected-version (state-version state)
                                          :agent-id agent-id))
               (cascaded '())
               (out-ids '()))
          (when live-refs
            (ecase policy
              (:reject
               (error 'entity-referenced
                      :qid resolved-qid
                      :referencing-fact-ids ref-ids
                      :message (format nil "Entity ~A is referenced by ~D live fact~:P."
                                       resolved-qid (length ref-ids))))
              (:retract
               (dolist (fid persisted-ref-ids)
                 (cartulary.jtms:retract-node jtms fid))
               (multiple-value-bind (updates oids)
                   (apply-jtms-retractions changeset wm jtms now)
                 (declare (ignore updates))
                 (setf out-ids oids
                       cascaded (sort (set-difference (copy-list out-ids) persisted-ref-ids :test #'string=)
                                      #'string<))))))
          (changeset-update changeset :entity-tombstone :qid resolved-qid :tombstoned t)
          (changeset-insert changeset
                            (make-instance 'event :id (make-uuid-v7) :cluster-id cluster-id
                                                  :kind :untell :actor agent-id :created-at now
                                                  :payload (json-object "action" "delete_entity"
                                                                        "qid" resolved-qid
                                                                        "on_references" (vocab-string policy)
                                                                        "retracted_facts" (coerce persisted-ref-ids 'vector)
                                                                        "cascaded" (coerce cascaded 'vector)
                                                                        "reason" (or reason "entity deleted")
                                                                        "cluster_version" (1+ (state-version state)))))
          (let ((new-state (commit-to-state kb state changeset)))
            (alexandria:when-let ((resolver (kb-resolver kb)))
              (index-cluster resolver (kb-backend kb) (state-snapshot new-state)))
            (list :deleted resolved-qid
                  :tombstoned t
                  :retracted-facts persisted-ref-ids
                  :cascaded cascaded
                  :cluster-version (state-version new-state))))))))

;;; Atomic entity rename cascade (rename_entity)

(defmethod rename-entity ((kb knowledge-base) (cluster string) old-slug new-slug
                          &rest args &key expected-version agent-id)
  (declare (ignore expected-version agent-id))
  (apply #'rename-entity kb (find-cluster kb cluster) old-slug new-slug args))

(defmethod rename-entity ((kb knowledge-base) (cluster cluster) old-slug new-slug
                          &key expected-version agent-id)
  (let* ((cluster-id (cluster-id cluster))
         (old-qid (resolve-ref old-slug cluster-id :field "old_slug"))
         (clean-old-slug (progn
                           (unless (string= (qid-cluster-id old-qid) cluster-id)
                             (invalid "old_slug" "Entity ~A does not belong to cluster ~A." old-qid cluster-id))
                           (qid-slug old-qid)))
         (clean-new-slug (check-slug new-slug :field "new_slug"))
         (new-qid (make-qid cluster-id clean-new-slug)))
    (when (string= clean-old-slug clean-new-slug)
      (invalid "new_slug" "New slug ~A is identical to old slug ~A." clean-new-slug clean-old-slug))
    (with-cluster-transaction (kb cluster-id state :retry-on-stale (null expected-version))
      (check-revision-mutable kb (state-cluster state))
      (check-expected-version state expected-version)
      (let* ((wm (state-wm state))
             (snap (state-snapshot state))
             (old-entity (or (gethash old-qid (wm-entities wm))
                             (error 'entity-not-found :id old-qid
                                                      :message (format nil "Entity ~A does not exist in ~A."
                                                                       old-qid cluster-id)))))
        (when (gethash new-qid (wm-entities wm))
          (error 'duplicate-entity :field "new_slug" :existing-qid new-qid
                                   :message (format nil "Entity ~A already exists in ~A." new-qid cluster-id)))
        (let* ((new-aliases (sort (remove-duplicates
                                   (cons clean-old-slug (copy-list (entity-aliases old-entity)))
                                   :test #'string=)
                                  #'string<))
               (updated-facts
                 (count-if (lambda (f)
                             (or (string= (fact-subject f) old-qid)
                                 (and (entity-object-p (fact-object f))
                                      (string= (object-qid (fact-object f)) old-qid))))
                           (snapshot-facts snap)))
               (updated-alignments
                 (count-if (lambda (al)
                             (or (string= (alignment-left-qid al) old-qid)
                                 (string= (alignment-right-qid al) old-qid)
                                 (member old-qid (alignment-distinguishing-invariant-qids al) :test #'string=)))
                           (snapshot-alignments snap)))
               (now (now-timestamp))
               (changeset (make-changeset :cluster-id cluster-id
                                          :expected-version (state-version state)
                                          :agent-id agent-id)))
          (changeset-update changeset :entity-rename
                            :old-qid old-qid
                            :new-qid new-qid
                            :new-slug clean-new-slug
                            :aliases new-aliases)
          (changeset-insert changeset
                            (make-instance 'event :id (make-uuid-v7) :cluster-id cluster-id
                                                  :kind :entity-defined :actor agent-id :created-at now
                                                  :payload (json-object "action" "rename_entity"
                                                                        "old_qid" old-qid
                                                                        "new_qid" new-qid
                                                                        "updated_facts" updated-facts
                                                                        "updated_alignments" updated-alignments
                                                                        "cluster_version" (1+ (state-version state)))))
          (let ((new-state (commit-to-state kb state changeset)))
            (alexandria:when-let ((resolver (kb-resolver kb)))
              (index-cluster resolver (kb-backend kb) (state-snapshot new-state)))
            (list :old-qid old-qid
                  :new-qid new-qid
                  :entity (gethash new-qid (wm-entities (state-wm new-state)))
                  :updated-facts updated-facts
                  :updated-alignments updated-alignments
                  :cluster-version (state-version new-state))))))))

;;; Entity resolution (resolve_entity)

(defun resolve-entity (kb cluster-id name &key aliases type limit include-tombstoned)
  "Exact normalized match first, then the resolver's ranked fuzzy candidates.
Excludes tombstoned entities by default unless INCLUDE-TOMBSTONED is true.
→ (:exact qid-or-:null :candidates :resolver :degraded)."
  (let ((limit (or limit 5))
        (aliases (as-list aliases)))
    (with-cluster-lock (kb cluster-id)
      (let* ((state (ensure-cluster-state kb cluster-id))
             (wm (state-wm state))
             (exact (exact-matches state (cons name aliases) :include-tombstoned include-tombstoned))
             (resolver (kb-resolver kb))
             (tomb-count (if include-tombstoned
                             0
                             (loop for e being the hash-values of (wm-entities wm)
                                   count (entity-tombstoned-p e)))))
        (multiple-value-bind (candidates degraded)
            (if resolver
                (resolve-candidates resolver cluster-id name :aliases aliases :type-slug type
                                    :limit (+ limit (length exact) tomb-count))
                (values '() t))
          (let ((fuzzy (remove-if (lambda (candidate)
                                    (let ((cqid (candidate-qid candidate)))
                                      (or (member cqid exact :test #'string=)
                                          (and (not include-tombstoned)
                                               (let ((ent (gethash cqid (wm-entities wm))))
                                                 (and ent (entity-tombstoned-p ent)))))))
                                  candidates)))
            (list :exact (or (first exact) :null)
                  :candidates (subseq fuzzy 0 (min limit (length fuzzy)))
                  :resolver (if resolver (resolver-name resolver) "lexical")
                  :degraded (if degraded t :false))))))))
