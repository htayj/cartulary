(in-package #:cartulary.gateway)

(defun stream-wire-form (object)
  (typecase object
    (record object)
    (symbol (wire-form object))
    (cons (if (every (lambda (item) (typep item 'record)) object)
              object
              (mapcar #'stream-wire-form object)))
    (vector (if (stringp object) object (map 'vector #'stream-wire-form object)))
    (t (wire-form object))))

(defun baseline-result->json (plist)
  (if *defer-record-json*
      (let ((object (json-object)))
        (loop for (key value) on plist by #'cddr
              do (setf (gethash (kebab->snake key) object) (stream-wire-form value)))
        object)
      (result->json plist)))

(defun register-baseline-handlers (registry kb)
  "Install the baseline tool handlers in REGISTRY. With NIL for KB, use the
knowledge base supplied to START-SERVER as its context."
  (flet ((install (name function positional &rest keywords)
           (register-handler
            name
            (lambda (context arguments mode agent-id)
              (declare (ignore mode)) ; CALL-TOOL has checked visibility and the mode-specific schema.
              (let ((database (or kb context)))
                (unless (typep database 'cartulary.engine:knowledge-base)
                  (error 'backend-error :backend "gateway" :message "No knowledge base configured."))
                (baseline-result->json
                 (apply function database
                        (append (loop for key in positional collect (gethash key arguments))
                                (when (write-tool-p name) (list :agent-id agent-id))
                                ;; Preserve explicit false and let the engine default omitted keys.
                                (loop for key in keywords
                                      for (value present) = (multiple-value-list
                                                             (gethash (kebab->snake key) arguments))
                                      when present append (list key value)))))))
            registry)))
    (install "list_clusters" #'cartulary.engine:list-clusters nil :layer-kind)
    (install "create_cluster" #'cartulary.engine:create-cluster nil
             :id :description :layer-kind :prefix :imports :profile :cq-packs :allow-draft-imports)
    (install "resolve_entity" #'cartulary.engine:resolve-entity '("cluster" "name")
             :aliases :type :limit :include-tombstoned)
    (install "define_type" #'cartulary.engine:define-type '("cluster" "type")
             :parent-type :parent-types :meta-kind :expected-predicates :expected-version)
    (install "tell" #'tell '("cluster" "facts")
             :entities :source-ref :source-anchor-keys :confidence :on-conflict :expected-version)
    (install "untell" #'untell '("cluster" "fact_id") :reason :expected-version)
    (install "mutate" #'mutate '("cluster")
             :expected-version :source-ref :source-anchor-keys :untells :entities :facts :on-conflict)
    (install "unjustify" #'unjustify '("cluster" "justification_id") :reason :expected-version)
    (install "ask" #'ask '("cluster" "pattern")
             :clauses :include-inferred :include-subtypes :include-retracted :include-tombstoned
             :include-imports :include-proofs :do-backward-rules :limit)
    (install "query" #'query '("cluster")
             :clauses :where :select :order-by :limit :offset :count-only
             :include-inferred :include-subtypes :include-imports :include-proofs
             :do-backward-rules :include-tombstoned)
    (install "list_all" #'list-all '("cluster" "type") :include-subtypes :only-incomplete :include-tombstoned)
    (install "get_frontier" #'get-frontier '("cluster"))
    (install "get_gaps" #'get-gaps '("cluster") :target :kinds)
    (install "explain" #'explain '("cluster" "fact_id"))
    (install "get_review_feed" #'cartulary.engine:get-review-feed nil :since :cluster :limit)
    (register-handler
     "import_cluster"
     (lambda (context arguments mode agent-id)
       (declare (ignore mode))
       (let ((database (or kb context)))
         (unless (typep database 'cartulary.engine:knowledge-base)
           (error 'backend-error :backend "gateway" :message "No knowledge base configured."))
         (let ((payload (or (gethash "data" arguments) (gethash "jsonl" arguments)))
               (extra (list :agent-id agent-id)))
           (multiple-value-bind (v p) (gethash "if_exists" arguments)
             (when p (setf extra (append extra (list :if-exists v)))))
           (multiple-value-bind (v p) (gethash "format" arguments)
             (when p (setf extra (append extra (list :format v)))))
           (baseline-result->json
            (apply #'import-cluster database (gethash "cluster" arguments) payload extra)))))
     registry)
    (install "define_rule" #'define-rule '("cluster" "name")
             :direction :importance :body :head :enabled :description :expected-version)
    (install "list_rules" #'list-rules '("cluster") :direction :enabled-only)
    (install "undefine_rule" #'undefine-rule '("cluster" "name") :expected-version)
    (install "delete_entity" #'delete-entity '("cluster" "qid")
             :on-references :reason :expected-version)
    (install "rename_entity" #'rename-entity '("cluster" "old_slug" "new_slug")
             :expected-version)
    (install "update_type" #'update-type '("cluster" "type")
             :parent-type :parent-types :meta-kind :expected-predicates
             :remove-predicates :predicates :preview :expected-version)
    (install "seed_source_anchors" #'cartulary.engine:seed-source-anchors '("cluster" "anchors"))
    (install "mark_anchor_out_of_scope" #'cartulary.engine:mark-anchor-out-of-scope '("cluster" "anchor_keys" "rationale")))
  registry)

(export 'register-baseline-handlers)

;; RUN-GATEWAY passes the KB as the acceptor context and uses the default registry.
;; GET /api/review-feed invokes the same tool. Export uses the acceptor's backend.
(register-baseline-handlers *tool-handlers* nil)
