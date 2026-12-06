(in-package #:cartulary.bench)

(defun gateway-client (url)
  "Return a (mode tool arguments actor) caller suitable for RECORD-CALL and REPLAY-SESSION."
  (lambda (mode name arguments actor)
    (handler-bind ((dex:http-request-failed #'dex:ignore-and-continue))
      (multiple-value-bind (body status)
          (dex:post (format nil "~A/api/tools/~A?mode=~A" (string-right-trim "/" url)
                            (quri:url-encode name) (quri:url-encode mode))
                    :headers (acons "Content-Type" "application/json"
                                    (when actor (list (cons "X-Cartulary-Agent" actor))))
                    :content (json-string arguments) :read-timeout 120 :connect-timeout 5
                    :force-binary t :proxy nil)
        (values (parse-json body) status)))))

(defun benchmark-registry ()
  ;; Prefer installed gateway handlers. W2.2 is developed in parallel with this
  ;; harness; the narrow fallback exercises the same wire validation and engine.
  (let ((registry (alexandria:copy-hash-table gw::*tool-handlers*)))
    (unless (gw:lookup-handler "create_cluster" :general registry)
      (gw:register-handler "create_cluster"
        (lambda (kb args mode actor)
          (declare (ignore mode))
          (engine:create-cluster kb :id (gethash "id" args) :description (gethash "description" args)
                                 :layer-kind (gethash "layer_kind" args) :prefix (gethash "prefix" args)
                                 :imports (gethash "imports" args) :profile (gethash "profile" args)
                                 :cq-packs (gethash "cq_packs" args)
                                 :allow-draft-imports (gethash "allow_draft_imports" args) :agent-id actor))
        registry))
    (unless (gw:lookup-handler "tell" :general registry)
      (gw:register-handler "tell"
        (lambda (context args mode actor)
          (declare (ignore mode))
          (tell context (gethash "cluster" args) (gethash "facts" args)
                :agent-id actor :source-ref (gethash "source_ref" args)
                :entities (gethash "entities" args)
                :source-anchor-keys (gethash "source_anchor_keys" args)
                :confidence (gethash "confidence" args 1)
                :on-conflict (parse-vocab 'on-conflict-policy (gethash "on_conflict" args "dispute"))))
        registry))
    (unless (gw:lookup-handler "untell" :general registry)
      (gw:register-handler "untell"
        (lambda (context args mode actor)
          (declare (ignore mode))
          (untell context (gethash "cluster" args) (gethash "fact_id" args)
                  :agent-id actor :reason (gethash "reason" args)))
        registry))
    registry))

(defun benchmark-server (kb)
  (gw:start-server :port 0 :registry (benchmark-registry) :context kb :backend (engine:kb-backend kb)))

(defun worker-key (worker i) (format nil "worker-~D-tell-~D" worker i))

(defun concurrency-trial (kbs clients shared count &optional (shared-id "shared"))
  (let* ((clusters (loop for w below 4 collect (if shared shared-id (format nil "separate-~D" w))))
         (ids (remove-duplicates clusters :test #'equal))
         (errors (make-array 4 :initial-element nil))
         (gate (sb-thread:make-semaphore))
         (ready (sb-thread:make-semaphore))
         (before (reduce #'+ kbs :key #'engine:kb-retry-count)))
    (dolist (id ids) (make-bench-cluster (first kbs) id))
    ;; Pin independent caches to the same expected version before releasing the writers.
    (when shared (dolist (kb kbs) (engine:ensure-cluster-state kb shared-id)))
    (let ((threads
            (loop for id in clusters for w from 0
                  collect (let ((cluster id) (worker w) (client (nth (mod w (length clients)) clients)))
                            (bt:make-thread
                             (lambda ()
                               (sb-thread:signal-semaphore ready)
                               (sb-thread:wait-on-semaphore gate)
                               (handler-case
                                   (dotimes (i count)
                                     (multiple-value-bind (reply status)
                                         (funcall client "general" "tell"
                                                  (json-object "cluster" cluster "source_ref" "M3"
                                                               "facts" (vector (tell-fact "writer" (worker-key worker i))))
                                                  (format nil "worker-~D" worker))
                                       (unless (and (= status 200) (= 1 (length (gethash "fact_ids" reply))))
                                         (error "Tell failed, HTTP ~D: ~A" status (json-string reply)))))
                                 (error (e) (setf (aref errors worker) e)))))))))
      (dotimes (i 4) (sb-thread:wait-on-semaphore ready))
      (sb-thread:signal-semaphore gate 4)
      (mapc #'bt:join-thread threads))
    (loop for e across errors when e do (error e))
    (let ((keys (make-hash-table :test 'equal)) (fact-ids (make-hash-table :test 'equal)))
      (dolist (id ids)
        (dolist (fact (snapshot-facts (load-cluster-snapshot (engine:kb-backend (first kbs)) id)))
          (assert (and (eq :active (fact-status fact)) (equal "observation" (fact-predicate fact))))
          (assert (not (gethash (fact-id fact) fact-ids)))
          (setf (gethash (fact-id fact) fact-ids) t)
          (incf (gethash (list id (fact-asserted-by fact) (object-literal-value (fact-object fact))) keys 0))))
      (loop for cluster in clusters for worker from 0
            do (dotimes (i count)
                 (assert (= 1 (gethash (list cluster (format nil "worker-~D" worker) (worker-key worker i)) keys 0)))))
      (assert (= (* 4 count) (hash-table-count fact-ids)))
      (json-object "workers" 4 "kb_instances" (length kbs) "tells_per_worker" count "persisted_facts" (hash-table-count fact-ids)
                   "lost" 0 "duplicated" 0 "cas_retries" (- (reduce #'+ kbs :key #'engine:kb-retry-count) before)))))

(defun independent-kb-trial (backend count)
  ;; At most three peers can each win COUNT writes while one writer retries.
  (let ((kbs (loop repeat 4 collect (engine:make-kb :backend backend :resolver (bench-resolver nil)
                                                    :max-retries (* 3 count))))
        (servers nil))
    (unwind-protect
         (progn
           (dolist (kb kbs) (push (benchmark-server kb) servers))
           (let* ((clients (loop for server in (reverse servers)
                                 collect (gateway-client (format nil "http://127.0.0.1:~D" (gw:server-port server)))))
                  (result (concurrency-trial kbs clients t count "shared-multi-kb")))
             (assert (plusp (gethash "cas_retries" result)))
             result))
      (mapc #'gw:stop-server servers))))
