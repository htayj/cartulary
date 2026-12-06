(in-package #:cartulary.bench)

(defun start-embedder (directory)
  (let ((process (uiop:launch-program (list "python3" "-B" (namestring (project-file "embedder/server.py")))
                                      :output (merge-pathnames "embedder.log" directory) :error-output :output)))
    (handler-case
        (loop repeat 300
              unless (uiop:process-alive-p process) do (error "Benchmark embedder exited during startup.")
              when (ignore-errors
                     (equal "ok" (gethash "status" (parse-json
                                                   (dex:get (concatenate 'string (uiop:getenv "CARTULARY_EMBEDDER_URL")
                                                                         "/healthz")
                                                            :connect-timeout 1 :read-timeout 1 :proxy nil)))))
                return process
              do (sleep 1)
              finally (error "Benchmark embedder did not become ready within five minutes."))
      (error (e) (stop-embedder process) (error e)))))

(defun prepare-herdr (kb caller)
  (let ((session (project-file "fixtures/sessions/herdr-core.jsonl")))
    (if (probe-file session)
        (multiple-value-bind (calls gate advisory-differences)
            ;; The pilot recorded lexical hints at 0.50. Changing the cutoff
            ;; can remove boundary candidates; replay still checks all other fields.
            (let ((resolver (engine:kb-resolver kb)))
              (replay-session session caller
                              :resolver-varies (or (equal "embedding" (resolver-name resolver))
                                                   (/= 0.5d0 (cartulary.lexical:lexical-resolver-threshold resolver)))))
          (json-object "source" "fixtures/sessions/herdr-core.jsonl" "pilot_session_replayed" t
                       "calls" calls "final_gate" gate "advisory_differences" advisory-differences))
        ;; The corpus generator publishes the 36 reference operations independently of its query labels.
        (let* ((script (project-file "fixtures/dedup/build-corpus.py"))
               (methods (parse-json
                         (uiop:run-program
                          (list "python3" "-B" "-c"
                                "import json, runpy, sys; print(json.dumps(runpy.run_path(sys.argv[1])['HERDR_METHODS']))"
                                (namestring script)) :output :string)))
               (id "source/herdr-core")
               (cluster (make-instance 'source-catalog-cluster :id id))
               (entities (map 'list (lambda (method)
                                      (make-entity :cluster-id id :slug method :canonical-name method :meta-kind :operation))
                              methods)))
          (import-snapshot (engine:kb-backend kb) (make-cluster-snapshot :cluster cluster :entities entities))
          (json-object "source" "fixtures/dedup/build-corpus.py HERDR_METHODS"
                       "operations" (length entities) "pilot_session_replayed" nil)))))

(defun session-demo (client directory)
  (let* ((id "session-demo") (file (merge-pathnames "session.jsonl" directory))
         (fresh (cartulary.memory:make-memory-backend)))
    (with-open-file (out file :direction :output :if-exists :error :external-format :utf-8)
      (assert (= 200 (nth-value 1 (record-call out client "general" "create_cluster"
                                               (json-object "id" id "description" "Session replay" "layer_kind" "general")))))
      (multiple-value-bind (reply status)
          (record-call out client "general" "tell"
                       (json-object "cluster" id "facts" (vector (tell-fact "operator" "session"))
                                    "source_ref" "bake-off recorder"))
        (assert (= 200 status))
        (assert (= 200 (nth-value 1 (record-call out client "general" "untell"
                                                 (json-object "cluster" id "fact_id" (elt (gethash "fact_ids" reply) 0)
                                                              "reason" "session replay check")))))))
    (backend-open fresh)
    (unwind-protect
         (let ((target (engine:make-kb :backend fresh :resolver (bench-resolver nil))))
           (json-object "file" "session.jsonl" "matched_calls" (replay-session file target)))
      (backend-close fresh))))

(defun process-memory (pid)
  (let ((result (json-object)))
    (with-open-file (in (format nil "/proc/~D/smaps_rollup" pid))
      (loop for line = (read-line in nil) while line
            do (dolist (field '(("Rss:" . "rss_kib") ("Pss:" . "pss_kib")))
                 (when (alexandria:starts-with-subseq (car field) line)
                   (setf (gethash (cdr field) result)
                         (parse-integer line :start (length (car field)) :junk-allowed t))))))
    (assert (= 2 (hash-table-count result)))
    result))

(defun gateway-footprint ()
  ;; A separate production entry point excludes the fixture builder, benchmark
  ;; clients and their garbage from both measurements. Inherit this run's PG*.
  (let* ((process (uiop:launch-program
                   (list "env" "-u" "CARTULARY_PG_URL" "CARTULARY_BACKEND=postgres" "CARTULARY_RESOLVER=lexical"
                         "CARTULARY_BIND=127.0.0.1" "CARTULARY_PORT=0" (namestring (project-file "scripts/sbcl"))
                         "--non-interactive" "--eval" "(asdf:load-system \"cartulary/server\")"
                         "--eval" "(cartulary.gateway:main nil)")
                   :output :stream :error-output *error-output*))
         (pid (uiop:process-info-pid process)))
    (unwind-protect
         (let* ((port (loop for line = (read-line (uiop:process-info-output process) nil) while line
                            when (alexandria:starts-with-subseq "Cartulary listening on " line)
                              return (parse-integer line :start (1+ (position #\: line :from-end t)))
                            finally (error "Gateway exited before listening.")))
                (idle (process-memory pid))
                (client (gateway-client (format nil "http://127.0.0.1:~D" port))))
           (multiple-value-bind (reply status)
               (funcall client "general" "resolve_entity" (json-object "cluster" "scaled-computing" "name" "DEC") "M6")
             (assert (and (= status 200) (equal "scaled-computing#dec" (gethash "exact" reply)))))
           (json-object "idle" idle "loaded_1k" (process-memory pid)))
      (when (uiop:process-alive-p process) (uiop:terminate-process process))
      (uiop:wait-process process)
      (close (uiop:process-info-output process)))))

(defun write-summary (path report)
  (let* ((loads (gethash "loads" (gethash "M1" report))) (save (gethash "M2" report))
         (trials (gethash "M3" report)) (dedup (gethash "M4" report)) (diff (gethash "M5" report))
         (ops (gethash "M8" report)) (artifacts (gethash "artifacts" report)))
    (with-open-file (out path :direction :output :if-exists :error :external-format :utf-8)
      (format out "# Cartulary bake-off ~A~%~%~A backend with the ~A resolver. ~A cold loads per fixture.~%~%"
              (gethash "combo" report) (gethash "backend" report) (gethash "resolver" report) (gethash "runs" report))
      (format out "| Workload | Samples | p50 ms | p95 ms |~%|---|---:|---:|---:|~%")
      (flet ((row (name latency)
               (format out "| ~A | ~D | ~,3F | ~,3F |~%" name (gethash "n" latency)
                       (gethash "p50_ms" latency) (gethash "p95_ms" latency))))
        (loop for load across loads do (row (format nil "Cold load, ~D entities, ~D justifications"
                                                   (gethash "entities" load) (gethash "justifications" load))
                                            (gethash "latency" load)))
        (row "Tell, ten facts" (gethash "tell_latency" save))
        (row "Dedup, held-out queries" (gethash "latency" dedup))
        (when (gethash "entity_embedding_latency" ops) (row "Embed one entity" (gethash "entity_embedding_latency" ops))))
      (format out "~%Bulk commit of ~D entities and ~D facts took ~,2F ms.~%~%"
              (gethash "bulk_entities" save) (gethash "bulk_facts" save) (gethash "bulk_commit_ms" save))
      (dolist (name (remove-if-not (lambda (key) (gethash key trials)) '("shared" "separate" "multi_kb")))
        (let ((trial (gethash name trials)))
          (format out "Four workers, ~D KB(s), ~A trial, persisted ~D facts with ~D missing, ~D duplicated and ~D CAS retries.~%~%"
                  (gethash "kb_instances" trial) name (gethash "persisted_facts" trial) (gethash "lost" trial)
                  (gethash "duplicated" trial) (gethash "cas_retries" trial))))
      (format out "At the dev-selected threshold of ~,2F, the ~D test queries gave syntactic recall@5 ~,3F, semantic recall@5 ~,3F, top-1 precision ~,3F and false-positive rate ~,3F.~%~%Herdr candidate data came from ~A.~%~%"
              (gethash "threshold" dedup) (gethash "queries" dedup) (gethash "syntactic_recall_at_5" dedup)
              (gethash "semantic_recall_at_5" dedup) (gethash "top_1_precision" dedup)
              (gethash "false_positive_rate" dedup) (gethash "source" (gethash "herdr_input" report)))
      (dolist (format '("jsonl" "trig"))
        (let ((patch (gethash format diff)))
          (format out "The ~A export changed ~D lines (+~D / −~D). [Unified diff](~A/~A)~%~%"
                  format (gethash "changed_lines" patch) (gethash "added" patch) (gethash "removed" patch)
                  artifacts (gethash "patch" patch))))
      (alexandria:when-let ((memory (gethash "gateway_memory" report)))
        (dolist (stage '("idle" "loaded_1k"))
          (let ((sample (gethash stage memory)))
            (format out "Gateway (~A): ~D KiB RSS, ~D KiB PSS.~%~%"
                    stage (gethash "rss_kib" sample) (gethash "pss_kib" sample)))))
      (if (gethash "rss_kib" ops)
          (format out "The embedder used ~D KiB RSS. Stopping it returned degraded=true.~%" (gethash "rss_kib" ops))
          (format out "M8 applies to embedding combinations only.~%")))))

(defun run-bakeoff (combo runs &key smoke)
  "Run against an empty disposable backend. RUNS controls cold-load and single-embedding sample counts."
  (unless (and (typep runs '(integer 1)) (member combo '("smoke" "1A3A" "1A3B" "1B3A" "1B3B") :test #'equal))
    (error "Invalid bake-off combo or run count."))
  (let* ((embedding (member combo '("1A3B" "1B3B") :test #'equal))
         (backend-name (cond ((equal combo "smoke") "memory") ((char= (char combo 1) #\A) "postgres") (t "oxigraph")))
         (backend (cond ((equal backend-name "memory") (cartulary.memory:make-memory-backend))
                        ((equal backend-name "postgres") (cartulary.postgres:make-postgres-backend))
                        (t (cartulary.oxigraph:make-oxigraph-backend))))
         (kb (engine:make-kb :backend backend :resolver (bench-resolver embedding)))
         (stem (format nil "~A-~A" combo (make-uuid-v7)))
         (root (project-file "bench/out/"))
         (directory (merge-pathnames (format nil "~A/" stem) root))
         (json (merge-pathnames (format nil "~A.json" stem) root))
         (report (json-object "combo" combo "runs" runs "workload" (if smoke "smoke" "full") "backend" backend-name
                              "resolver" (resolver-name (engine:kb-resolver kb)) "artifacts" stem
                              "fallback_handlers" (coerce (remove-if (lambda (name) (gw:lookup-handler name :general))
                                                                     '("create_cluster" "tell" "untell")) 'vector)))
         (process nil) (server nil))
    (ensure-directories-exist directory)
    (unwind-protect
         (progn
           (backend-open backend)
           (when (list-cluster-records backend) (error "Bake-off needs an empty backend."))
           (when embedding (setf process (start-embedder directory)))
           (setf server (benchmark-server kb))
           (let ((client (gateway-client (format nil "http://127.0.0.1:~D" (gw:server-port server))))
                 (writes (if smoke 2 200)))
             (multiple-value-bind (load save) (load-save kb runs writes)
               (setf (gethash "M1" report) load (gethash "M2" report) save))
             (setf (gethash "M3" report) (json-object "shared" (concurrency-trial (list kb) (list client) t writes)
                                                       "separate" (concurrency-trial (list kb) (list client) nil writes))
                   (gethash "herdr_input" report) (prepare-herdr kb client)
                   (gethash "M4" report) (dedup kb)
                   (gethash "M5" report) (diffability backend directory)
                   (gethash "replay" report) (session-demo client directory))
             (when (equal combo "1A3A")
               (setf (gethash "multi_kb" (gethash "M3" report)) (independent-kb-trial backend writes)
                     (gethash "gateway_memory" report) (gateway-footprint)))
             (when embedding (setf (gethash "M4_union" report) (dedup kb :union t)))
             (setf (gethash "M8" report)
                   (if embedding (embedding-ops kb process runs) (json-object "applicable" nil))))
           (write-summary (merge-pathnames (format nil "~A.md" stem) root) report)
           (with-open-file (out json :direction :output :if-exists :error :external-format :utf-8)
             (write-line (json-string report) out))
           (format t "~&Wrote ~A~%" (truename json))
           report)
      (when server (gw:stop-server server))
      (when (and process (uiop:process-alive-p process)) (stop-embedder process))
      (backend-close backend))))
