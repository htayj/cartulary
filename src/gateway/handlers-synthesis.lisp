(in-package #:cartulary.gateway)

(defun synthesis-result-schema (name)
  (let ((schema (tool-output-schema (find-tool name :synthesize))))
    (if (string= name "diff_synthesis")
        ;; VALIDATE-ARGUMENTS applies "items" to every element, ignoring "prefixItems".
        ;; Both positions in a profile delta have the same nullable-number schema.
        ;; Keep the tuple's length bounds and validate every item against that schema.
        (let* ((properties (gethash "properties" schema))
               (delta (gethash "profile_delta" properties))
               (pair (gethash "additionalProperties" delta))
               (items (gethash "prefixItems" pair)))
          (with-keys schema "properties"
            (with-keys properties "profile_delta"
              (with-keys delta "additionalProperties" (with-keys pair "items" (aref items 0))))))
        schema)))

(defun register-synthesis-handlers (registry kb)
  "Install the synthesis tools, using the server context when KB is NIL."
  (flet ((install (name function positional &rest keywords)
           (let ((schema (synthesis-result-schema name)))
             (register-handler
              name
              (lambda (context arguments mode agent-id)
                (declare (ignore mode)) ; CALL-TOOL has checked visibility and input.
                (let ((database (or kb context)))
                  (unless (typep database 'cartulary.engine:knowledge-base)
                    (error 'backend-error :backend "gateway" :message "No knowledge base configured."))
                  (let* ((args (append (loop for field in positional collect (gethash field arguments))
                                       (when (write-tool-p name) (list :agent-id agent-id))
                                       (loop for key in keywords
                                             for field = (kebab->snake key)
                                             when (has-key-p arguments field)
                                               append (list key (gethash field arguments)))))
                         (result (result->json (apply function database args))))
                    (handler-case (validate-arguments schema result "result")
                      (validation-error (e)
                        (error 'backend-error :backend "gateway" :cause name
                               :message (format nil "~A returned an invalid result: ~A" name e)))))))
              registry))))
    (install "record_alignment" #'cartulary.engine:record-alignment '("synth_cluster")
             :left :right :alignment-rel :distinguishing-invariants :notes)
    (install "apply_derivation" #'cartulary.engine:apply-derivation '("synth_cluster")
             :operator :source-entities :rationale :target :targets :connects :by :until
             :reason :dropped-invariants :added-invariants :supersedes)
    (install "reweight_synthesis_profile" #'cartulary.engine:reweight-synthesis-profile '("synth_cluster")
             :profile-name :source-weights :design-axes)
    (install "diff_synthesis" #'cartulary.engine:diff-synthesis '("rev_a" "rev_b"))
    (install "suggest_merge" #'cartulary.engine:suggest-merge '("synth_cluster")))
  registry)

(export 'register-synthesis-handlers)

(register-synthesis-handlers *tool-handlers* nil)
