(in-package #:cartulary.gateway)

(defun register-catalog-handlers (registry kb)
  "Register the five source-catalog tools. With NIL for KB, use the server context."
  (flet ((install (name function positional &rest keywords)
           (let ((schema (tool-output-schema (find-tool name :catalog))))
             (register-handler
              name
              (lambda (context arguments mode agent-id)
                (declare (ignore mode)) ; CALL-TOOL enforces mode and validates arguments.
                (let ((database (or kb context)))
                  (unless (typep database 'cartulary.engine:knowledge-base)
                    (error 'backend-error :backend "gateway" :message "No knowledge base configured."))
                  (let* ((args (append (loop for field in positional collect (gethash field arguments))
                                       (list :agent-id agent-id)
                                       (loop for key in keywords
                                             for field = (kebab->snake key)
                                             when (has-key-p arguments field)
                                               append (list key (gethash field arguments)))))
                         (result (result->json (apply function database (gethash "cluster" arguments) args))))
                    (handler-case (validate-arguments schema result "result")
                      (validation-error (e)
                        (error 'backend-error :backend "gateway" :cause name
                               :message (format nil "~A returned an invalid result: ~A" name e)))))))
              registry))))
    (install "seed_source_anchors" #'cartulary.engine:seed-source-anchors '("anchors"))
    (install "catalog_entity" #'cartulary.engine:catalog-entity nil
             :meta-kind :slug :canonical-name :aliases :summary :facets :relations :source-anchor-keys)
    (install "mark_anchor_out_of_scope" #'cartulary.engine:mark-anchor-out-of-scope '("anchor_keys" "rationale"))
    (install "resolve_competency_question" #'cartulary.engine:resolve-competency-question '("cq_code")
             :supporting-fact-ids :not-supported-rationale :source-anchor-keys)
    (install "check_catalog_gate" #'cartulary.engine:check-catalog-gate nil))
  registry)

(export 'register-catalog-handlers)

;; RUN-GATEWAY supplies its KB as the context and uses this default registry.
(register-catalog-handlers *tool-handlers* nil)
