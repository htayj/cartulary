(in-package #:cartulary.gateway)

(defun register-catalog-handlers (registry kb)
  "Register the source-catalog tools. With NIL for KB, use the server context."
  (flet ((install (name function positional &rest keywords)
           (install-tool-handler registry kb name function (cons "cluster" positional)
                                 :keywords keywords :output-mode :catalog :defer-json nil)))
    (install "catalog_entity" #'cartulary.engine:catalog-entity nil
             :meta-kind :slug :canonical-name :aliases :summary :facets :relations :source-anchor-keys)
    (install "resolve_competency_question" #'cartulary.engine:resolve-competency-question '("cq_code")
             :supporting-fact-ids :not-supported-rationale :source-anchor-keys)
    (install "check_catalog_gate" #'cartulary.engine:check-catalog-gate nil))
  registry)

(export 'register-catalog-handlers)

;; RUN-GATEWAY supplies its KB as the context and uses this default registry.
(register-catalog-handlers *tool-handlers* nil)
