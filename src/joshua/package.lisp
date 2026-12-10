(defpackage #:cartulary.joshua
  (:use #:cl)
  (:local-nicknames (#:core #:cartulary.core)
                    (#:engine #:cartulary.engine)
                    (#:jtms #:cartulary.jtms)
                    (#:ltms #:cartulary.ltms)
                    (#:mem #:cartulary.memory))
  (:export
   ;; Conditions
   #:joshua-error
   #:no-current-joshua-kb
   #:variables-not-allowed-error
   #:unsupported-operation-error
   #:joshua-contradiction
   ;; Truth values
   #:*true*
   #:*false*
   #:*unknown*
   #:*contradictory*
   ;; Bracket syntax & logic variables
   #:*joshua-readtable*
   #:enable-joshua-syntax
   #:disable-joshua-syntax
   #:with-joshua-syntax
   #:read-joshua-string
   #:logic-variable-p
   #:logic-variable-name
   #:anonymous-variable-p
   ;; Predications & derivations
   #:predication
   #:predication-maker
   #:predicationp
   #:predication-statement
   #:predication-predicate
   #:predication-args
   #:predication-truth-value
   #:predication-fact-id
   #:predication-in-database-p
   #:derivation
   #:ask-database-predication
   #:ask-query
   #:ask-truth-value
   #:ask-bindings
   #:ask-proof
   #:ask-source
   #:derivation-binding
   ;; Context
   #:*current-kb*
   #:*current-cluster*
   #:with-joshua-kb
   ;; Predicate models
   #:define-predicate
   #:default-predicate-model
   #:ltms-predicate-model
   #:no-variables-in-data-mixin
   ;; Protocol of Inference
   #:tell
   #:unjustify
   #:untell
   #:ask
   #:define-question
   #:undefine-question
   #:defrule
   #:undefrule
   #:list-rules
   #:explain
   #:current-justification
   #:all-justifications
   #:destructure-justification
   #:clear
   ;; LTMS helpers
   #:add-ltms-clause
   #:joshua-contradictions))
