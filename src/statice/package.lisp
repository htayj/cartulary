(defpackage #:cartulary.statice
  (:use #:cl)
  (:local-nicknames (#:core #:cartulary.core)
                    (#:engine #:cartulary.engine)
                    (#:mem #:cartulary.memory))
  (:export
   ;; Conditions
   #:statice-error
   #:no-current-database
   #:database-terminated
   #:schema-not-loaded
   #:database-already-exists
   #:wrong-type-entity
   #:wrong-type-value
   #:no-function-named
   #:read-only-attribute
   #:no-nulls-violation
   #:unique-violation
   #:entity-not-found-in-set
   #:entity-referenced-error
   #:restartable-transaction-abort
   #:transaction-retry-limit-exceeded
   #:read-only-transaction-error
   ;; Database context & lifecycle
   #:statice-database
   #:*current-database*
   #:*default-kb*
   #:database-kb
   #:database-cluster-id
   #:database-schema-name
   #:database-pathname
   #:database-terminated-p
   #:make-database
   #:open-database
   #:with-database
   #:with-current-database
   #:current-database
   #:terminate-database
   ;; Schema & entity-type macros & inspection
   #:define-schema
   #:define-entity-type
   #:update-schema
   #:set-of
   #:get-template-schema
   #:get-template-entity-type
   #:get-real-schema
   #:get-real-schema-name
   #:schema-name
   #:schema-types
   #:type-name
   #:type-parent-names
   #:type-attributes
   #:attribute-name
   #:attribute-function-name
   #:attribute-value-type
   #:attribute-value-is-set
   #:attribute-unique
   #:attribute-read-only
   #:attribute-no-nulls
   #:attribute-inverse-function-name
   ;; Handle class & entity operations
   #:statice-handle
   #:make-entity
   #:delete-entity
   #:entity-type-of
   #:entity-qid
   #:attribute-value
   #:set-attribute-value
   #:attribute-value-null-p
   #:set-attribute-value-to-null
   #:inverse-attribute-value
   #:add-to-set
   #:delete-from-set
   #:add-to-set*
   #:delete-from-set*
   ;; Transactions
   #:*current-tx*
   #:*restart-testing*
   #:with-transaction
   ;; Queries
   #:ascending
   #:descending
   #:for-each
   #:for-each*
   #:count-entities*
   ;; Interchange
   #:dump-database
   #:restore-database))
