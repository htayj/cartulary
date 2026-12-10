(in-package #:cartulary.statice)

(define-condition statice-error (error)
  ((message :initarg :message :initform nil :reader statice-error-message))
  (:report (lambda (c stream)
             (format stream "~A~@[: ~A~]" (type-of c) (statice-error-message c)))))

(define-condition no-current-database (statice-error) ()
  (:default-initargs :message "No current Statice database is bound."))

(define-condition database-terminated (statice-error)
  ((database :initarg :database :initform nil :reader database-terminated-database)))

(define-condition schema-not-loaded (statice-error)
  ((schema-name :initarg :schema-name :initform nil :reader schema-not-loaded-name)))

(define-condition database-already-exists (statice-error)
  ((pathname :initarg :pathname :initform nil :reader database-already-exists-pathname)))

(define-condition wrong-type-entity (statice-error)
  ((entity :initarg :entity :initform nil :reader wrong-type-entity-entity)
   (expected-type :initarg :expected-type :initform nil :reader wrong-type-entity-expected-type)
   (actual-type :initarg :actual-type :initform nil :reader wrong-type-entity-actual-type)))

(define-condition wrong-type-value (statice-error)
  ((attribute :initarg :attribute :initform nil :reader wrong-type-value-attribute)
   (expected-type :initarg :expected-type :initform nil :reader wrong-type-value-expected-type)
   (value :initarg :value :initform nil :reader wrong-type-value-value)))

(define-condition no-function-named (statice-error)
  ((name :initarg :name :initform nil :reader no-function-named-name)
   (entity-type :initarg :entity-type :initform nil :reader no-function-named-entity-type)))

(define-condition read-only-attribute (statice-error)
  ((attribute :initarg :attribute :initform nil :reader read-only-attribute-attribute)
   (entity :initarg :entity :initform nil :reader read-only-attribute-entity)))

(define-condition no-nulls-violation (statice-error)
  ((attribute :initarg :attribute :initform nil :reader no-nulls-violation-attribute)
   (entity :initarg :entity :initform nil :reader no-nulls-violation-entity)))

(define-condition unique-violation (statice-error)
  ((attribute :initarg :attribute :initform nil :reader unique-violation-attribute)
   (value :initarg :value :initform nil :reader unique-violation-value)
   (existing-entity :initarg :existing-entity :initform nil :reader unique-violation-existing-entity)
   (cause :initarg :cause :initform nil :reader unique-violation-cause)))

(define-condition entity-not-found-in-set (statice-error)
  ((entity :initarg :entity :initform nil :reader entity-not-found-in-set-entity)
   (attribute :initarg :attribute :initform nil :reader entity-not-found-in-set-attribute)
   (value :initarg :value :initform nil :reader entity-not-found-in-set-value)))

(define-condition entity-referenced-error (statice-error)
  ((entity :initarg :entity :initform nil :reader entity-referenced-error-entity)
   (cause :initarg :cause :initform nil :reader entity-referenced-error-cause)))

(define-condition restartable-transaction-abort (statice-error)
  ((cause :initarg :cause :initform nil :reader restartable-transaction-abort-cause)
   (reason :initarg :reason :initform nil :reader restartable-transaction-abort-reason)))

(define-condition transaction-retry-limit-exceeded (statice-error)
  ((attempts :initarg :attempts :initform 0 :reader transaction-retry-limit-exceeded-attempts)
   (max-retries :initarg :max-retries :initform 0 :reader transaction-retry-limit-exceeded-max-retries)
   (last-condition :initarg :last-condition :initform nil :reader transaction-retry-limit-exceeded-last-condition)))

(define-condition read-only-transaction-error (statice-error) ()
  (:default-initargs :message "Write attempted inside a read-only transaction."))
