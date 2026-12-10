(defpackage #:cartulary.tests.statice
  (:use #:cl #:cartulary.statice)
  (:local-nicknames (#:core #:cartulary.core)
                    (#:engine #:cartulary.engine)
                    (#:mem #:cartulary.memory)))

(in-package #:cartulary.tests.statice)

(fiveam:def-suite cartulary.tests::statice-compat :in cartulary.tests::cartulary)
(fiveam:in-suite cartulary.tests::statice-compat)

;;; Bank account schema exercising inheritance, unique keys, read-only, no-nulls,
;;; nullable booleans, sets, and inverse relationships.

(define-entity-type bank-entity ()
  ((created-tag string :initform "v1" :read-only t)))

(define-entity-type bank-customer (bank-entity)
  ((name string :unique t :no-nulls t)
   (vip boolean)
   (notes string)))

(define-entity-type bank-account (bank-entity)
  ((number string :unique t :no-nulls t)
   (owner bank-customer :no-nulls t :inverse customer-accounts)
   (balance integer :initform 0 :no-nulls t)
   (rate single-float :initform 0.01)
   (overdraft-enabled boolean)
   (tags (set-of string))))

(define-entity-type savings-account (bank-account)
  ((minimum-balance integer :initform 100)))

(define-schema bank-schema
  (savings-account bank-account bank-customer bank-entity))

(defun make-fresh-kb ()
  (let ((backend (mem:make-memory-backend)))
    (core:backend-open backend)
    (engine:make-kb :backend backend)))

;;; 1. Database lifecycle, topological schema creation, and termination

(fiveam:test statice-database-lifecycle-and-schema-order
  (let ((kb (make-fresh-kb)))
    (fiveam:signals schema-not-loaded
      (make-database "no-such-schema-db" 'nonexistent-schema :kb kb))
    (fiveam:is (eq t (make-database "bank-lifecycle" 'bank-schema :kb kb)))
    ;; :if-exists nil returns NIL (S466 contract)
    (fiveam:is (null (make-database "bank-lifecycle" 'bank-schema :if-exists nil :kb kb)))
    ;; :if-exists :error signals database-already-exists
    (fiveam:signals database-already-exists
      (make-database "bank-lifecycle" 'bank-schema :if-exists :error :kb kb))
    ;; Real schema was instantiated with parents before children
    (let* ((real (get-real-schema "bank-lifecycle" :kb kb))
           (cards (getf real :schema-cards))
           (acct-card (find "bank-account" cards :key #'core:schema-card-type-slug :test #'string=))
           (sav-card (find "savings-account" cards :key #'core:schema-card-type-slug :test #'string=)))
      (fiveam:is (eq 'bank-schema (get-real-schema-name "bank-lifecycle" :kb kb)))
      (fiveam:is (not (null acct-card)))
      (fiveam:is (equal '("bank-entity") (core:schema-card-parents acct-card)))
      (fiveam:is (equal '("bank-account") (core:schema-card-parents sav-card))))
    ;; with-database / current-database / terminate-database
    (let ((captured-db nil))
      (fiveam:is (null (current-database)))
      (with-database (db "bank-lifecycle" :kb kb)
        (setf captured-db db)
        (fiveam:is (eq db (current-database)))
        (fiveam:is (string= "bank-lifecycle" (database-cluster-id db))))
      (fiveam:is (null (current-database)))
      (fiveam:is (eq t (terminate-database captured-db :kb kb)))
      (fiveam:is (null (terminate-database captured-db :kb kb)))
      (fiveam:signals database-terminated
        (with-current-database (captured-db)
          (make-bank-customer :name "After-Terminate"))))))

;;; 2. Entity creation, unique keys, wrong-type checks, read-only, no-nulls, and inverses

(fiveam:test statice-crud-constraints-and-inverses
  (let ((kb (make-fresh-kb)))
    (make-database "bank-crud" 'bank-schema :kb kb)
    (with-database (db "bank-crud" :kb kb)
      (let (alice bob acc1 acc2 sav1)
        (with-transaction ()
          (setf alice (make-bank-customer :name "Alice" :vip t)
                bob (make-bank-customer :name "Bob")
                acc1 (make-bank-account :number "CHK-001" :owner alice :balance 500)
                acc2 (make-bank-account :number "CHK-002" :owner alice :balance 1200)
                sav1 (make-savings-account :number "SAV-001" :owner bob :balance 3000 :minimum-balance 250)))
        ;; Basic CLOS handle identity & readers
        (fiveam:is (typep alice 'bank-customer))
        (fiveam:is (typep sav1 'savings-account))
        (fiveam:is (typep sav1 'bank-account))
        (fiveam:is (eq 'bank-customer (entity-type-of alice)))
        (fiveam:is (stringp (entity-qid alice)))
        (fiveam:is (string= "Alice" (bank-customer-name alice)))
        (fiveam:is (string= "v1" (bank-entity-created-tag alice)))
        (fiveam:is (= 500 (bank-account-balance acc1)))
        (fiveam:is (= 250 (savings-account-minimum-balance sav1)))
        (fiveam:is (eq alice (bank-account-owner acc1)))
        ;; Inverse reader
        (let ((alice-accts (customer-accounts alice)))
          (fiveam:is (= 2 (length alice-accts)))
          (fiveam:is (member acc1 alice-accts :test #'eq))
          (fiveam:is (member acc2 alice-accts :test #'eq)))
        (fiveam:is (equal (list sav1) (customer-accounts bob)))
        ;; Unique key violation
        (fiveam:signals unique-violation
          (with-transaction ()
            (make-bank-account :number "CHK-001" :owner bob :balance 10)))
        ;; Wrong-type entity check
        (fiveam:signals wrong-type-entity
          (bank-account-balance alice))
        ;; Wrong-type value check
        (fiveam:signals wrong-type-value
          (with-transaction ()
            (setf (bank-account-balance acc1) "not-an-integer")))
        (fiveam:signals wrong-type-value
          (with-transaction ()
            (setf (bank-account-owner acc1) acc2)))
        ;; Read-only check
        (fiveam:signals read-only-attribute
          (with-transaction ()
            (set-attribute-value alice 'bank-entity-created-tag "v2")))
        ;; No-nulls check on creation and on nulling
        (fiveam:signals no-nulls-violation
          (with-transaction ()
            (make-bank-customer)))
        (fiveam:signals no-nulls-violation
          (with-transaction ()
            (set-attribute-value-to-null acc1 'bank-account-number)))))))

;;; 3. Nullable boolean vs present NIL boolean

(fiveam:test statice-nullable-boolean-vs-present-nil
  (let ((kb (make-fresh-kb)))
    (make-database "bank-bool" 'bank-schema :kb kb)
    (with-database (db "bank-bool" :kb kb)
      (let (c-true c-false c-null)
        (with-transaction ()
          (setf c-true (make-bank-customer :name "TrueCust" :vip t)
                c-false (make-bank-customer :name "FalseCust" :vip nil)
                c-null (make-bank-customer :name "NullCust")))
        ;; Present T -> (values T T), null-p = NIL
        (multiple-value-bind (v present) (bank-customer-vip c-true)
          (fiveam:is (eq t v))
          (fiveam:is (eq t present)))
        (fiveam:is (null (attribute-value-null-p c-true 'bank-customer-vip)))
        ;; Present NIL -> (values NIL T), null-p = NIL!
        (multiple-value-bind (v present) (bank-customer-vip c-false)
          (fiveam:is (null v))
          (fiveam:is (eq t present)))
        (fiveam:is (null (attribute-value-null-p c-false 'bank-customer-vip)))
        ;; Absent/null -> (values NIL NIL), null-p = T!
        (multiple-value-bind (v present) (bank-customer-vip c-null)
          (fiveam:is (null v))
          (fiveam:is (null present)))
        (fiveam:is (eq t (attribute-value-null-p c-null 'bank-customer-vip)))
        ;; Transitioning present NIL -> explicit NULL via set-attribute-value-to-null
        (with-transaction ()
          (set-attribute-value-to-null c-false 'bank-customer-vip))
        (multiple-value-bind (v present) (bank-customer-vip c-false)
          (fiveam:is (null v))
          (fiveam:is (null present)))
        (fiveam:is (eq t (attribute-value-null-p c-false 'bank-customer-vip)))))))

;;; 4. Set-of add/delete/replace

(fiveam:test statice-set-of-operations
  (let ((kb (make-fresh-kb)))
    (make-database "bank-sets" 'bank-schema :kb kb)
    (with-database (db "bank-sets" :kb kb)
      (let (cust acct)
        (with-transaction ()
          (setf cust (make-bank-customer :name "SetOwner")
                acct (make-bank-account :number "SET-1" :owner cust :balance 100
                                        :tags '("checking" "primary"))))
        (fiveam:is (equal '("checking" "primary")
                          (sort (copy-list (bank-account-tags acct)) #'string<)))
        ;; add-to-set & delete-from-set macros
        (with-transaction ()
          (add-to-set (bank-account-tags acct) "joint")
          (delete-from-set (bank-account-tags acct) "primary"))
        (fiveam:is (equal '("checking" "joint")
                          (sort (copy-list (bank-account-tags acct)) #'string<)))
        ;; Deleting missing member signals entity-not-found-in-set
        (fiveam:signals entity-not-found-in-set
          (with-transaction ()
            (delete-from-set (bank-account-tags acct) "nonexistent")))
        ;; Full set replacement via setf
        (with-transaction ()
          (setf (bank-account-tags acct) '("vip" "international")))
        (fiveam:is (equal '("international" "vip")
                          (sort (copy-list (bank-account-tags acct)) #'string<)))))))

;;; 5. Nested transactions, savepoint rollback, and read-only transactions

(fiveam:test statice-nested-transaction-savepoints-and-rollback
  (let ((kb (make-fresh-kb)))
    (make-database "bank-tx" 'bank-schema :kb kb)
    (with-database (db "bank-tx" :kb kb)
      (let (cust acct)
        (with-transaction ()
          (setf cust (make-bank-customer :name "TxOwner")
                acct (make-bank-account :number "TX-1" :owner cust :balance 100
                                        :tags '("init"))))
        ;; Outer modifies balance 100 -> 200; inner modifies 200 -> 999 and adds tag "bad", then aborts!
        (multiple-value-bind (r1 r2)
            (with-transaction ()
              (setf (bank-account-balance acct) 200)
              (add-to-set (bank-account-tags acct) "outer-ok")
              ;; Inner savepoint that fails via nonlocal throw
              (catch 'abort-inner
                (with-transaction ()
                  (setf (bank-account-balance acct) 999)
                  (add-to-set (bank-account-tags acct) "inner-rolled-back")
                  (fiveam:is (= 999 (bank-account-balance acct)))
                  (throw 'abort-inner :aborted)))
              ;; Outer sees its own 200 and outer-ok, NOT 999 or inner-rolled-back!
              (fiveam:is (= 200 (bank-account-balance acct)))
              (fiveam:is (equal '("init" "outer-ok")
                                (sort (copy-list (bank-account-tags acct)) #'string<)))
              ;; Second inner savepoint exits normally -> merges into outer
              (with-transaction ()
                (setf (bank-account-balance acct) 250)
                (add-to-set (bank-account-tags acct) "inner-ok"))
              (values :committed (bank-account-balance acct)))
          (fiveam:is (eq :committed r1))
          (fiveam:is (= 250 r2)))
        ;; Committed state reflects outer + second inner, without first inner!
        (fiveam:is (= 250 (bank-account-balance acct)))
        (fiveam:is (equal '("init" "inner-ok" "outer-ok")
                          (sort (copy-list (bank-account-tags acct)) #'string<)))
        ;; Read-only transaction rejects writes
        (fiveam:signals read-only-transaction-error
          (with-transaction (:read-only t)
            (setf (bank-account-balance acct) 500)))
        (fiveam:is (= 250 (bank-account-balance acct)))))))

;;; 6. *RESTART-TESTING* fault injection & real CAS stale-cluster-version retry

(fiveam:test statice-restart-testing-and-cas-retry
  (let ((kb (make-fresh-kb)))
    (make-database "bank-retry" 'bank-schema :kb kb)
    (with-database (db "bank-retry" :kb kb)
      (let (cust acct)
        (with-transaction ()
          (setf cust (make-bank-customer :name "Survivor")
                acct (make-bank-account :number "RET-1" :owner cust :balance 21)))
        ;; Case 1: No abort -> 1 entry, preserves multiple values
        (let ((entries 0))
          (multiple-value-bind (tag n)
              (with-transaction (:max-retries 2)
                (incf entries)
                (values :pass entries))
            (fiveam:is (eq :pass tag))
            (fiveam:is (= 1 n))))
        ;; Case 2: *restart-testing* = 1 -> first attempt aborts, second succeeds (XL1200 oracle!)
        (let ((entries 0)
              (seen-balances '()))
          (let ((*restart-testing* 1))
            (multiple-value-bind (tag n)
                (with-transaction (:max-retries 3)
                  (incf entries)
                  (let ((bal (bank-account-balance acct)))
                    (push bal seen-balances)
                    (setf (bank-account-balance acct) (+ bal 2)))
                  (values :pass entries))
              (fiveam:is (eq :pass tag))
              (fiveam:is (= 2 n))))
          (fiveam:is (equal '(21 21) seen-balances))
          (fiveam:is (= 23 (bank-account-balance acct))))
        ;; Case 3: Every attempt aborts -> transaction-retry-limit-exceeded after max-retries
        (let ((entries 0))
          (fiveam:signals transaction-retry-limit-exceeded
            (let ((*restart-testing* t))
              (with-transaction (:max-retries 2)
                (incf entries))))
          (fiveam:is (= 2 entries)))
        ;; Case 4: Automatic retry disabled -> restartable-transaction-abort on first attempt
        (let ((entries 0))
          (fiveam:signals restartable-transaction-abort
            (let ((*restart-testing* 1))
              (with-transaction (:automatic-retry nil)
                (incf entries))))
          (fiveam:is (= 1 entries)))
        ;; Case 5: Real concurrent CAS version bump -> retries cleanly with fresh state!
        (let ((entries 0)
              (bumped nil))
          (with-transaction (:max-retries 5)
            (incf entries)
            (let ((cur (bank-account-balance acct)))
              ;; Simulate another client committing a fact to bump cluster version during attempt 1
              (unless bumped
                (setf bumped t)
                (core:tell kb (database-cluster-id db)
                           (list (list :subject (entity-qid cust)
                                       :predicate "bank-customer-notes"
                                       :object (core:make-literal-object "concurrent-write" :string)))
                           :source-ref "concurrent-client"))
              (setf (bank-account-balance acct) (+ cur 7))))
          (fiveam:is (= 2 entries))
          (fiveam:is (= 30 (bank-account-balance acct)))
          (fiveam:is (string= "concurrent-write" (bank-customer-notes cust))))))))

;;; 7. Queries: FOR-EACH*, COUNT-ENTITIES*, and compiled FOR-EACH (incl. set-member iteration)

(fiveam:test statice-queries-dynamic-and-compiled
  (let ((kb (make-fresh-kb)))
    (make-database "bank-query" 'bank-schema :kb kb)
    (with-database (db "bank-query" :kb kb)
      (let (alice bob a1 a2 a3)
        (with-transaction ()
          (setf alice (make-bank-customer :name "Alice")
                bob (make-bank-customer :name "Bob")
                a1 (make-bank-account :number "A-100" :owner alice :balance 100 :tags '("alpha" "beta"))
                a2 (make-bank-account :number "A-200" :owner alice :balance 500 :tags '("gamma"))
                a3 (make-savings-account :number "S-300" :owner bob :balance 300 :minimum-balance 50
                                         :tags '("beta" "delta"))))
        ;; count-entities* (includes subtypes by default!)
        (fiveam:is (= 3 (count-entities* 'bank-account)))
        (fiveam:is (= 1 (count-entities* 'savings-account)))
        (fiveam:is (= 2 (count-entities* 'bank-account :where '(bank-account-balance >= 300))))
        ;; for-each* with :where, :order-by, :count
        (let ((nums '()))
          (for-each* (lambda (a) (push (bank-account-number a) nums))
                     'bank-account
                     :where '(bank-account-balance > 100)
                     :order-by '(bank-account-balance descending))
          (fiveam:is (equal '("A-200" "S-300") (nreverse nums))))
        (let ((top1 '()))
          (for-each* (lambda (a) (push (bank-account-number a) top1))
                     'bank-account
                     :order-by '(bank-account-balance ascending)
                     :count 1)
          (fiveam:is (equal '("A-100") top1)))
        ;; Compiled FOR-EACH with :where, :order-by, :count, :database
        (let ((res '()))
          (for-each ((a bank-account)
                     (:where (and (>= (bank-account-balance a) 100)
                                  (= (bank-account-owner a) alice)))
                     (:order-by (bank-account-balance a) descending)
                     (:count 2)
                     (:database db))
            (push (list (bank-account-number a) (bank-account-balance a)) res))
          (fiveam:is (equal '(("A-200" 500) ("A-100" 100)) (nreverse res))))
        ;; Compiled FOR-EACH set-member iteration!
        (let ((pairs '()))
          (for-each ((a bank-account)
                     (tag (bank-account-tags a))
                     (:where (string= tag "beta")))
            (push (list (bank-account-number a) tag) pairs))
          (fiveam:is (equal '(("A-100" "beta") ("S-300" "beta"))
                            (sort pairs #'string< :key #'first))))
        ;; Unused local variables check
        (fiveam:is (not (null a1)))
        (fiveam:is (not (null a2)))
        (fiveam:is (not (null a3)))))))

;;; 8. UPDATE-SCHEMA with :NO-EFFECT preview & apply

(define-entity-type evo-item ()
  ((code string :unique t :no-nulls t)
   (price integer :initform 0)))

(define-schema evo-schema (evo-item))

(fiveam:test statice-update-schema-preview-and-apply
  (let ((kb (make-fresh-kb)))
    (make-database "bank-evo" 'evo-schema :kb kb)
    (with-database (db "bank-evo" :kb kb)
      (with-transaction ()
        (make-evo-item :code "SKU-1" :price 42))
      ;; Identical template -> update-schema returns NIL (empty plan)
      (fiveam:is (null (update-schema :no-effect t)))
      ;; Evolve template in Lisp world by adding a new attribute
      (eval '(define-entity-type evo-item ()
               ((code string :unique t :no-nulls t)
                (price integer :initform 0)
                (category string))))
      (let ((ver-before (engine:state-version (engine:ensure-cluster-state kb (database-cluster-id db)))))
        ;; Preview with :no-effect t reports diff WITHOUT modifying cluster version!
        (multiple-value-bind (changed report) (update-schema :no-effect t)
          (fiveam:is (eq t changed))
          (fiveam:is (= 1 (length report)))
          (fiveam:is (eq t (getf (first report) :preview))))
        (fiveam:is (= ver-before
                      (engine:state-version (engine:ensure-cluster-state kb (database-cluster-id db)))))
        ;; Apply without :no-effect commits the schema evolution
        (multiple-value-bind (changed report) (update-schema)
          (fiveam:is (eq t changed))
          (fiveam:is (= 1 (length report)))
          (fiveam:is (eq t (getf (first report) :applied))))
        (fiveam:is (> (engine:state-version (engine:ensure-cluster-state kb (database-cluster-id db)))
                      ver-before))
        ;; Subsequent preview returns NIL (template & real schema match!)
        (fiveam:is (null (update-schema :no-effect t))))
      ;; Restore original definition so re-running suite stays clean
      (eval '(define-entity-type evo-item ()
               ((code string :unique t :no-nulls t)
                (price integer :initform 0)))))))

;;; 9. DELETE-ENTITY honoring :NO-NULLS reference integrity

(fiveam:test statice-delete-entity-reference-integrity
  (let ((kb (make-fresh-kb)))
    (make-database "bank-del" 'bank-schema :kb kb)
    (with-database (db "bank-del" :kb kb)
      (let (cust acct)
        (with-transaction ()
          (setf cust (make-bank-customer :name "Protected")
                acct (make-bank-account :number "DEL-1" :owner cust :balance 50)))
        ;; Cannot delete customer while account's :no-nulls owner points to it!
        (fiveam:signals entity-referenced-error
          (with-transaction ()
            (delete-entity cust)))
        (fiveam:is (= 1 (count-entities* 'bank-customer)))
        ;; Delete the account first, then customer deletes cleanly!
        (with-transaction ()
          (delete-entity acct)
          (delete-entity cust))
        (fiveam:is (= 0 (count-entities* 'bank-account)))
        (fiveam:is (= 0 (count-entities* 'bank-customer)))))))

;;; 10. DUMP-DATABASE & RESTORE-DATABASE (:statice & :jsonl)

(fiveam:test statice-dump-and-restore-roundtrip
  (let ((kb (make-fresh-kb)))
    (make-database "bank-src" 'bank-schema :kb kb)
    (with-database (db "bank-src" :kb kb)
      (with-transaction ()
        (let* ((alice (make-bank-customer :name "Alice" :vip nil))
               (bob (make-bank-customer :name "Bob")))
          (make-bank-account :number "DUMP-1" :owner alice :balance 777 :tags '("gold" "eu"))
          (make-bank-account :number "DUMP-2" :owner bob :balance 123))))
    ;; 1. Round-trip via native Statice 466 logical dump (:statice)
    (let ((statice-dump (dump-database "bank-src" nil :format :statice :kb kb)))
      (fiveam:is (search "(:DOMAIN " statice-dump))
      (fiveam:is (search "(:COMMIT-DOMAINS)" statice-dump))
      (let ((restored (restore-database statice-dump "bank-restored-statice" :kb kb)))
        (with-current-database (restored)
          (fiveam:is (= 2 (count-entities* 'bank-customer)))
          (fiveam:is (= 2 (count-entities* 'bank-account)))
          (let ((alice (inverse-attribute-value 'bank-customer 'bank-customer-name "Alice"))
                (bob (inverse-attribute-value 'bank-customer 'bank-customer-name "Bob"))
                (a1 (inverse-attribute-value 'bank-account 'bank-account-number "DUMP-1")))
            (fiveam:is (not (null alice)))
            (fiveam:is (not (null bob)))
            ;; Present NIL boolean vs absent NULL preserved across Statice dump/restore!
            (multiple-value-bind (v present) (bank-customer-vip alice)
              (fiveam:is (null v))
              (fiveam:is (eq t present)))
            (multiple-value-bind (v present) (bank-customer-vip bob)
              (fiveam:is (null v))
              (fiveam:is (null present)))
            (fiveam:is (= 777 (bank-account-balance a1)))
            (fiveam:is (eq alice (bank-account-owner a1)))
            (fiveam:is (equal '("eu" "gold")
                              (sort (copy-list (bank-account-tags a1)) #'string<)))))))
    ;; 2. Round-trip via JSONL dump (:jsonl)
    (let ((jsonl-dump (dump-database "bank-src" nil :format :jsonl :kb kb)))
      (let ((restored (restore-database jsonl-dump "bank-restored-jsonl" :format :jsonl :kb kb)))
        (with-current-database (restored)
          (fiveam:is (= 2 (count-entities* 'bank-customer)))
          (fiveam:is (= 2 (count-entities* 'bank-account)))
          (let ((a1 (inverse-attribute-value 'bank-account 'bank-account-number "DUMP-1")))
            (fiveam:is (= 777 (bank-account-balance a1)))))))))

(fiveam:test phase1b-statice-atomic-deletes-query-fixes-and-supersede
  (let* ((backend (cartulary.memory:make-memory-backend))
         (resolver (cartulary.lexical:make-lexical-resolver))
         (kb (progn (core:backend-open backend)
                    (engine:make-kb :backend backend :resolver resolver))))
    (make-database "p1b-bank" 'bank-schema :kb kb)
    (with-database (db "p1b-bank" :kb kb)
      (let (alice bob acct1 acct2)
        (with-transaction ()
          (setf alice (make-bank-customer :name "Alice" :vip t)
                bob (make-bank-customer :name "Bob" :vip nil)
                acct1 (make-bank-account :number "A-100" :owner alice :balance 100 :tags '("alpha" "beta"))
                acct2 (make-bank-account :number "B-200" :owner bob :balance 200 :tags '("gamma"))))
        ;; 1. Atomic commit-tx with deletes: failing delete rolls back scalar mutation too!
        ;;    Bypass client pre-check by creating an explicit :reject delete in the tx alongside a balance update.
        (let ((v-before (core:cluster-version (engine:find-cluster kb "p1b-bank"))))
          (fiveam:is (eq :ref-err
                         (handler-case
                             (with-transaction ()
                               (setf (bank-account-balance acct1) 999)
                               (delete-entity alice :on-references :reject))
                           (entity-referenced-error () :ref-err))))
          (fiveam:is (= 100 (bank-account-balance acct1)))
          (fiveam:is (= v-before (core:cluster-version (engine:find-cluster kb "p1b-bank")))))
        ;; Atomic mutation + valid delete commits in ONE single cluster version bump!
        (let ((v-before (core:cluster-version (engine:find-cluster kb "p1b-bank"))))
          (with-transaction ()
            (setf (bank-account-balance acct1) 150)
            (delete-entity acct2))
          (fiveam:is (= (1+ v-before) (core:cluster-version (engine:find-cluster kb "p1b-bank"))))
          (fiveam:is (= 150 (bank-account-balance acct1)))
          (fiveam:is (= 1 (count-entities* 'bank-account))))
        ;; Restore acct2 for query tests
        (with-transaction ()
          (setf acct2 (make-bank-account :number "B-200" :owner bob :balance 200 :tags '("gamma"))))
        ;; 2. FOR-EACH :count form is evaluated ONCE (no double evaluation!)
        (let ((count-evals 0)
              (seen '()))
          (for-each ((a bank-account)
                     (:order-by (bank-account-balance a) ascending)
                     (:count (progn (incf count-evals) 1)))
            (push (bank-account-number a) seen))
          (fiveam:is (= 1 count-evals) ":count form must be evaluated exactly once")
          (fiveam:is (equal '("A-100") seen)))
        ;; 3. Free-var capture check in extract-simple-where-for-var: RHS referencing var stays residual!
        (let ((matched '()))
          (for-each ((a bank-account)
                     (:where (= (bank-account-balance a) (bank-account-balance a))))
            (push (bank-account-number a) matched))
          (fiveam:is (= 2 (length matched))))
        ;; 4. string-equal is case-insensitive in both clean query and dirty-tx RYOW overlay!
        (let ((clean-hits '())
              (dirty-hits '()))
          (for-each* (lambda (c) (push (bank-customer-name c) clean-hits))
                     'bank-customer :where '(bank-customer-name string-equal "alice"))
          (fiveam:is (equal '("Alice") clean-hits))
          (with-transaction ()
            (setf (bank-customer-name bob) "Bobby")
            (for-each* (lambda (c) (push (bank-customer-name c) dirty-hits))
                       'bank-customer :where '(bank-customer-name string-equal "bobby"))
            (fiveam:is (equal '("Bobby") dirty-hits))))
        ;; 5. Set-valued != uses notany in BOTH clean query and dirty-tx RYOW overlay!
        (let ((clean-neq '())
              (dirty-neq '()))
          (for-each* (lambda (a) (push (bank-account-number a) clean-neq))
                     'bank-account :where '(bank-account-tags != "alpha"))
          (fiveam:is (equal '("B-200") clean-neq))
          (with-transaction ()
            (add-to-set (bank-account-tags acct2) "delta")
            (for-each* (lambda (a) (push (bank-account-number a) dirty-neq))
                       'bank-account :where '(bank-account-tags != "alpha"))
            (fiveam:is (equal '("B-200") dirty-neq))))))
    ;; 6. make-database :if-exists :supersede resets snapshot + drops stale resolver index
    (make-database "p1b-bank" 'bank-schema :if-exists :supersede :kb kb)
    (with-database (db "p1b-bank" :kb kb)
      (fiveam:is (= 0 (count-entities* 'bank-customer)))
      (fiveam:is (null (core:resolve-candidates resolver "p1b-bank" "Alice"))))))
