(in-package #:spike)

;;; ---------------------------------------------------------------- helpers
(defun rs (name) (intern (string-upcase (string name)) "CARTULARY.RULES"))

(defun slots (&rest plist)
  (loop for (k v) on plist by #'cddr collect (list (rs k) v)))

(defun rec (name &rest plist) (cons (rs name) (apply #'slots plist)))

(defvar *rule-set* :all)

(defun build-engine ()
  (let ((e (lisa:make-inference-engine)))
    (lisa:with-inference-engine (e) (cartulary.rules:install-rules *rule-set*))
    e))

(defun linearize (records)
  "Loader-side joins: facet-slot per (non-stub entity, required predicate) and sv-pair per
contradicting pair of active single-valued triples. Hash-grouped, O(n)."
  (let ((present (make-hash-table :test 'equal))
        (groups (make-hash-table :test 'equal))
        (single (make-hash-table :test 'equal))
        (required (make-hash-table :test 'equal))
        (extra nil))
    (dolist (r records)
      (cond ((eq (car r) (rs 'schema-card))
             (when (eq (rget r :cardinality) :single) (setf (gethash (rget r :predicate) single) t))
             (when (rget r :required) (push r (gethash (rget r :type-slug) required))))
            ((and (eq (car r) (rs 'triple)) (eq (rget r :status) :active))
             (setf (gethash (list (rget r :subject) (rget r :predicate)) present) t)
             (when (gethash (rget r :predicate) single)
               (push r (gethash (list (rget r :subject) (rget r :predicate)) groups))))))
    (dolist (r records)
      (when (and (eq (car r) (rs 'entity)) (not (rget r :stub-p)))
        (dolist (c (gethash (rget r :type-slug) required))
          (push (rec 'facet-slot :qid (rget r :qid) :cluster-id (rget r :cluster-id)
                                 :predicate (rget c :predicate)
                                 :present-count (if (gethash (list (rget r :qid) (rget c :predicate)) present) 1 0))
                extra))))
    (maphash (lambda (k grp)
               (dolist (a grp)
                 (dolist (b grp)
                   (when (string< (rget a :id) (rget b :id))
                     (push (rec 'sv-pair :subject (first k) :cluster-id (rget a :cluster-id)
                                         :predicate (second k) :id-a (rget a :id) :id-b (rget b :id)
                                         :value-a (rget a :object-value) :value-b (rget b :object-value))
                           extra)))))
             groups)
    (nconc (copy-list records) extra)))

(defvar *reverse-slots* nil)

(defun tell (record)
  (lisa::ensure-meta-data-exists (car record))
  (lisa::assert-fact (lisa:current-engine)
                     (apply #'lisa::make-fact (car record)
                            (if *reverse-slots* (reverse (cdr record)) (cdr record)))))

(defun load-records (e records)
  (let ((records (if (eq *rule-set* :linear) (linearize records) records)))
    (lisa:with-inference-engine (e) (dolist (r records) (tell r)))))

(defun engine-facts (e name)
  (remove-if-not (lambda (f) (eq (lisa::fact-name f) (rs name))) (lisa::get-fact-list e)))

(defun fval (fact slot) (lisa::get-slot-value fact (rs slot)))

(defun finding-keys (e)
  (sort (mapcar (lambda (f) (format nil "~S ~S ~S" (fval f :kind) (fval f :subject) (fval f :detail)))
                (engine-facts e :finding))
        #'string<))

(defun run-engine (e) (lisa:with-inference-engine (e) (lisa:run)))

;;; ---------------------------------------------------------------- fixture
(defparameter +types+ 8)
(defparameter +required+ 2)
(defparameter +preds+ 5)
(defun type-slug (k) (format nil "type-~D" k))
(defun pred-slug (k j) (format nil "t~D/p~D" k j))

(defun make-fixture (n &key (seed 42) (cluster "bench"))
  (let* ((rs (sb-ext:seed-random-state seed))
         (records nil)
         (base (- n 47))
         (n-ent (max 20 (round (* base .165))))
         (n-trip (round (* base .60)))
         (n-anch (round (* base .055)))
         (n-imp (round (* base .045)))
         (n-din (round (* base .035)))
         (n-der (round (* base .015)))
         (n-aln (round (* base .010)))
         (n-inv (round (* base .030)))
         (n-erel (round (* base .015)))
         (trip-id 0) (qids (make-array n-ent)) (stubs nil)
         (synth "synth/bench@rev1") (invs nil) (imports nil))
    (labels ((add (&rest r) (push (apply #'rec r) records))
             (tid () (format nil "f-~7,'0D" (incf trip-id)))
             (triple (s p kind oq ov &optional (status :active))
               (add 'triple :id (tid) :cluster-id cluster :subject s :predicate p
                            :object-kind kind :object-qid oq :object-value ov
                            :status status :asserted-by "agent" :confidence 1.0
                            :source-ref "src")))
      (dotimes (k +types+)
        (dotimes (j +preds+)
          (add 'schema-card :cluster-id cluster :type-slug (type-slug k)
                            :predicate (pred-slug k j)
                            :cardinality (if (< j +required+) :single :multi)
                            :value-kind :literal :inverse nil :parent-type nil
                            :meta-kind :concept :required (< j +required+)
                            :description "d" :rank j)))
      (dotimes (i n-ent)
        (let ((q (format nil "~A#e~D" cluster i)))
          (setf (aref qids i) q)
          (when (and (plusp i) (zerop (mod i 12))) (push q stubs))
          (add 'entity :qid q :cluster-id cluster :slug (format nil "e~D" i)
                       :canonical-name (format nil "Entity ~D" i)
                       :type-slug (type-slug (mod i +types+)) :meta-kind :concept
                       :stub-p (and (plusp i) (zerop (mod i 12)))
                       :created-by "agent" :summary "s" :alias-count 0)))
      (dotimes (i n-ent)
        (let ((q (aref qids i)) (k (mod i +types+)))
          (unless (member q stubs :test #'string=)
            (unless (= (mod i 10) 3)
              (triple q (pred-slug k 0) :literal nil (format nil "v~D" i)))
            (unless (= (mod i 17) 5)
              (triple q (pred-slug k 1) :literal nil (format nil "w~D" i))
              (when (= (mod i 25) 7)
                (triple q (pred-slug k 1) :literal nil (format nil "w~D-alt" i)))))))
      (loop while (< trip-id n-trip)
            do (let* ((i (random n-ent rs)) (k (mod i +types+))
                      (target (if (and stubs (< (random 10 rs) 3))
                                  (nth (random (length stubs) rs) stubs)
                                  (aref qids (random n-ent rs)))))
                 (triple (aref qids i) (pred-slug k (+ 2 (random 3 rs))) :entity target nil)))
      (dotimes (i n-anch)
        (add 'anchor :id (format nil "a-~D" i) :cluster-id cluster
                     :anchor-key (format nil "k~D" i) :kind :source-file
                     :locator "loc" :title "t" :coverage-status :uncataloged
                     :rationale nil :created-at 0 :seeded-by "seed"))
      (dotimes (i 7)
        (add 'cq-status :cluster-id cluster :cq-code (format nil "cq~D" i) :status :open
                        :connected nil :supporting-count 0 :missing-meta-kinds nil
                        :rationale nil :resolved-by nil :resolved-at nil :pack "p"))
      (dotimes (i 3)
        (add 'profile-weight :profile-id "prof1" :synth-cluster synth
                             :source-cluster (format nil "source/s~D" i)
                             :weight (if (< i 2) 0.5 nil) :axis nil :active t
                             :name "balanced" :revision 1 :note nil :created-at 0))
      (dotimes (i n-imp)
        (let ((q (format nil "source/s~D#i~D" (mod i 3) i)))
          (push q imports)
          (add 'synth-import :synth-cluster synth :source-cluster (format nil "source/s~D" (mod i 3))
                             :source-qid q :source-type "t" :meta-kind :concept
                             :weight nil :status :active :imported-rev 1
                             :stub-p (zerop (mod i 20)) :slug (format nil "i~D" i))))
      (setf imports (nreverse imports))
      (dotimes (i n-din)
        (let ((q (nth (mod (* i 7) (length imports)) imports)))
          (add 'derivation-input :derivation-id (format nil "d-~D" (floor i 2))
                                 :source-qid q :role :source :synth-cluster synth
                                 :operator :borrow
                                 :status (if (zerop (mod i 9)) :superseded :active)
                                 :order 0 :note nil :lineage-id "l" :profile-id "prof1")))
      (dotimes (i n-der)
        (add 'derivation :id (format nil "d-~D" i) :lineage-id "l" :synth-cluster synth
                         :operator :borrow :status :active :rationale "r"
                         :profile-id "prof1" :supersedes nil :target-qid "t" :created-at 0))
      (dotimes (i n-aln)
        (add 'alignment :id (format nil "al-~D" i) :synth-cluster synth
                        :left "a" :right "b" :rel :partial-analog :invariants nil
                        :notes nil :agent-id "agent" :created-at 0 :status :active))
      (let ((n-targets (max 4 (round (* n-inv .8)))))
        (dotimes (i n-inv)
          (let ((id (format nil "inv-~5,'0D" i)) (fam (format nil "fam~D" (mod i 3)))
                (tgt (format nil "tgt~D" (random n-targets rs))))
            (push (list id fam tgt) invs)
            (add 'effective-invariant :id id :synth-cluster synth :qid id :family fam
                                      :statement "s" :applies-to tgt
                                      :origin-derivation "d-0" :status :active
                                      :source-qid nil :resolved-by nil))))
      (setf invs (nreverse invs))
      (let ((nres 0))
        (loop for (a . rest) on invs
              do (dolist (b rest)
                   (when (and (string= (second a) (second b)) (string= (third a) (third b)))
                     (when (zerop (mod (incf nres) 3))
                       (add 'conflict-resolution :id (format nil "cr-~D" nres) :synth-cluster synth
                                                 :family (second a) :invariant-a (first a)
                                                 :invariant-b (first b) :resolver-qid "r"
                                                 :derivation-id "d-0" :status :active
                                                 :note nil :created-at 0))))))
      (dotimes (i n-erel)
        (add 'effective-relation :id (format nil "er-~D" i) :synth-cluster synth
                                 :subject "a" :predicate "p" :object "b"
                                 :origin-derivation "d-0" :status :active :family nil
                                 :cardinality :multi :note nil)))
    (nreverse records)))

(defun rget (record slot) (second (assoc (rs slot) (cdr record))))

(defun oracle (records)
  "Plain-CL reference for the five finding kinds."
  (let ((out nil)
        (ents (remove-if-not (lambda (r) (eq (car r) (rs 'entity))) records))
        (trips (remove-if-not (lambda (r) (eq (car r) (rs 'triple))) records))
        (cards (remove-if-not (lambda (r) (eq (car r) (rs 'schema-card))) records))
        (imps (remove-if-not (lambda (r) (eq (car r) (rs 'synth-import))) records))
        (dins (remove-if-not (lambda (r) (eq (car r) (rs 'derivation-input))) records))
        (invs (remove-if-not (lambda (r) (eq (car r) (rs 'effective-invariant))) records))
        (ress (remove-if-not (lambda (r) (eq (car r) (rs 'conflict-resolution))) records))
        (has-trip (make-hash-table :test 'equal))
        (by-sp (make-hash-table :test 'equal))
        (stub-set (make-hash-table :test 'equal))
        (acct (make-hash-table :test 'equal))
        (resolved (make-hash-table :test 'equal))
        (single (make-hash-table :test 'equal)))
    (dolist (c cards) (when (eq (rget c :cardinality) :single) (setf (gethash (rget c :predicate) single) t)))
    (dolist (e ents) (when (rget e :stub-p) (setf (gethash (rget e :qid) stub-set) t)))
    (dolist (tr trips)
      (when (eq (rget tr :status) :active)
        (setf (gethash (list (rget tr :subject) (rget tr :predicate)) has-trip) t)
        (push tr (gethash (list (rget tr :subject) (rget tr :predicate)) by-sp))
        (let ((o (rget tr :object-qid)))
          (when (and o (gethash o stub-set) (not (equal o (rget tr :subject))))
            (push (format nil "~S ~S ~S" :frontier-stub o (rget tr :id)) out)))))
    (dolist (e ents)
      (unless (rget e :stub-p)
        (dolist (c cards)
          (when (and (rget c :required) (equal (rget c :type-slug) (rget e :type-slug))
                     (not (gethash (list (rget e :qid) (rget c :predicate)) has-trip)))
            (push (format nil "~S ~S ~S" :missing-expected-facet (rget e :qid) (rget c :predicate)) out)))))
    (maphash (lambda (key group)
               (when (gethash (second key) single)
                 (dolist (a group)
                   (dolist (b group)
                     (when (and (string< (rget a :id) (rget b :id))
                                (not (equal (rget a :object-value) (rget b :object-value))))
                       (push (format nil "~S ~S ~S" :single-valued-contradiction (first key)
                                     (list (rget a :id) (rget b :id)))
                             out))))))
             by-sp)
    (dolist (d dins)
      (when (eq (rget d :status) :active) (setf (gethash (rget d :source-qid) acct) t)))
    (dolist (i imps)
      (when (and (not (rget i :stub-p)) (eq (rget i :status) :active)
                 (not (gethash (rget i :source-qid) acct)))
        (push (format nil "~S ~S ~S" :unaccounted-source-entity (rget i :source-qid) (rget i :synth-cluster)) out)))
    (dolist (r ress) (setf (gethash (list (rget r :invariant-a) (rget r :invariant-b)) resolved) t))
    (loop for (a . rest) on invs
          do (dolist (b rest)
               (when (and (equal (rget a :family) (rget b :family))
                          (equal (rget a :applies-to) (rget b :applies-to))
                          (string< (rget a :id) (rget b :id))
                          (not (gethash (list (rget a :id) (rget b :id)) resolved)))
                 (push (format nil "~S ~S ~S" :invariant-conflict (rget a :applies-to)
                               (list (rget a :id) (rget b :id)))
                       out))))
    (sort out #'string<)))

(defun count-by-kind (keys)
  (let ((h (make-hash-table :test 'equal)))
    (dolist (k keys) (incf (gethash (subseq k 0 (position #\Space k)) h 0)))
    (sort (loop for k being the hash-keys of h using (hash-value v) collect (cons k v))
          #'string< :key #'car)))

