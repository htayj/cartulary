(in-package #:cartulary.tests)

(fiveam:def-suite jtms :in cartulary)
(fiveam:in-suite jtms)

(defun fid (n)
  (format nil "00000000-0000-7000-8000-~12,'0D" n))

(defparameter *jid-counter* 500000)

(defun jfact (n &key (cluster-id "historical-computing") (status :active) cause source-ref)
  (make-instance 'fact :id (fid n) :cluster-id cluster-id
                       :subject (make-qid cluster-id (format nil "e~D" n))
                       :predicate "related-to"
                       :object (make-literal-object n :integer)
                       :status status :retraction-cause (and cause (fid cause))
                       :source-ref source-ref))

(defun jjust (fact-n antecedents &key (support :rule) rule-name)
  (make-instance 'justification :id (fid (incf *jid-counter*)) :fact-id (fid fact-n)
                                :support support :rule-name rule-name
                                :antecedents (mapcar (lambda (a) (if (integerp a) (fid a) a)) antecedents)))

(defun jsnapshot (facts justifications)
  (make-cluster-snapshot :cluster (make-cluster-instance :layer-kind :general :id "historical-computing")
                         :facts facts :justifications justifications))

(defun jbuild (facts justifications &key gate-premises)
  (cartulary.jtms:jtms-from-snapshot (jsnapshot facts justifications) :gate-premises gate-premises))

(defun in-p (jtms n) (cartulary.jtms:node-in-p jtms (if (integerp n) (fid n) n)))

(defun projection (jtms n)
  (multiple-value-list (cartulary.jtms:projected-status jtms (fid n))))

(defparameter *gate* "gate:synth/common-mux@rev1")

(fiveam:test premises-support-derived-facts
  (let ((tms (jbuild (list (jfact 1) (jfact 2) (jfact 3))
                     (list (jjust 1 '() :support :source) (jjust 3 '(1 2))))))
    (fiveam:is (every (lambda (n) (in-p tms n)) '(1 2 3)))
    (fiveam:is (equal (mapcar #'fid '(1 2 3)) (cartulary.jtms:in-node-ids tms)))
    (fiveam:is (null (cartulary.jtms:out-node-ids tms)))
    (fiveam:is (null (cartulary.jtms:status-updates tms)))
    (fiveam:is (= 3 (cartulary.jtms:jtms-node-count tms)))
    (fiveam:is (= 3 (cartulary.jtms:jtms-justification-count tms)))))

(fiveam:test cycles-do-not-self-support
  (let ((tms (jbuild (list (jfact 1) (jfact 2) (jfact 3))
                     (list (jjust 1 '(2)) (jjust 2 '(1)) (jjust 3 '(3))))))
    (fiveam:is (not (in-p tms 1)))
    (fiveam:is (not (in-p tms 2)))
    (fiveam:is (not (in-p tms 3)) "a self-justified node is not IN")
    (cartulary.jtms:add-fact-node tms (jfact 4))
    (cartulary.jtms:add-justification tms (fid 4) '() :support :source)
    (cartulary.jtms:add-justification tms (fid 1) (list (fid 4)) :support :rule)
    (multiple-value-bind (went-in went-out) (cartulary.jtms:relabel tms)
      (fiveam:is (equal (mapcar #'fid '(1 2 4)) went-in))
      (fiveam:is (null went-out)))
    (fiveam:is (equal (mapcar #'fid '(1 2)) (cartulary.jtms:retract-node tms (fid 4))))
    (fiveam:is (not (in-p tms 1)) "the cycle does not keep itself IN once its premise is gone")
    (fiveam:is (not (in-p tms 2)))))

(fiveam:test untell-cascades-with-root-cause
  (let ((tms (jbuild (list (jfact 1) (jfact 2) (jfact 3) (jfact 4))
                     (list (jjust 1 '() :support :source) (jjust 2 '(1)) (jjust 3 '(2))
                           (jjust 4 '() :support :human)))))
    (fiveam:is (equal (mapcar #'fid '(2 3)) (cartulary.jtms:retract-node tms (fid 1))))
    (fiveam:is (in-p tms 4))
    (fiveam:is (equal (list :retracted (fid 1)) (projection tms 1)))
    (fiveam:is (equal (list :retracted (fid 1)) (projection tms 3)))
    (let ((updates (cartulary.jtms:status-updates tms :retracted-at "2026-12-06T00:00:00.000Z")))
      (fiveam:is (equal (mapcar #'fid '(1 2 3)) (mapcar (lambda (u) (getf u :fact-id)) updates)))
      (fiveam:is (every (lambda (u) (and (eq :retracted (getf u :status))
                                         (equal (fid 1) (getf u :cause))
                                         (equal "2026-12-06T00:00:00.000Z" (getf u :retracted-at))))
                        updates))
      (let ((changeset (make-changeset :cluster-id "historical-computing" :expected-version 1)))
        (dolist (update updates)
          (apply #'changeset-update changeset :fact-status update))
        (fiveam:is (= 3 (length (changeset-updates changeset)))))
      (cartulary.jtms:note-status-updates tms updates)
      (fiveam:is (null (cartulary.jtms:status-updates tms))))))

(fiveam:test alternate-justification-survives
  (let ((tms (jbuild (list (jfact 1) (jfact 2) (jfact 3) (jfact 5))
                     (list (jjust 3 '(1)) (jjust 3 '(2)) (jjust 5 '(3))))))
    (fiveam:is (in-p tms 3))
    (fiveam:is (null (cartulary.jtms:retract-node tms (fid 1))))
    (fiveam:is (in-p tms 3) "the second justification keeps the node IN")
    (fiveam:is (in-p tms 5))
    (fiveam:is (equal (list (fid 1)) (mapcar (lambda (u) (getf u :fact-id)) (cartulary.jtms:status-updates tms)))
               "only the retracted root changes status")
    (fiveam:is (equal (mapcar #'fid '(3 5)) (cartulary.jtms:retract-node tms (fid 2))))
    (fiveam:is (equal (list :retracted (fid 1)) (projection tms 5))
               "the smallest retracted root is the deterministic cause")))

(fiveam:test gate-premise-blocks-and-restores-layer-3-facts
  (let* ((design "design/common-mux-v0")
         (tms (jbuild (list (jfact 10 :cluster-id design) (jfact 11 :cluster-id design))
                      (list (jjust 10 '() :support :human) (jjust 11 (list 10 *gate*)))
                      :gate-premises (list (cons *gate* nil)))))
    (fiveam:is (string= *gate* (cartulary.jtms:gate-premise-id "synth/common-mux@rev1")))
    (signals-validation ("synth_revision") (cartulary.jtms:gate-premise-id "Not A Rev"))
    (fiveam:is (not (in-p tms 11)))
    (fiveam:is (equal '(:blocked nil) (projection tms 11)))
    (let ((updates (cartulary.jtms:status-updates tms)))
      (fiveam:is (equal (list (list :fact-id (fid 11) :status :blocked)) updates))
      (cartulary.jtms:note-status-updates tms updates))
    (multiple-value-bind (went-in went-out) (cartulary.jtms:set-premise tms *gate* t)
      (fiveam:is (equal (list (fid 11) *gate*) went-in))
      (fiveam:is (null went-out)))
    (fiveam:is (equal '(:active nil) (projection tms 11)))
    (fiveam:is (equal (list (list :fact-id (fid 11) :status :active)) (cartulary.jtms:status-updates tms)))
    (cartulary.jtms:note-status-updates tms (cartulary.jtms:status-updates tms))
    (cartulary.jtms:set-premise tms *gate* nil)
    (fiveam:is (equal '(:blocked nil) (projection tms 11)))
    (cartulary.jtms:retract-node tms (fid 10))
    (fiveam:is (equal (list :retracted (fid 10)) (projection tms 11))
               "a retracted root outranks a closed gate")))

(fiveam:test unknown-gate-is-out
  (let ((tms (jbuild (list (jfact 20)) (list (jjust 20 (list "gate:synth/other@rev3"))))))
    (fiveam:is (not (in-p tms 20)))
    (fiveam:is (equal '(:blocked nil) (projection tms 20)))))

(fiveam:test load-respects-persisted-retractions
  (let ((tms (jbuild (list (jfact 1 :status :retracted :cause 1)
                           (jfact 2 :status :retracted :cause 1)
                           (jfact 3 :status :retracted :cause 1)
                           (jfact 4 :status :disputed)
                           (jfact 5 :status :retracted))
                     (list (jjust 2 '(1)) (jjust 3 '(4)) (jjust 4 '() :support :source)))))
    (fiveam:is (not (in-p tms 1)) "a self-caused retraction is a retracted root")
    (fiveam:is (not (in-p tms 2)))
    (fiveam:is (not (in-p tms 5)) "a retraction without cause is a retracted root")
    (fiveam:is (in-p tms 3) "a stale cascaded status is recomputed")
    (fiveam:is (equal '(:disputed nil) (projection tms 4)) "IN keeps :disputed")
    (fiveam:is (equal (list (list :fact-id (fid 3) :status :active)) (cartulary.jtms:status-updates tms)))))

(fiveam:test explain-tree-matches-tool-schema
  (let* ((premise-a (jfact 1 :source-ref "wikipedia:PDP-11"))
         (premise-b (jfact 2 :source-ref "bitsavers:pdp11-handbook"))
         (derived (jfact 3))
         (tms (jbuild (list premise-a premise-b derived (jfact 7) (jfact 8) (jfact 9))
                      (list (jjust 1 '() :support :source) (jjust 2 '() :support :source)
                            (jjust 3 '(1 2) :rule-name "inherit-made-by")
                            (jjust 7 '(8)) (jjust 8 '(7))
                            (jjust 9 (list 1 *gate*) :support :derivation))
                      :gate-premises (list (cons *gate* t))))
         (tree (cartulary.jtms:explain-tree tms (fid 3))))
    (fiveam:is (string= (fid 3) (gethash "fact_id" tree)))
    (fiveam:is (string= "active" (gethash "status" tree)))
    (fiveam:is (string= "rule" (gethash "support" tree)))
    (fiveam:is (string= "inherit-made-by" (gethash "rule" tree)))
    (fiveam:is (eq 'null (gethash "source" tree)))
    (let ((antecedents (gethash "antecedents" tree)))
      (fiveam:is (= 2 (length antecedents)))
      (fiveam:is (equal (list (fid 1) (fid 2)) (map 'list (lambda (n) (gethash "fact_id" n)) antecedents)))
      (fiveam:is (string= "source" (gethash "support" (aref antecedents 0))))
      (fiveam:is (string= "wikipedia:PDP-11" (gethash "source" (aref antecedents 0))))
      (fiveam:is (zerop (length (gethash "antecedents" (aref antecedents 0))))))
    (let ((schema (gw::tool-output-schema (gw::find-tool "explain"))))
      (dolist (n '(3 7 9))
        (let ((output (json-object "fact" (wire-form (jfact n))
                                   "tree" (cartulary.jtms:explain-tree tms (fid n)))))
          (fiveam:is (null (instance-errors output schema)) "~D: ~S" n (instance-errors output schema))
          (fiveam:is (null (instance-errors (parse-json (json-string output)) schema))))))
    (let* ((cycle (cartulary.jtms:explain-tree tms (fid 7)))
           (inner (aref (gethash "antecedents" cycle) 0)))
      (fiveam:is (string= "retracted" (gethash "status" cycle)))
      (fiveam:is (string= (fid 8) (gethash "fact_id" inner)))
      (fiveam:is (zerop (length (gethash "antecedents" (aref (gethash "antecedents" inner) 0))))
                 "the cycle is cut where it repeats"))
    (let ((gate-node (aref (gethash "antecedents" (cartulary.jtms:explain-tree tms (fid 9))) 1)))
      (fiveam:is (string= *gate* (gethash "fact_id" gate-node)))
      (fiveam:is (eq 'null (gethash "status" gate-node))))
    (fiveam:is (eq :signalled (handler-case (cartulary.jtms:explain-tree tms (fid 999))
                                (fact-not-found () :signalled))))
    (fiveam:is (eq :signalled (handler-case (cartulary.jtms:retract-node tms (fid 999))
                                (fact-not-found () :signalled))))))

(defun thousand-node-jtms ()
  (let ((facts (loop for n from 0 below 1000 collect (jfact n)))
        (justifications
          (append (loop for n from 0 below 100 collect (jjust n '() :support :source))
                  (loop for n from 100 below 1000
                        collect (jjust n (list (1- n) (floor n 2)))
                        when (zerop (mod n 7))
                          collect (jjust n (list (mod n 100)))))))
    (jbuild facts justifications)))

(fiveam:test thousand-node-relabel-under-one-millisecond
  (let ((tms (thousand-node-jtms))
        (runs 500))
    (fiveam:is (= 1000 (length (cartulary.jtms:in-node-ids tms))))
    (dotimes (i 50) (cartulary.jtms:relabel tms))
    (let* ((start (get-internal-real-time))
           (_ (dotimes (i runs) (cartulary.jtms:relabel tms)))
           (seconds (/ (- (get-internal-real-time) start) internal-time-units-per-second runs)))
      (declare (ignore _))
      (format t "~&    JTMS relabel, 1,000 nodes: ~,1F µs per run~%" (* 1e6 seconds))
      (fiveam:is (< seconds 1/1000) "relabel took ~,3F ms" (* 1000 seconds)))
    (let ((cascaded (cartulary.jtms:retract-node tms (fid 99))))
      (fiveam:is (plusp (length cascaded)))
      (fiveam:is (not (in-p tms 99)))
      (fiveam:is (in-p tms 98))
      (fiveam:is (not (member (fid 99) cascaded :test #'string=)))
      (fiveam:is (every (lambda (id) (equal (list :retracted (fid 99))
                                            (multiple-value-list (cartulary.jtms:projected-status tms id))))
                        cascaded)))))

(fiveam:test disable-justification-alternatives-and-restoration
  (let* ((f1 (jfact 1 :source-ref "src-a"))
         (f2 (jfact 2))
         (j1a (make-instance 'justification :id (fid 9001) :fact-id (fid 1) :support :source
                                            :detail (json-object "source_ref" "src-a")))
         (j1b (make-instance 'justification :id (fid 9002) :fact-id (fid 1) :support :source
                                            :detail (json-object "source_ref" "src-b")))
         (j2 (make-instance 'justification :id (fid 9003) :fact-id (fid 2) :support :rule
                                           :rule-name "derive-f2" :antecedents (list (fid 1))))
         (tms (jbuild (list f1 f2) (list j1a j1b j2))))
    (fiveam:is (in-p tms 1))
    (fiveam:is (in-p tms 2))
    ;; Explain exposes mnemonic and alternatives.
    (let ((tree (cartulary.jtms:explain-tree tms (fid 1))))
      (fiveam:is (stringp (gethash "mnemonic" tree)))
      (fiveam:is (= 1 (length (gethash "alternatives" tree))))
      (fiveam:is (eq t (gethash "enabled" (aref (gethash "alternatives" tree) 0)))))
    ;; Disabling one justification keeps f1 and f2 IN.
    (multiple-value-bind (fact-id went-out) (cartulary.jtms:disable-justification tms (fid 9001))
      (fiveam:is (string= (fid 1) fact-id))
      (fiveam:is (null went-out))
      (fiveam:is (in-p tms 1))
      (fiveam:is (in-p tms 2))
      (let* ((tree (cartulary.jtms:explain-tree tms (fid 1)))
             (alt (aref (gethash "alternatives" tree) 0)))
        (fiveam:is (string= "src-b" (gethash "source" tree)))
        (fiveam:is (string= "source:src-b" (gethash "mnemonic" tree)))
        (fiveam:is (string= (fid 9001) (gethash "id" alt)))
        (fiveam:is (null (gethash "enabled" alt)))))
    ;; Disabling the last justification drops f1 and f2 OUT WITHOUT permanent retraction.
    (multiple-value-bind (fact-id went-out) (cartulary.jtms:disable-justification tms (fid 9002))
      (fiveam:is (string= (fid 1) fact-id))
      (fiveam:is (equal (list (fid 1) (fid 2)) went-out))
      (fiveam:is (not (in-p tms 1)))
      (fiveam:is (not (in-p tms 2)))
      (fiveam:is (not (cartulary.jtms:node-permanently-retracted-p tms (fid 1))))
      (fiveam:is (equal (list :retracted (fid 1)) (projection tms 1)))
      (fiveam:is (equal (list :retracted (fid 1)) (projection tms 2))))
    ;; Snapshot reload with all justifications disabled preserves non-permanent status.
    (let* ((disabled-a (make-instance 'justification :id (fid 9001) :fact-id (fid 1) :support :source
                                                     :detail (json-object "source_ref" "src-a" "disabled" t)))
           (disabled-b (make-instance 'justification :id (fid 9002) :fact-id (fid 1) :support :source
                                                     :detail (json-object "source_ref" "src-b" "disabled" t)))
           (reloaded (jbuild (list (jfact 1 :status :retracted :cause 1)
                                   (jfact 2 :status :retracted :cause 1))
                             (list disabled-a disabled-b j2))))
      (fiveam:is (not (in-p reloaded 1)))
      (fiveam:is (not (in-p reloaded 2)))
      (fiveam:is (not (cartulary.jtms:node-permanently-retracted-p reloaded (fid 1))))
      ;; Adding a fresh enabled justification restores BOTH f1 and f2 cleanly.
      (cartulary.jtms:add-justification-record
       reloaded (make-instance 'justification :id (fid 9004) :fact-id (fid 1) :support :source
                                              :detail (json-object "source_ref" "src-c")))
      (multiple-value-bind (went-in went-out) (cartulary.jtms:relabel reloaded)
        (fiveam:is (equal (list (fid 1) (fid 2)) went-in))
        (fiveam:is (null went-out))
        (fiveam:is (in-p reloaded 1))
        (fiveam:is (in-p reloaded 2))))))

;;; Wave B3: Non-monotonic OUT-list JTMS & Clausal LTMS tests

(fiveam:test non-monotonic-out-list-default-retraction-and-reactivation
  ;; Default rule: tweety can-fly (3) <- is-bird (1), NOT is-penguin (2).
  (let* ((f-bird (jfact 1 :source-ref "field-guide"))
         (f-peng (jfact 2 :source-ref "zoo-note"))
         (f-fly  (jfact 3))
         (j-bird (make-instance 'justification :id (fid 9101) :fact-id (fid 1) :support :source))
         ;; Exception f-peng initially disabled / OUT
         (j-peng (make-instance 'justification :id (fid 9102) :fact-id (fid 2) :support :source
                                               :detail (json-object "disabled" t)))
         (j-fly  (make-instance 'justification :id (fid 9103) :fact-id (fid 3) :support :rule
                                               :rule-name "default-birds-fly"
                                               :antecedents (list (fid 1))
                                               :out-antecedents (list (fid 2))))
         (tms (jbuild (list f-bird f-peng f-fly) (list j-bird j-peng j-fly))))
    ;; Initially: bird is IN, penguin is OUT -> default can-fly is IN!
    (fiveam:is-true (cartulary.jtms:jtms-has-out-antecedents-p tms))
    (fiveam:is (in-p tms 1))
    (fiveam:is (not (in-p tms 2)))
    (fiveam:is (in-p tms 3))
    ;; explain-tree surfaces out_antecedents and matches tool schema!
    (let* ((tree (cartulary.jtms:explain-tree tms (fid 3)))
           (outs (gethash "out_antecedents" tree)))
      (fiveam:is (string= "in" (gethash "label" tree)))
      (fiveam:is (= 1 (length outs)))
      (fiveam:is (string= (fid 2) (gethash "fact_id" (aref outs 0))))
      (fiveam:is (string= "out" (gethash "label" (aref outs 0))))
      (let ((output (json-object "fact" (wire-form f-fly) "tree" tree)))
        (fiveam:is (null (instance-errors output (gw::tool-output-schema (gw::find-tool "explain")))))))
    ;; Now assert exception (is-penguin becomes IN) -> default can-fly drops OUT!
    (let ((j-peng-live (make-instance 'justification :id (fid 9104) :fact-id (fid 2) :support :source)))
      (cartulary.jtms:add-justification-record tms j-peng-live)
      (multiple-value-bind (went-in went-out) (cartulary.jtms:relabel tms)
        (fiveam:is (equal (list (fid 2)) went-in))
        (fiveam:is (equal (list (fid 3)) went-out))
        (fiveam:is (in-p tms 2))
        (fiveam:is (not (in-p tms 3))))
      ;; Unjustify the exception -> default can-fly automatically RE-ACTIVATES (OUT -> IN)!
      (multiple-value-bind (fact-id went-out went-in) (cartulary.jtms:disable-justification tms (fid 9104))
        (fiveam:is (string= (fid 2) fact-id))
        (fiveam:is (equal (list (fid 2)) went-out))
        (fiveam:is (equal (list (fid 3)) went-in))
        (fiveam:is (not (in-p tms 2)))
        (fiveam:is (in-p tms 3))))
    ;; Re-add exception and retract-node it -> default can-fly comes back IN again!
    (cartulary.jtms:add-justification tms (fid 2) '() :support :source)
    (cartulary.jtms:relabel tms)
    (fiveam:is (not (in-p tms 3)))
    (cartulary.jtms:retract-node tms (fid 2))
    (fiveam:is (in-p tms 3))))

(fiveam:test well-founded-odd-negative-cycles-yield-unknown
  ;; 1-cycle: A <- NOT A; 3-cycle: B <- NOT C, C <- NOT D, D <- NOT B; Stratified: E <- NOT F (F is OUT)
  (let* ((facts (loop for n from 1 to 6 collect (jfact n)))
         (justs (list (make-instance 'justification :id (fid 9201) :fact-id (fid 1) :support :rule
                                                    :out-antecedents (list (fid 1)))
                      (make-instance 'justification :id (fid 9202) :fact-id (fid 2) :support :rule
                                                    :out-antecedents (list (fid 3)))
                      (make-instance 'justification :id (fid 9203) :fact-id (fid 3) :support :rule
                                                    :out-antecedents (list (fid 4)))
                      (make-instance 'justification :id (fid 9204) :fact-id (fid 4) :support :rule
                                                    :out-antecedents (list (fid 2)))
                      (make-instance 'justification :id (fid 9205) :fact-id (fid 5) :support :rule
                                                    :out-antecedents (list (fid 6)))
                      (make-instance 'justification :id (fid 9206) :fact-id (fid 6) :support :source
                                                    :detail (json-object "disabled" t))))
         (tms (jbuild facts justs)))
    (dolist (n '(1 2 3 4))
      (fiveam:is (not (in-p tms n)))
      (fiveam:is-true (cartulary.jtms:node-unknown-p tms (fid n)))
      (fiveam:is (string= "unknown" (gethash "label" (cartulary.jtms:explain-tree tms (fid n))))))
    (fiveam:is (equal (mapcar #'fid '(1 2 3 4)) (cartulary.jtms:unknown-node-ids tms)))
    (fiveam:is (in-p tms 5) "stratified negation outside the odd cycle stays :in")
    (fiveam:is (not (in-p tms 6)))
    (fiveam:is (not (cartulary.jtms:node-unknown-p tms (fid 6))))))

(fiveam:test clausal-ltms-unit-propagation-one-of-and-nogoods
  ;; 1. Unit propagation & one-of choice clause
  (let ((ltms (cartulary.ltms:make-ltms)))
    (cartulary.ltms:add-one-of ltms '("color-red" "color-green" "color-blue") :mnemonic "node-color")
    (cartulary.ltms:assert-false ltms "color-red" :premise t)
    (cartulary.ltms:assert-false ltms "color-blue" :premise t)
    (multiple-value-bind (contradictions nogoods) (cartulary.ltms:propagate ltms)
      (fiveam:is (null contradictions))
      (fiveam:is (null nogoods))
      (fiveam:is (eq :false (cartulary.ltms:node-truth ltms "color-red")))
      (fiveam:is (eq :false (cartulary.ltms:node-truth ltms "color-blue")))
      (fiveam:is (eq :true (cartulary.ltms:node-truth ltms "color-green"))
                 "unit propagation forces the last remaining one-of choice to :true")))
  ;; 2. Multi-hop derivation leading to contradiction -> nogood & root culprit premises!
  (let ((ltms (cartulary.ltms:make-ltms)))
    (cartulary.ltms:assert-true ltms "p1" :premise t)
    (cartulary.ltms:assert-true ltms "p2" :premise t)
    (cartulary.ltms:assert-true ltms "p3" :premise t)
    (cartulary.ltms:add-implication ltms '("p1") "d1" :rule-name "r-a")
    (cartulary.ltms:add-implication ltms '("p2") "d2" :rule-name "r-b")
    (cartulary.ltms:add-at-most-one ltms '("d1" "d2") :mnemonic "single-valued:x:year")
    (multiple-value-bind (contradictions nogoods) (cartulary.ltms:propagate ltms)
      (fiveam:is (= 1 (length contradictions)))
      (fiveam:is (= 1 (length nogoods)))
      (fiveam:is (equal '("p1" "p2") (cartulary.ltms:contradiction-culprits (first contradictions)))
                 "culprits trace back through derived d1/d2 to root premises p1 and p2, excluding unrelated p3")
      (fiveam:is-true (cartulary.ltms:ltms-clause-nogood-p (first nogoods)))
      (fiveam:is (search "p1" (cartulary.ltms:contradiction-summary (first contradictions))))))
  ;; 3. Direct truth conflict marks node :contradictory
  (let ((ltms (cartulary.ltms:make-ltms)))
    (cartulary.ltms:assert-true ltms "x" :premise t)
    (cartulary.ltms:assert-false ltms "x" :premise t)
    (multiple-value-bind (contradictions nogoods) (cartulary.ltms:propagate ltms)
      (declare (ignore nogoods))
      (fiveam:is (= 1 (length contradictions)))
      (fiveam:is (eq :contradictory (cartulary.ltms:node-truth ltms "x"))))))

(fiveam:test non-monotonic-defeasible-defeat-survives-reload-and-node-label-api
  ;; 1. Exported jtms:node-label takes (jtms id) and returns :in / :out / :unknown / nil
  (let* ((f-bird (jfact 1 :source-ref "guide"))
         (f-peng (jfact 2 :source-ref "zoo"))
         (f-fly  (jfact 3))
         (f-odd  (jfact 4))
         (j-bird (make-instance 'justification :id (fid 9301) :fact-id (fid 1) :support :source))
         (j-peng (make-instance 'justification :id (fid 9302) :fact-id (fid 2) :support :source))
         (j-fly  (make-instance 'justification :id (fid 9303) :fact-id (fid 3) :support :rule
                                               :rule-name "default-fly"
                                               :antecedents (list (fid 1))
                                               :out-antecedents (list (fid 2))))
         (j-odd  (make-instance 'justification :id (fid 9304) :fact-id (fid 4) :support :rule
                                               :rule-name "odd-self"
                                               :out-antecedents (list (fid 4))))
         (tms (jbuild (list f-bird f-peng f-fly f-odd) (list j-bird j-peng j-fly j-odd))))
    (fiveam:is (eq :in (cartulary.jtms:node-label tms (fid 1))))
    (fiveam:is (eq :in (cartulary.jtms:node-label tms (fid 2))))
    (fiveam:is (eq :out (cartulary.jtms:node-label tms (fid 3))))
    (fiveam:is (eq :unknown (cartulary.jtms:node-label tms (fid 4))))
    (fiveam:is (null (cartulary.jtms:node-label tms (fid 999))))
    ;; 2. Defeasibly-defeated fact and :unknown cycle fact project to :blocked (NOT :retracted with cause nil)
    (fiveam:is (equal '(:blocked nil) (projection tms 3)))
    (fiveam:is (equal '(:blocked nil) (projection tms 4)))
    ;; 3. Persist projected statuses into a reloaded snapshot: NEITHER node is permanently retracted!
    (let* ((reloaded (jbuild (list (jfact 1 :status :active)
                                   (jfact 2 :status :active)
                                   (jfact 3 :status :blocked)
                                   (jfact 4 :status :blocked))
                             (list j-bird j-peng j-fly j-odd))))
      (fiveam:is (not (in-p reloaded 3)))
      (fiveam:is (not (cartulary.jtms:node-permanently-retracted-p reloaded (fid 3))))
      (fiveam:is (not (cartulary.jtms:node-permanently-retracted-p reloaded (fid 4))))
      ;; Retracting the defeating out-antecedent AFTER reload restores f-fly to IN!
      (cartulary.jtms:retract-node reloaded (fid 2))
      (fiveam:is (in-p reloaded 3))
      (fiveam:is (eq :in (cartulary.jtms:node-label reloaded (fid 3))))
      (fiveam:is (equal '(:active nil) (projection reloaded 3))))))
