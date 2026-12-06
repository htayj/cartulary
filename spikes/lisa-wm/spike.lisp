;;;; Spike S2: LISA working-memory and performance spike.
;;;; Run: agent-job -- nix develop -c scripts/sbcl --non-interactive --load spikes/lisa-wm/spike.lisp

(defpackage #:spike (:use #:cl))
(in-package #:spike)

(defparameter *dir* (make-pathname :name nil :type nil :defaults *load-truename*))
(defvar *checks* nil)
(setf *print-length* 8 *print-level* 4)
(setf sb-ext:*invoke-debugger-hook*
      (lambda (c h) (declare (ignore h))
        (format t "~&FATAL: ~A~%" c) (sb-ext:exit :code 2 :abort t)))

(defun check (name ok &optional detail)
  (push (list name ok detail) *checks*)
  (format t "~&[~A] ~A~@[ -- ~A~]~%" (if ok "PASS" "FAIL") name detail)
  ok)

(defun heading (fmt &rest args)
  (format t "~&~%=== ~?~%" fmt args))

(defun lock-state ()
  (list :cl (sb-ext:package-locked-p :common-lisp)
        :cl-user (sb-ext:package-locked-p :cl-user)))

;;; ---------------------------------------------------------------- claim 5a
(heading "5a. package locks around loading LISA")
(format t "SBCL ~A, internal-time-units-per-second ~D~%"
        (lisp-implementation-version) internal-time-units-per-second)
(defparameter *pre-load-locks* (lock-state))
(format t "before loading lisa: ~S~%" *pre-load-locks*)
(let ((start (get-internal-real-time)))
  (asdf:load-system "lisa")
  (format t "asdf:load-system lisa: ~,1F ms~%"
          (/ (* 1000.0 (- (get-internal-real-time) start)) internal-time-units-per-second)))
(defparameter *post-load-locks* (lock-state))
(format t "after loading lisa:  ~S~%" *post-load-locks*)
(check "lisa load leaves :common-lisp unlocked (re-lock is required)"
       (not (getf *post-load-locks* :cl)))
(check "lisa load leaves :cl-user unlocked" (not (getf *post-load-locks* :cl-user)))
(check "lisa-lisp package exists" (find-package "LISA-LISP"))

(sb-ext:lock-package :common-lisp)
(sb-ext:lock-package :cl-user)
(check "lock-package :common-lisp + :cl-user succeed after load"
       (and (sb-ext:package-locked-p :common-lisp) (sb-ext:package-locked-p :cl-user))
       (format nil "~S" (lock-state)))
(check "lock enforced: intern new symbol in COMMON-LISP signals"
       (handler-case (progn (intern "SPIKE-PROBE-SYMBOL" :common-lisp) nil)
         (sb-ext:package-lock-violation () t)))
(check "lock enforced: redefining cl:car signals"
       (handler-case (progn (eval '(defun cl:car (x) x)) nil)
         (sb-ext:package-lock-violation () t)))
(check "lock enforced: intern new symbol in CL-USER signals"
       (handler-case (progn (intern "SPIKE-PROBE-SYMBOL" :cl-user) nil)
         (sb-ext:package-lock-violation () t)))
(check "lock-package is idempotent"
       (progn (sb-ext:lock-package :common-lisp) (sb-ext:package-locked-p :common-lisp)))

;;; ---------------------------------------------------------------- claim 5b
(heading "5b. define rules in cartulary.rules with CL and CL-USER locked")
(load (merge-pathnames "rules.lisp" *dir*))
(check "cartulary.rules uses lisa-lisp"
       (member (find-package "LISA-LISP") (package-use-list "CARTULARY.RULES")))
(check "assert in cartulary.rules is lisa:assert (shadowed)"
       (eq (find-symbol "ASSERT" "CARTULARY.RULES") (find-symbol "ASSERT" "LISA")))
(check "cl:assert still reachable by qualification"
       (eq (find-symbol "ASSERT" "COMMON-LISP") 'cl:assert))
(check "14 templates defined as CLOS classes"
       (every (lambda (n) (typep (find-class n nil) 'standard-class))
              cartulary.rules:+template-names+))
(format t "template slot counts (direct, own): ~{~A~^ ~}~%"
        (mapcar (lambda (n)
                  (format nil "~(~A~):~D" n
                          (length (sb-mop:class-direct-slots (find-class n)))))
                cartulary.rules:+template-names+))
(check "every template has >= 10 slots"
       (every (lambda (n) (>= (length (sb-mop:class-direct-slots (find-class n))) 10))
              cartulary.rules:+template-names+))

(load (merge-pathnames "lib.lisp" *dir*))

;;; ---------------------------------------------------------------- claim 3
(heading "3. rules with not/test produce the oracle's findings")
(defparameter *fx-1k* (make-fixture 1000))
(let* ((e (build-engine)) (o (oracle *fx-1k*)))
  (load-records e *fx-1k*)
  (let ((fired (run-engine e)) (got (finding-keys e)))
    (format t "records ~D, rules fired ~D, oracle findings ~D, by kind ~S~%"
            (length *fx-1k*) fired (length o) (count-by-kind o))
    (check "five rule kinds all produce findings on the fixture"
           (= 5 (length (count-by-kind o))))
    (check "LISA findings == plain-CL oracle (1k)" (equal got o)
           (format nil "lisa ~D vs oracle ~D" (length got) (length o)))))

;;; ---------------------------------------------------------------- claim 1
(heading "1. two engines in one image")
(let* ((a (build-engine)) (b (build-engine))
       (rules-a (length (lisa::get-rule-list a))) (rules-b (length (lisa::get-rule-list b))))
  (check "both engines get the 5 rules" (and (= rules-a 5) (= rules-b 5))
         (format nil "~D / ~D" rules-a rules-b))
  (check "distinct engine objects" (not (eq a b)))
  (let ((fa (make-fixture 1000 :seed 1 :cluster "alpha"))
        (fb (make-fixture 1000 :seed 2 :cluster "beta")))
    (load-records a fa)
    (check "B working memory untouched by loading A"
           (zerop (length (lisa::get-fact-list b)))
           (format nil "A has ~D facts, B has ~D" (length (lisa::get-fact-list a))
                   (length (lisa::get-fact-list b))))
    (check "running B with empty WM fires nothing" (zerop (run-engine b)))
    (load-records b fb)
    (run-engine a) (run-engine b)
    (let ((ka (finding-keys a)) (kb (finding-keys b)))
      (check "A findings == oracle(A)" (equal ka (oracle fa)))
      (check "B findings == oracle(B)" (equal kb (oracle fb)))
      (check "A findings never mention cluster beta"
             (notany (lambda (k) (search "beta#" k)) ka))
      (check "B findings never mention cluster alpha"
             (notany (lambda (k) (search "alpha#" k)) kb)))
    (let ((nb (length (lisa::get-fact-list b))))
      (lisa:with-inference-engine (a)
        (dolist (f (engine-facts a :triple)) (lisa:retract f)))
      (check "retracting every triple in A leaves B's WM size unchanged"
             (= nb (length (lisa::get-fact-list b)))))
    (lisa:with-inference-engine (a)
      (cartulary.rules::defrule only-in-a ()
        (cartulary.rules::cq-status (cartulary.rules::cq-code ?c))
        lisa:=>
        (cartulary.rules::assert
         (cartulary.rules::finding (cartulary.rules::kind :only-a)
                                   (cartulary.rules::subject ?c)))))
    (check "rule added to A is absent from B"
           (and (= 6 (length (lisa::get-rule-list a))) (= 5 (length (lisa::get-rule-list b)))))
    (let ((before-b (length (engine-facts b :finding))))
      (run-engine a) (run-engine b)
      (check "only-in-a fires 7 times in A and never in B"
             (and (= 7 (count-if (lambda (f) (eq (fval f :kind) :only-a)) (engine-facts a :finding)))
                  (zerop (count-if (lambda (f) (eq (fval f :kind) :only-a)) (engine-facts b :finding)))
                  (= before-b (length (engine-facts b :finding))))))))

(let* ((a (build-engine)) (b (build-engine))
       (fa (make-fixture 300 :seed 11 :cluster "ia")) (fb (make-fixture 300 :seed 12 :cluster "ib")))
  (loop for ra in fa for rb in fb
        do (load-records a (list ra)) (load-records b (list rb)))
  (loop for ra in (nthcdr (length fb) fa) do (load-records a (list ra)))
  (loop for rb in (nthcdr (length fa) fb) do (load-records b (list rb)))
  (run-engine b) (run-engine a)
  (check "interleaved asserts into A and B, runs in opposite order: both match oracle"
         (and (equal (finding-keys a) (oracle fa)) (equal (finding-keys b) (oracle fb)))))

(let* ((specs (loop for s from 100 below 104 collect (make-fixture 1000 :seed s :cluster (format nil "th~D" s))))
       (results (make-list (length specs)))
       (threads (loop for spec in specs for i from 0
                      collect (let ((spec spec) (i i))
                                (sb-thread:make-thread
                                 (lambda ()
                                   (handler-case
                                       (let ((e (build-engine)))
                                         (load-records e spec) (run-engine e)
                                         (setf (nth i results) (equal (finding-keys e) (oracle spec))))
                                     (error (c) (setf (nth i results) (format nil "~A" c))))))))))
  (mapc #'sb-thread:join-thread threads)
  (check "4 threads, one private engine each, concurrent load+run, all match oracle"
         (every (lambda (r) (eq r t)) results) (format nil "~S" results)))

;;; ---------------------------------------------------------------- claim 2
(heading "2. templates and plain CLOS classes with 10+ slots")
(let ((e (build-engine)))
  (lisa:with-inference-engine (e)
    (let ((inst (make-instance 'cartulary.rules::entity)))
      (check "template class instances are standard-objects"
             (typep inst 'standard-object))))
  (check "template slot count (own slots incl. inherited) >= 10"
         (every (lambda (n) (>= (length (sb-mop:class-slots (find-class n))) 10))
                cartulary.rules:+template-names+)))
(defclass wm-doc ()
  ((a :initarg :a :accessor wm-a) (b :initarg :b :accessor wm-b) (c :initarg :c :accessor wm-c)
   (d :initarg :d :accessor wm-d) (e :initarg :e :accessor wm-e) (f :initarg :f :accessor wm-f)
   (g :initarg :g :accessor wm-g) (h :initarg :h :accessor wm-h) (i :initarg :i :accessor wm-i)
   (j :initarg :j :accessor wm-j)))
(defvar *hit* nil)
(let ((e (lisa:make-inference-engine)))
  (lisa:with-inference-engine (e)
    (cartulary.rules::defrule clos-doc ()
      (spike::wm-doc (spike::a ?a) (spike::j ?j))
      lisa:=>
      (setf spike::*hit* (list ?a ?j)))
    (handler-case
        (progn (lisa:assert-instance (make-instance 'wm-doc :a 1 :b 2 :c 3 :d 4 :e 5 :f 6 :g 7 :h 8 :i 9 :j 10))
               (lisa:run))
      (error (c) (format t "plain CLOS assert-instance error: ~A~%" c))))
  (check "plain defclass (10 slots) asserted via assert-instance matches a rule"
         (equal *hit* '(1 10)) (format nil "~S" *hit*)))

;;; ---------------------------------------------------------------- claim 4
(defun pct (sorted p)
  (let ((n (length sorted)))
    (aref sorted (max 0 (1- (ceiling (* p n)))))))

(defun ms (units) (/ (* 1000.0d0 units) internal-time-units-per-second))

(defun summarize (label samples)
  (let ((v (sort (coerce samples 'vector) #'<)))
    (format t "  ~22A p50 ~9,2F ms   p95 ~9,2F ms   min ~9,2F   max ~9,2F   (n=~D)~%"
            label (ms (pct v .5)) (ms (pct v .95)) (ms (aref v 0)) (ms (aref v (1- (length v))))
            (length v))
    (list :p50 (ms (pct v .5)) :p95 (ms (pct v .95)))))

(defun measure-scale (label records reps)
  (heading "4. ~A: ~D facts, ~D reps" label (length records) reps)
  (let (build load run total consed gc)
    (dotimes (rep (+ reps 2))
      (sb-ext:gc :full t)
      (let* ((c0 (sb-ext:get-bytes-consed)) (g0 sb-ext:*gc-run-time*)
             (t0 (get-internal-real-time))
             (e (build-engine))
             (t1 (get-internal-real-time))
             (_ (load-records e records))
             (t2 (get-internal-real-time))
             (fired (run-engine e))
             (t3 (get-internal-real-time)))
        (declare (ignore _))
        (when (>= rep 2)
          (push (- t1 t0) build) (push (- t2 t1) load) (push (- t3 t2) run)
          (push (- t3 t0) total) (push (- (sb-ext:get-bytes-consed) c0) consed)
          (push (- sb-ext:*gc-run-time* g0) gc))
        (when (= rep 0) (format t "  (warm-up rep: fired ~D, findings ~D)~%" fired (length (engine-facts e :finding))))))
    (let ((s (list :build (summarize "engine build+rules" build)
                   :load (summarize "assert facts (load)" load)
                   :run (summarize "run (fire rules)" run)
                   :total (summarize "TOTAL build+load+run" total)
                   :gc (summarize "  of which GC time" gc))))
      (format t "  consed per rep: median ~,1F MB~%"
              (/ (aref (sort (coerce consed 'vector) #'<) (floor (length consed) 2)) 1048576.0))
      s)))

(defun measure-incremental (label records reps)
  (heading "4b. incremental: ~A loaded engine, tell 10 triples + run" label)
  (let ((e (build-engine)) (samples nil))
    (load-records e records) (run-engine e)
    (dotimes (rep reps)
      (let ((new (loop for i below 10
                       collect (rec 'triple :id (format nil "z-~D-~D" rep i) :cluster-id "bench"
                                            :subject "bench#e1" :predicate "t1/p3"
                                            :object-kind :literal :object-qid nil
                                            :object-value "x" :status :active
                                            :asserted-by "a" :confidence 1.0 :source-ref "s")))
            (t0 (get-internal-real-time)))
        (load-records e new) (run-engine e)
        (push (- (get-internal-real-time) t0) samples)))
    (summarize "tell10+run" samples)))

(defparameter *sweep-sizes* '(100 500 1000 2000 4000 10000))

(defun reps-for (rule-set n)
  (cond ((eq rule-set :linear) (cond ((<= n 1000) 40) ((<= n 4000) 20) (t 10)))
        (t (cond ((<= n 1000) 30) ((<= n 2000) 10) ((<= n 4000) 5) (t 3)))))

(defparameter *sweep* nil)
(dolist (rule-set '(:linear :all))
  (dolist (n *sweep-sizes*)
    (let* ((*rule-set* rule-set) (fx (make-fixture n)))
      (push (list rule-set n (length fx)
                  (measure-scale (format nil "rule-set ~A, target ~D" rule-set n) fx (reps-for rule-set n)))
            *sweep*))))

(defparameter *fx-ent1000* (make-fixture 6100))
(dolist (rule-set '(:linear :all))
  (let ((*rule-set* rule-set))
    (measure-scale (format nil "rule-set ~A, 1,000 ENTITIES" rule-set) *fx-ent1000*
                   (if (eq rule-set :linear) 15 3))))

(defparameter *fx-1k* (make-fixture 1000))
(defparameter *fx-10k* (make-fixture 10000))
(dolist (rule-set '(:linear :all))
  (let ((*rule-set* rule-set))
    (format t "~%[rule-set ~A]" rule-set)
    (measure-incremental "1k" *fx-1k* 50)
    (measure-incremental "10k" *fx-10k* (if (eq rule-set :linear) 20 3))))

(dolist (rule-set '(:linear :all))
  (let ((*rule-set* rule-set) (e nil))
    (setf e (build-engine))
    (load-records e *fx-10k*) (run-engine e)
    (check (format nil "10k findings == plain-CL oracle (rule-set ~A)" rule-set)
           (equal (finding-keys e) (oracle *fx-10k*)))))
(let ((*rule-set* :linear) (e nil) (fa (make-fixture 1000 :seed 7 :cluster "x")))
  (setf e (build-engine)) (load-records e fa) (run-engine e)
  (check "linear rule set matches oracle at 1k (seed 7)" (equal (finding-keys e) (oracle fa))))

;;; ---------------------------------------------------------------- baseline
(heading "4c. baseline: plain-CL oracle over the same records")
(let (samples)
  (dotimes (i 20) (let ((t0 (get-internal-real-time))) (oracle *fx-1k*) (push (- (get-internal-real-time) t0) samples)))
  (summarize "plain CL 1k" samples))
(let (samples)
  (dotimes (i 10) (let ((t0 (get-internal-real-time))) (oracle *fx-10k*) (push (- (get-internal-real-time) t0) samples)))
  (summarize "plain CL 10k" samples))

;;; ---------------------------------------------------------------- claim 5c
(heading "5c. locks still held after the whole run")
(check "COMMON-LISP and CL-USER still locked after define+load+run"
       (and (sb-ext:package-locked-p :common-lisp) (sb-ext:package-locked-p :cl-user))
       (format nil "~S" (lock-state)))
(check "no symbols were interned into CL-USER by the run"
       (null (let (syms) (do-symbols (s :cl-user) (when (and (eq (symbol-package s) (find-package :cl-user))
                                                             (search "SPIKE" (symbol-name s)))
                                                    (push s syms))) syms)))

(heading "summary")
(format t "~D checks, ~D failed~%" (length *checks*) (count-if-not #'second *checks*))
(dolist (c (reverse *checks*)) (unless (second c) (format t "FAILED: ~A ~@[(~A)~]~%" (first c) (third c))))
(sb-ext:exit :code (if (every #'second *checks*) 0 1))
