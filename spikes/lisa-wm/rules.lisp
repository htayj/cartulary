;;;; Spike S2: WM templates and rules in a package separate from cl-user.

(defpackage #:cartulary.rules
  (:use #:lisa-lisp)
  (:export #:install-rules #:rule-names #:+template-names+))

(in-package #:cartulary.rules)

(deftemplate entity ()
  (slot alias-count) (slot summary) (slot created-by) (slot stub-p) (slot meta-kind) (slot type-slug) (slot canonical-name) (slot slug) (slot cluster-id) (slot qid))

(deftemplate triple ()
  (slot source-ref) (slot confidence) (slot asserted-by) (slot status) (slot object-value) (slot object-qid) (slot object-kind) (slot predicate) (slot subject) (slot cluster-id) (slot id))

(deftemplate schema-card ()
  (slot rank) (slot description) (slot required) (slot meta-kind) (slot parent-type) (slot inverse) (slot value-kind) (slot cardinality) (slot predicate) (slot type-slug) (slot cluster-id))

(deftemplate anchor ()
  (slot seeded-by) (slot created-at) (slot rationale) (slot coverage-status) (slot title) (slot locator) (slot kind) (slot anchor-key) (slot cluster-id) (slot id))

(deftemplate cq-status ()
  (slot pack) (slot resolved-at) (slot resolved-by) (slot rationale) (slot missing-meta-kinds) (slot supporting-count) (slot connected) (slot status) (slot cq-code) (slot cluster-id))

(deftemplate synth-import ()
  (slot slug) (slot stub-p) (slot imported-rev) (slot status) (slot weight) (slot meta-kind) (slot source-type) (slot source-qid) (slot source-cluster) (slot synth-cluster))

(deftemplate alignment ()
  (slot status) (slot created-at) (slot agent-id) (slot notes) (slot invariants) (slot rel) (slot right) (slot left) (slot synth-cluster) (slot id))

(deftemplate derivation ()
  (slot created-at) (slot target-qid) (slot supersedes) (slot profile-id) (slot rationale) (slot status) (slot operator) (slot synth-cluster) (slot lineage-id) (slot id))

(deftemplate derivation-input ()
  (slot profile-id) (slot lineage-id) (slot note) (slot order) (slot status) (slot operator) (slot synth-cluster) (slot role) (slot source-qid) (slot derivation-id))

(deftemplate profile-weight ()
  (slot created-at) (slot note) (slot revision) (slot name) (slot active) (slot axis) (slot weight) (slot source-cluster) (slot synth-cluster) (slot profile-id))

(deftemplate effective-invariant ()
  (slot resolved-by) (slot source-qid) (slot status) (slot origin-derivation) (slot applies-to) (slot statement) (slot family) (slot qid) (slot synth-cluster) (slot id))

(deftemplate effective-relation ()
  (slot note) (slot cardinality) (slot family) (slot status) (slot origin-derivation) (slot object) (slot predicate) (slot subject) (slot synth-cluster) (slot id))

(deftemplate conflict-resolution ()
  (slot created-at) (slot note) (slot status) (slot derivation-id) (slot resolver-qid) (slot invariant-b) (slot invariant-a) (slot family) (slot synth-cluster) (slot id))

(deftemplate finding ()
  (slot key) (slot status) (slot created-at) (slot rule) (slot detail) (slot subjects) (slot subject) (slot severity) (slot cluster) (slot kind))

(defparameter +template-names+
  '(entity triple schema-card anchor cq-status synth-import alignment derivation
    derivation-input profile-weight effective-invariant effective-relation
    conflict-resolution finding))

;;; Loader-side pre-joined facts for the linear rule set (extra templates, not in the frozen 14).
(deftemplate facet-slot ()
  (slot present-count) (slot predicate) (slot cluster-id) (slot qid))

(deftemplate sv-pair ()
  (slot value-b) (slot value-a) (slot id-b) (slot id-a) (slot predicate)
  (slot cluster-id) (slot subject))

(defparameter +linear-rules+
  '(missing-expected-facet-linear dangling-stub-frontier single-valued-contradiction-linear
    unaccounted-source-entity invariant-conflict))

(defun install-rules (&optional (only :all))
  (flet ((wanted (name)
           (cond ((eq only :all) (not (member name '(missing-expected-facet-linear
                                                      single-valued-contradiction-linear))))
                 ((eq only :linear) (member name +linear-rules+))
                 (t (member name only)))))
    (when (wanted 'missing-expected-facet-linear)
      (defrule missing-expected-facet-linear ()
        (facet-slot (qid ?q) (cluster-id ?c) (predicate ?p) (present-count 0))
        =>
        (assert (finding (kind :missing-expected-facet) (cluster ?c) (severity :advisory)
                         (subject ?q) (detail ?p) (rule 'missing-expected-facet-linear)))))
    (when (wanted 'single-valued-contradiction-linear)
      (defrule single-valued-contradiction-linear ()
        (sv-pair (subject ?s) (cluster-id ?c) (id-a ?a) (id-b ?b) (value-a ?v1) (value-b ?v2))
        (test (not (equal ?v1 ?v2)))
        =>
        (assert (finding (kind :single-valued-contradiction) (cluster ?c) (severity :blocking)
                         (subject ?s) (detail (list ?a ?b))
                         (rule 'single-valued-contradiction-linear)))))
  (when (wanted 'missing-expected-facet)
   (defrule missing-expected-facet ()
    (entity (qid ?q) (cluster-id ?c) (type-slug ?t) (stub-p nil))
    (schema-card (cluster-id ?c) (type-slug ?t) (predicate ?p) (required t))
    (not (triple (cluster-id ?c) (subject ?q) (predicate ?p) (status :active)))
    =>
    (assert (finding (kind :missing-expected-facet) (cluster ?c) (severity :advisory)
                     (subject ?q) (detail ?p) (rule 'missing-expected-facet)))))

  (when (wanted 'dangling-stub-frontier)
   (defrule dangling-stub-frontier ()
    (entity (qid ?q) (cluster-id ?c) (stub-p t))
    (triple (cluster-id ?c) (object-qid ?q) (subject ?s) (id ?fid) (status :active))
    (test (not (equal ?s ?q)))
    =>
    (assert (finding (kind :frontier-stub) (cluster ?c) (severity :blocking)
                     (subject ?q) (detail ?fid) (rule 'dangling-stub-frontier)))))

  (when (wanted 'single-valued-contradiction)
   (defrule single-valued-contradiction ()
    (schema-card (cluster-id ?c) (predicate ?p) (cardinality :single))
    (triple (id ?a) (cluster-id ?c) (subject ?s) (predicate ?p) (object-value ?v1)
            (status :active))
    (triple (id ?b) (cluster-id ?c) (subject ?s) (predicate ?p) (object-value ?v2)
            (status :active))
    (test (string< ?a ?b))
    (test (not (equal ?v1 ?v2)))
    =>
    (assert (finding (kind :single-valued-contradiction) (cluster ?c)
                     (severity :blocking) (subject ?s) (detail (list ?a ?b))
                     (rule 'single-valued-contradiction)))))

  (when (wanted 'unaccounted-source-entity)
   (defrule unaccounted-source-entity ()
    (synth-import (synth-cluster ?sc) (source-qid ?q) (stub-p nil) (status :active))
    (not (derivation-input (synth-cluster ?sc) (source-qid ?q) (status :active)))
    (test (stringp ?q))
    =>
    (assert (finding (kind :unaccounted-source-entity) (cluster ?sc)
                     (severity :blocking) (subject ?q) (detail ?sc)
                     (rule 'unaccounted-source-entity)))))

  (when (wanted 'invariant-conflict)
   (defrule invariant-conflict ()
    (effective-invariant (id ?i1) (synth-cluster ?sc) (family ?f) (applies-to ?t))
    (effective-invariant (id ?i2) (synth-cluster ?sc) (family ?f) (applies-to ?t))
    (test (string< ?i1 ?i2))
    (not (conflict-resolution (synth-cluster ?sc) (family ?f)
                              (invariant-a ?i1) (invariant-b ?i2)))
    =>
    (assert (finding (kind :invariant-conflict) (cluster ?sc) (severity :blocking)
                     (subject ?t) (detail (list ?i1 ?i2)) (rule 'invariant-conflict)))))))

(defun rule-names ()
  '(missing-expected-facet dangling-stub-frontier single-valued-contradiction
    unaccounted-source-entity invariant-conflict))
