;;;; Spike S2: WM templates and rules in a package separate from cl-user.

(defpackage #:cartulary.rules
  (:use #:lisa-lisp)
  (:export #:install-rules #:rule-names #:+template-names+))

(in-package #:cartulary.rules)

(deftemplate entity ()
  (slot qid) (slot cluster-id) (slot slug) (slot canonical-name) (slot type-slug)
  (slot meta-kind) (slot stub-p) (slot created-by) (slot summary) (slot alias-count))

(deftemplate triple ()
  (slot id) (slot cluster-id) (slot subject) (slot predicate) (slot object-kind)
  (slot object-qid) (slot object-value) (slot status) (slot asserted-by)
  (slot confidence) (slot source-ref))

(deftemplate schema-card ()
  (slot cluster-id) (slot type-slug) (slot predicate) (slot cardinality)
  (slot value-kind) (slot inverse) (slot parent-type) (slot meta-kind)
  (slot required) (slot description) (slot rank))

(deftemplate anchor ()
  (slot id) (slot cluster-id) (slot anchor-key) (slot kind) (slot locator)
  (slot title) (slot coverage-status) (slot rationale) (slot created-at)
  (slot seeded-by))

(deftemplate cq-status ()
  (slot cluster-id) (slot cq-code) (slot status) (slot connected)
  (slot supporting-count) (slot missing-meta-kinds) (slot rationale)
  (slot resolved-by) (slot resolved-at) (slot pack))

(deftemplate synth-import ()
  (slot synth-cluster) (slot source-cluster) (slot source-qid) (slot source-type)
  (slot meta-kind) (slot weight) (slot status) (slot imported-rev) (slot stub-p)
  (slot slug))

(deftemplate alignment ()
  (slot id) (slot synth-cluster) (slot left) (slot right) (slot rel)
  (slot invariants) (slot notes) (slot agent-id) (slot created-at) (slot status))

(deftemplate derivation ()
  (slot id) (slot lineage-id) (slot synth-cluster) (slot operator) (slot status)
  (slot rationale) (slot profile-id) (slot supersedes) (slot target-qid)
  (slot created-at))

(deftemplate derivation-input ()
  (slot derivation-id) (slot source-qid) (slot role) (slot synth-cluster)
  (slot operator) (slot status) (slot order) (slot note) (slot lineage-id)
  (slot profile-id))

(deftemplate profile-weight ()
  (slot profile-id) (slot synth-cluster) (slot source-cluster) (slot weight)
  (slot axis) (slot active) (slot name) (slot revision) (slot note)
  (slot created-at))

(deftemplate effective-invariant ()
  (slot id) (slot synth-cluster) (slot qid) (slot family) (slot statement)
  (slot applies-to) (slot origin-derivation) (slot status) (slot source-qid)
  (slot resolved-by))

(deftemplate effective-relation ()
  (slot id) (slot synth-cluster) (slot subject) (slot predicate) (slot object)
  (slot origin-derivation) (slot status) (slot family) (slot cardinality)
  (slot note))

(deftemplate conflict-resolution ()
  (slot id) (slot synth-cluster) (slot family) (slot invariant-a)
  (slot invariant-b) (slot resolver-qid) (slot derivation-id) (slot status)
  (slot note) (slot created-at))

(deftemplate finding ()
  (slot kind) (slot cluster) (slot severity) (slot subject) (slot subjects)
  (slot detail) (slot rule) (slot created-at) (slot status) (slot key))

(defparameter +template-names+
  '(entity triple schema-card anchor cq-status synth-import alignment derivation
    derivation-input profile-weight effective-invariant effective-relation
    conflict-resolution finding))

(defun install-rules (&optional (only :all))
  (flet ((wanted (name) (or (eq only :all) (member name only))))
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
