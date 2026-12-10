(in-package #:cartulary.gateway)

(defun register-synthesis-handlers (registry kb)
  "Install the synthesis tools, using the server context when KB is NIL."
  (flet ((install (name function positional &rest keywords)
           (install-tool-handler registry kb name function positional
                                 :keywords keywords :output-mode :synthesize :defer-json nil)))
    (install "record_alignment" #'cartulary.engine:record-alignment '("synth_cluster")
             :left :right :alignment-rel :distinguishing-invariants :notes)
    (install "apply_derivation" #'cartulary.engine:apply-derivation '("synth_cluster")
             :operator :source-entities :rationale :target :targets :connects :by :until
             :reason :dropped-invariants :added-invariants :supersedes)
    (install "reweight_synthesis_profile" #'cartulary.engine:reweight-synthesis-profile '("synth_cluster")
             :profile-name :source-weights :design-axes)
    (install "diff_synthesis" #'cartulary.engine:diff-synthesis '("rev_a" "rev_b"))
    (install "suggest_merge" #'cartulary.engine:suggest-merge '("synth_cluster")))
  registry)

(export 'register-synthesis-handlers)

(register-synthesis-handlers *tool-handlers* nil)
