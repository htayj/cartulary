;;;; Cartulary systems and their source files.

(in-package #:asdf-user)

(defsystem "cartulary/core"
  :depends-on ("alexandria" "com.inuoe.jzon" "cl-ppcre" "bordeaux-threads" "uuid" "quri")
  :pathname "src/core/"
  :serial t
  :components ((:file "package")
               (:file "vocab")
               (:file "ids")
               (:file "conditions")
               (:file "model")
               (:file "changeset")
               (:file "snapshot")
               (:file "protocols")
               (:file "normalize")
               (:file "json")
               (:file "export")
               (:file "sexp")
               (:file "trig")
               (:file "statice-export")
               (:file "statice-import")
               (:file "joshua-export")
               (:file "lisp-export")))

(defsystem "cartulary/jtms"
  :depends-on ("cartulary/core")
  :pathname "src/jtms/"
  :serial t
  :components ((:file "jtms")
               (:file "ltms")))

(defsystem "cartulary/memory"
  :depends-on ("cartulary/core")
  :pathname "src/backends/memory/"
  :serial t
  :components ((:file "backend")
               (:file "codec")))

(defsystem "cartulary/postgres"
  :depends-on ("cartulary/core" "postmodern")
  :pathname "src/backends/postgres/"
  :serial t
  :components ((:file "backend")
               (:file "codec")
               (:static-file "schema.sql")))

(defsystem "cartulary/oxigraph"
  :depends-on ("cartulary/core" "dexador" "cl-base64")
  :pathname "src/backends/oxigraph/"
  :serial t
  :components ((:file "backend")
               (:file "vocab")
               (:file "sparql")
               (:file "codec")))

(defsystem "cartulary/lexical"
  :depends-on ("cartulary/core")
  :pathname "src/resolvers/lexical/"
  :serial t
  :components ((:file "trigram")
               (:file "resolver")))

(defsystem "cartulary/embedding"
  :depends-on ("cartulary/core" "dexador" "cl-base64" "ironclad")
  :pathname "src/resolvers/embedding/"
  :serial t
  :components ((:file "provider")
               (:file "vecindex")
               (:file "resolver")))

(defsystem "cartulary/engine"
  :depends-on ("cartulary/core" "cartulary/jtms")
  :pathname "src/"
  :serial t
  :components ((:module "engine" :serial t
                :components ((:file "package")
                             (:file "wm")
                             (:file "rules-baseline")
                             (:file "kb")
                             (:file "cluster-state")
                             (:file "query")
                             (:file "rules-declarative")
                             (:file "guards")
                             (:file "inference")
                             (:file "schema")
                             (:file "entities")
                             (:file "import")
                             (:file "findings")))
               (:module "catalog" :serial t
                :components ((:file "pillars")
                             (:file "rules-catalog")
                             (:file "anchors")
                             (:file "cq")
                             (:file "gate")
                             (:file "ops")))
               (:module "synthesis" :serial t
                :components ((:file "rules-synthesis")
                             (:file "alignment")
                             (:file "derivation")
                             (:file "revision")
                             (:file "diff")
                             (:file "design")))))

(defsystem "cartulary/gateway"
  :depends-on ("cartulary/engine" "hunchentoot")
  :pathname "src/gateway/"
  :serial t
  :components ((:file "package")
               (:file "json-rpc")
               (:file "schema-dsl")
               (:file "schemas-domain")
               (:file "tools")
               (:file "registry")
               (:file "mcp")
               (:file "ui")
               (:file "rest")
               (:file "handlers-baseline")
               (:file "handlers-catalog")
               (:file "handlers-synthesis")
               (:file "server")))

(defsystem "cartulary/seeders"
  :depends-on ("cartulary/core" "uiop")
  :pathname "src/seeders/"
  :serial t
  :components ((:file "anchors-json")
               (:file "asdf")
               (:file "openrpc")
               (:file "texinfo")
               (:file "info")
               (:file "clim-spec")
               (:file "main")))

(defsystem "cartulary/statice"
  :description "In-process Symbolics Statice 466 compatibility facade on Cartulary"
  :depends-on ("cartulary/core" "cartulary/engine" "cartulary/memory")
  :pathname "src/statice/"
  :serial t
  :components ((:file "package")
               (:file "conditions")
               (:file "schema")
               (:file "database")
               (:file "transaction")
               (:file "entity")
               (:file "query")
               (:file "interchange")))

(defsystem "cartulary/joshua"
  :description "In-process Symbolics Joshua 237.3 compatibility facade on Cartulary"
  :depends-on ("cartulary/core" "cartulary/jtms" "cartulary/engine")
  :pathname "src/joshua/"
  :serial t
  :components ((:file "package")
               (:file "syntax")
               (:file "predication")
               (:file "env")
               (:file "codec")
               (:file "unify")
               (:file "protocol")
               (:file "rules")))

(defsystem "cartulary/server"
  :depends-on ("cartulary/gateway"
               "cartulary/memory" "cartulary/postgres" "cartulary/oxigraph"
               "cartulary/lexical" "cartulary/embedding")
  :pathname "src/gateway/"
  :components ((:file "main")))

(defsystem "cartulary/tests"
  :depends-on ("cartulary/server" "cartulary/seeders"
               "cartulary/statice" "cartulary/joshua" "fiveam")
  :in-order-to ((test-op (load-op "cartulary/tests")))
  :pathname "tests/"
  :serial t
  :components ((:file "helpers")
               (:file "contract")
               (:file "backend-conformance")
               (:file "resolver-conformance")
               (:file "jtms")
               (:file "rules")
               (:file "inference")
               (:file "catalog")
               (:file "synthesis")
               (:file "gateway-wire")
               (:file "gateway-e2e")
               (:file "gateway-ui")
               (:file "seeders")
               (:file "mini-mux-acceptance")
               (:file "statice-compat")
               (:file "joshua-compat"))
  :perform (test-op (operation system)
             (declare (ignore operation system))
             (unless (uiop:symbol-call :cartulary.tests :run-suite "cartulary")
               (error "Cartulary tests failed."))))

(defsystem "cartulary/bench"
  :depends-on ("cartulary/server")
  :pathname "bench/"
  :serial t
  :components ((:file "load-save")
               (:file "concurrency")
               (:file "dedup")
               (:file "diffability")
               (:file "replay")
               (:file "report")))

(defsystem "cartulary"
  :description "Ontology and expert-system agent memory"
  :license "AGPL-3.0-or-later"
  :depends-on ("cartulary/server")
  :in-order-to ((test-op (test-op "cartulary/tests"))))
