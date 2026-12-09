(in-package #:cartulary.tests)

(fiveam:def-suite gateway-ui :in cartulary)
(fiveam:in-suite gateway-ui)

(defun raw-get (path &key (method :get))
  (handler-bind ((dex:http-request-failed #'dex:ignore-and-continue))
    (multiple-value-bind (text status headers)
        (dex:request (concatenate 'string *wire-url* path) :method method :keep-alive nil
                     :max-redirects 0 :proxy nil :force-string t)
      (values text status headers))))

(defmacro with-ui-server (&body body)
  `(let* ((backend (cartulary.memory:make-memory-backend))
          (kb (cartulary.engine:make-kb :backend backend :resolver (cartulary.lexical:make-lexical-resolver))))
     (backend-open backend)
     (unwind-protect
          (let* ((server (gw:start-server :port 0 :context kb :backend backend))
                 (*wire-url* (format nil "http://127.0.0.1:~D" (gw:server-port server))))
            (unwind-protect (progn ,@body) (gw:stop-server server)))
       (backend-close backend))))

(fiveam:test root-redirects-to-ui
  (with-ui-server
    (multiple-value-bind (text status headers) (raw-get "/")
      (declare (ignore text))
      (fiveam:is (= 302 status))
      (fiveam:is (search "/ui" (gethash "location" headers))))
    (wire-request "/" :method :post :status 405)))

(fiveam:test ui-page-and-headers
  (with-ui-server
    (multiple-value-bind (text status headers) (raw-get "/ui")
      (fiveam:is (= 200 status))
      (fiveam:is (equal "text/html; charset=utf-8" (gethash "content-type" headers)))
      (fiveam:is (equal "no-store" (gethash "cache-control" headers)))
      (fiveam:is (equal "nosniff" (gethash "x-content-type-options" headers)))
      (let ((csp (gethash "content-security-policy" headers)))
        (fiveam:is (search "default-src 'none'" csp))
        (fiveam:is (search "connect-src 'self'" csp))
        (fiveam:is (not (search "unsafe-inline" csp)))
        (let ((nonce (ppcre:register-groups-bind (n) ("script-src 'nonce-([0-9A-Za-z]+)'" csp) n)))
          (fiveam:is (and nonce (search (format nil "<script nonce=\"~A\">" nonce) text)))))
      (let ((csp (gethash "content-security-policy" headers)))
        (dolist (directive '("img-src 'self' data:" "base-uri 'none'" "form-action 'none'" "frame-ancestors 'none'"
                             "style-src 'nonce-"))
          (fiveam:is (search directive csp) "CSP has ~A" directive)))
      (fiveam:is (search "Institutional Knowledge" text))
      (fiveam:is (search "X-Cartulary-Agent" text) "the UI sends an agent identity")
      (fiveam:is (search "Cartulary — Review" text) "UTF-8 title survives the wire")
      (fiveam:is (search "◆" text) "UTF-8 asset text survives the wire")
      (dolist (route '("list_clusters" "get_gaps" "check_catalog_gate" "get_frontier" "resolve_entity"
                       "list_all" "suggest_merge" "diff_synthesis" "/api/review-feed" "export?format="))
        (fiveam:is (search route text) "UI references ~A" route))
      (fiveam:is (not (search "innerHTML" text)))
      (fiveam:is (not (ppcre:scan "(?i)(src|href)=[\"']?https?://" text)))
      (fiveam:is (not (search "//cdn" text))))
    (multiple-value-bind (text status headers) (raw-get "/ui" :method :head)
      (fiveam:is (= 200 status))
      (fiveam:is (equal "" text))
      (fiveam:is (equal "text/html; charset=utf-8" (gethash "content-type" headers))))
    (wire-request "/ui" :method :post :status 405)))

(fiveam:test allowed-origins-env-and-lan-post
  (fiveam:is (equal '("http://192.168.7.152:7070" "https://cartulary.internal")
                    (gw::parse-allowed-origins " http://192.168.7.152:7070 , https://cartulary.internal ")))
  (fiveam:is (null (gw::parse-allowed-origins "   ")))
  (signals-validation ("CARTULARY_ALLOWED_ORIGINS")
    (gw::parse-allowed-origins "http://192.168.7.152:7070/ui"))
  (let* ((backend (cartulary.memory:make-memory-backend))
         (kb (cartulary.engine:make-kb :backend backend :resolver (cartulary.lexical:make-lexical-resolver))))
    (backend-open backend)
    (unwind-protect
         (let* ((server (gw:start-server :port 0 :context kb :backend backend
                                         :cluster-origins '("http://192.168.7.152:7070")))
                (*wire-url* (format nil "http://127.0.0.1:~D" (gw:server-port server))))
           (unwind-protect
                (progn
                  (wire-request "/api/tools/list_clusters?mode=general" :body (json-object)
                                :headers '(("Origin" . "http://192.168.7.152:7070")) :status 200)
                  (wire-request "/api/tools/list_clusters?mode=general" :body (json-object)
                                :headers '(("Origin" . "http://evil.example")) :status 403))
             (gw:stop-server server)))
      (backend-close backend))))

(fiveam:test ui-backing-routes-are-live
  (with-ui-server
    (flet ((tool (name mode args)
             (wire-request (format nil "/api/tools/~A?mode=~A" name mode) :body args
                           :headers '(("X-Cartulary-Agent" . "reviewer")))))
      (fiveam:is (equalp #() (wire-path (tool "list_clusters" "general" (json-object)) "clusters")))
      (tool "create_cluster" "general"
            (j "{'id':'lab','description':'<img src=x onerror=alert(1)>','layer_kind':'general','prefix':'hw'}"))
      (let ((clusters (wire-path (tool "list_clusters" "general" (json-object)) "clusters")))
        (fiveam:is (= 1 (length clusters)))
        (fiveam:is (equal "<img src=x onerror=alert(1)>" (wire-path clusters 0 "description")))
        (dolist (key '("id" "layer_kind" "gate_status" "version" "parent_revision" "imports"))
          (fiveam:is-true (nth-value 1 (gethash key (elt clusters 0))))))
      (fiveam:is (arrayp (wire-path (tool "get_gaps" "general" (j "{'cluster':'lab'}")) "findings")))
      (fiveam:is (arrayp (wire-path (tool "get_frontier" "general" (j "{'cluster':'lab'}")) "stubs")))
      (fiveam:is (arrayp (wire-path (wire-request "/api/review-feed?cluster=lab" :method :get) "events")))
      (fiveam:is (= 200 (nth-value 1 (raw-get "/api/clusters/lab/export?format=trig"))))
      (fiveam:is (= 200 (nth-value 1 (raw-get "/api/clusters/lab/export?format=jsonl")))))))

;;; Modular bundle (src/gateway/ui/)

(defun ui-source-root () (asdf:system-relative-pathname "cartulary/gateway" "src/gateway/ui/"))

(defun ui-asset-paths (assets) (mapcar #'first assets))

(fiveam:test ui-bundle-matches-disk-and-lints-clean
  (fiveam:is (null (gw::ui-asset-violations gw::*ui-assets*)) "~S" (gw::ui-asset-violations gw::*ui-assets*))
  (fiveam:is (equal (gw::read-ui-assets (ui-source-root)) gw::*ui-assets*)
             "embedded UI assets are stale: recompile src/gateway/ui.lisp")
  (let ((paths (ui-asset-paths gw::*ui-assets*)))
    (dolist (path '("ui/core/00-dom.js" "ui/core/10-api.js" "ui/core/20-store.js" "ui/core/30-present.js"
                    "ui/core/40-cmd.js" "ui/core/50-shell.js" "ui/core/base.css" "ui/core/theme-genera.css"
                    "ui/boot/99-boot.js"))
      (fiveam:is (member path paths :test #'string=) "bundle has ~A" path))
    (dolist (view '("clusters" "feed" "gaps" "synthesis-legacy" "diff"
                    "inspector" "cards" "wiki"
                    "graph" "hierarchy" "jtms"
                    "miller" "matrix" "frame" "alignment"
                    "compass" "containment" "query"))
      (fiveam:is (member (format nil "ui/views/~A/view.js" view) paths :test #'string=) "bundle has view ~A" view))
    (dolist (view '("compass" "containment" "gaps" "query"))
      (fiveam:is (member (format nil "ui/views/~A/view.css" view) paths :test #'string=) "bundle has ~A styles" view))
    (dolist (lib '("ui/lib/layout/attrs.js" "ui/lib/layout/attrs.css"
                   "ui/lib/layout/force.js" "ui/lib/layout/layered.js" "ui/lib/layout/jtms-sim.js"
                   "ui/lib/layout/relations.js" "ui/lib/layout/relations.css"
                   "ui/lib/forms/schema-slots.js" "ui/lib/forms/widgets.js" "ui/lib/forms/forms.css"))
      (fiveam:is (member lib paths :test #'string=) "bundle has lib ~A" lib)))
  (dolist (asset gw::*ui-assets*)
    (destructuring-bind (path kind view text) asset
      (declare (ignore path))
      (fiveam:is (every (lambda (c) (char/= c (code-char 0))) text))
      (when (and view (eq kind :css))
        (dolist (line (uiop:split-string text :separator '(#\Newline)))
          (let ((brace (position #\{ line)))
            (when brace
              (dolist (selector (uiop:split-string (subseq line 0 brace) :separator '(#\,)))
                (fiveam:is (search (format nil "[data-view=\"~A\"]" view) selector)
                           "~A view.css selector ~S is not scoped" view selector)))))))))

(fiveam:test ui-bundle-order-and-wrapping
  (multiple-value-bind (css js) (gw::assemble-ui-bundle gw::*ui-assets*)
    (let ((dom (search "/* ui/core/00-dom.js */" js))
          (shell (search "/* ui/core/50-shell.js */" js))
          (view (search "/* ui/views/" js))
          (boot (search "/* ui/boot/99-boot.js */" js)))
      (fiveam:is (and dom shell view boot (< dom shell view boot)) "core, views, then boot"))
    (fiveam:is (search (format nil "/* ui/core/00-dom.js */~%;(function(){~%") js) "each file runs in its own IIFE")
    (fiveam:is (< (search "/* ui/core/base.css */" css) (search "/* ui/core/theme-genera.css */" css)
                  (search "/* ui/views/" css)))
    (fiveam:is (null (gw::ui-asset-violations (list (list "bundle.css" :css nil css) (list "bundle.js" :js nil js)))))))

(fiveam:test ui-view-allowlist-and-dev-directory
  (fiveam:is (eq :all (gw::ui-view-allowlist nil)))
  (fiveam:is (eq :all (gw::ui-view-allowlist " , ")))
  (fiveam:is (equal '("inspector" "cards") (gw::ui-view-allowlist " inspector , cards ")))
  (let ((selected (gw::select-ui-assets gw::*ui-assets* '("inspector" "cards"))))
    (fiveam:is (member "ui/core/50-shell.js" (ui-asset-paths selected) :test #'string=))
    (fiveam:is (member "ui/views/inspector/view.js" (ui-asset-paths selected) :test #'string=))
    (fiveam:is (not (member "ui/views/wiki/view.js" (ui-asset-paths selected) :test #'string=)))
    (fiveam:is (every (lambda (asset) (member (third asset) '(nil "inspector" "cards") :test #'equal)) selected)))
  (let ((root (uiop:ensure-directory-pathname
               (merge-pathnames (format nil "cart-ui-~36R/" (random (expt 36 8))) (uiop:temporary-directory)))))
    (flet ((put (relative text)
             (let ((path (merge-pathnames relative root)))
               (ensure-directories-exist path)
               (with-open-file (out path :direction :output :external-format :utf-8 :if-exists :supersede)
                 (write-string text out)))))
      (unwind-protect
           (progn
             (put "core/10-b.js" "var b = '◆';")
             (put "core/00-a.js" "var a = 1;")
             (put "views/zeta/view.js" "var z;")
             (put "views/alpha/view.css" "[data-view=\"alpha\"] p{margin:0}")
             (ensure-directories-exist (merge-pathnames "views/empty/" root))
             (let ((assets (gw::read-ui-assets root)))
               (fiveam:is (equal '("ui/views/alpha/view.css" "ui/core/00-a.js" "ui/core/10-b.js" "ui/views/zeta/view.js")
                                 (ui-asset-paths assets))
                          "missing lib/ and boot/ and view dirs without files are tolerated: ~S" (ui-asset-paths assets))
               (fiveam:is (equal "var b = '◆';" (fourth (third assets))))
               (fiveam:is (eq assets (gw::check-ui-assets assets))))
             (dolist (bad '("x.innerHTML = 1;" "document.write(1)" "eval(s)" "new Function('x')" "'</script>'"
                            "fetch('https://example.com')" "u = '//cdn.example'"))
               (put "views/zeta/view.js" bad)
               (fiveam:is (eq :rejected (handler-case (progn (gw::check-ui-assets (gw::read-ui-assets root)) :accepted)
                                          (error () :rejected)))
                          "lint rejects ~S" bad)))
        (uiop:delete-directory-tree root :validate t)))))

(defun ui-node ()
  (ignore-errors
   (let ((version (uiop:run-program '("node" "--version") :output :string)))
     (and (plusp (length version)) "node"))))

(defun ui-node-check (path)
  (multiple-value-bind (out err status)
      (uiop:run-program (list "node" "--check" (namestring path)) :output :string :error-output :string
                                                                  :ignore-error-status t)
    (declare (ignore out))
    (values (zerop status) err)))

(fiveam:test ui-javascript-syntax
  (if (not (ui-node))
      (fiveam:skip "node is not installed; JavaScript syntax not checked")
      (progn
        (dolist (asset gw::*ui-assets*)
          (when (eq (second asset) :js)
            (let ((path (merge-pathnames (subseq (first asset) 3) (ui-source-root))))
              (multiple-value-bind (ok err) (ui-node-check path)
                (fiveam:is-true ok "~A: ~A" (first asset) err)))))
        (multiple-value-bind (css js) (gw::assemble-ui-bundle gw::*ui-assets*)
          (declare (ignore css))
          (uiop:with-temporary-file (:stream out :pathname path :type "js" :direction :output :external-format :utf-8)
            (write-string js out)
            :close-stream
            (multiple-value-bind (ok err) (ui-node-check path)
              (fiveam:is-true ok "assembled bundle: ~A" err)))))))

(defparameter *ui-facet-harness* "
const fs = require('fs'), vm = require('vm');
const [dir, dataPath] = process.argv.slice(1);
globalThis.window = globalThis;
for (const f of ['00-dom.js', '10-api.js', '20-store.js']) {
  vm.runInThisContext(';(function(){' + fs.readFileSync(dir + f, 'utf8') + '\\n})();', {filename: f});
}
const data = JSON.parse(fs.readFileSync(dataPath, 'utf8'));
const out = {checked: 0, nonEmpty: 0, mismatches: []};
for (const c of data.clusters) {
  const snap = Cart.api.parseJsonl(c.jsonl);
  const m = new Cart.store.Model(snap, snap.cluster);
  const want = {};
  const slot = q => (want[q] = want[q] || {pillar: [], schema: []});
  for (const f of c.findings) {
    if (f.kind === 'four-pillar-gap') slot(f.subjects[0]).pillar = f.detail.facets.slice().sort();
    if (f.kind === 'missing-expected-facet') slot(f.subjects[0]).schema = f.detail.predicates.slice().sort();
  }
  m.entities.forEach((e, qid) => {
    const got = m.missingFacets(qid);
    got.pillar.sort(); got.schema.sort();
    const w = want[qid] || {pillar: [], schema: []};
    out.checked++;
    if (w.pillar.length || w.schema.length) out.nonEmpty++;
    if (JSON.stringify(got) !== JSON.stringify(w)) out.mismatches.push({qid, got, want: w});
  });
}
console.log(JSON.stringify(out));
")

(defun ui-fact-id (cluster subject predicate)
  (wire-path (mm-call "ask" (json-object "cluster" cluster "pattern" (json-object "subject" subject "predicate" predicate))
                      :mode "catalog" :agent "reviewer")
             "facts" 0 "id"))

(fiveam:test ui-facet-status-agrees-with-get-gaps
  (if (not (ui-node))
      (fiveam:skip "node is not installed; client facetStatus not checked")
      (with-ui-server
        (mm-catalog-source "mini-clim")
        (flet ((catalog (name args) (mm-call name (mm-extend args "cluster" "mini-clim") :mode "catalog" :agent "cataloguer"))
               (general (name args) (mm-call name args :mode "general" :agent "reviewer")))
          (dolist (target '(("mini-clim#application-frame" "root") ("mini-clim#command-table" "identity-basis")))
            (catalog "untell" (json-object "fact_id" (apply #'ui-fact-id "mini-clim" target) "reason" "UI facet parity probe")))
          (catalog "catalog_entity" (j "{'meta_kind':'concept','slug':'lonely','canonical_name':'Lonely',
                                        'facets':{'identity-basis':'its id'},'source_anchor_keys':['mini-clim:spec/frames']}"))
          (catalog "catalog_entity" (j "{'meta_kind':'relation','slug':'lonely-link','canonical_name':'Lonely link',
                                        'facets':{'cardinality':'1:N'},'relations':[{'predicate':'domain','target':'lonely'}],
                                        'source_anchor_keys':['mini-clim:spec/frames']}"))
          (general "create_cluster" (j "{'id':'uigen','description':'UI facet parity','layer_kind':'general'}"))
          (general "define_type" (j "{'cluster':'uigen','type':'widget','expected_predicates':[
                                      {'slug':'color','cardinality':'single','value_kind':'literal'},
                                      {'slug':'owner','cardinality':'single','value_kind':'entity'}]}"))
          (general "define_type" (j "{'cluster':'uigen','type':'button','parent_type':'widget','expected_predicates':[
                                      {'slug':'label','cardinality':'single','value_kind':'literal'}]}"))
          (general "tell" (j "{'cluster':'uigen','source_ref':'test:ui','entities':[{'slug':'ok','canonical_name':'OK','type':'button'}],
                               'facts':[{'subject':'uigen#ok','predicate':'color','object':{'literal':'blue'}}]}")))
        (let ((data (json-object
                     "clusters"
                     (map 'vector (lambda (cluster)
                                    (json-object "jsonl" (raw-get (format nil "/api/clusters/~A/export?format=jsonl" cluster))
                                                 "findings" (wire-path (mm-call "get_gaps" (json-object "cluster" cluster)
                                                                                :agent "reviewer")
                                                                       "findings")))
                          '("mini-clim" "uigen")))))
          (uiop:with-temporary-file (:stream out :pathname path :type "json" :direction :output :external-format :utf-8)
            (write-string (json-string data) out)
            :close-stream
            (let* ((core (namestring (merge-pathnames "core/" (ui-source-root))))
                   (result (parse-json (uiop:run-program (list "node" "-e" *ui-facet-harness* core (namestring path))
                                                         :output :string :error-output :string))))
              (fiveam:is (zerop (length (gethash "mismatches" result))) "facetStatus disagrees with get_gaps: ~A"
                         (json-string (gethash "mismatches" result)))
              (fiveam:is (>= (gethash "checked" result) 15))
              (fiveam:is (>= (gethash "nonEmpty" result) 4) "probe produced gaps: ~A" (json-string result))))))))

(defparameter *ui-relations-harness* "
const fs = require('fs'), vm = require('vm');
const [dir] = process.argv.slice(1);
globalThis.window = globalThis;
for (const f of ['core/00-dom.js', 'core/10-api.js', 'core/20-store.js', 'core/30-present.js', 'lib/layout/common.js', 'lib/layout/relations.js']) {
  vm.runInThisContext(';(function(){' + fs.readFileSync(dir + f, 'utf8') + '\\n})();', {filename: f});
}
const C = 'rel';
const ent = (slug, meta) => ({qid: C + '#' + slug, slug, canonical_name: slug.replace(/-/g, ' '), meta_kind: meta, type: meta, is_stub: false});
let n = 0;
const fact = (s, p, o) => ({id: 'f' + (++n), subject: C + '#' + s, predicate: p, status: 'active',
  object: typeof o === 'string' && o.startsWith('#') ? {entity: C + o} : {literal: o}});
const records = {
  entity: [ent('pane', 'concept'), ent('application-frame', 'concept'), ent('sheet', 'concept'), ent('port', 'concept'),
           ent('frame-manager', 'concept'), ent('pane-frame', 'relation'), ent('frame-manager-port', 'relation'), ent('redisplay', 'operation')],
  fact: [fact('pane-frame', 'domain', '#pane'), fact('pane-frame', 'range', '#application-frame'),
         fact('pane-frame', 'cardinality', 'N:1'), fact('pane-frame', 'inverse-slug', 'frame-panes'),
         fact('frame-manager-port', 'domain', '#frame-manager'), fact('frame-manager-port', 'range', '#port'),
         fact('frame-manager-port', 'cardinality', 'N:1'), fact('frame-manager-port', 'relation-kind', 'owns'),
         fact('frame-manager-port', 'forward-verb', 'realizes on'), fact('frame-manager-port', 'inverse-verb', 'hosts'),
         fact('pane', 'structural-relations', '#application-frame'), fact('pane', 'supertype', '#sheet'),
         fact('redisplay', 'mutates', '#pane')]
};
const m = new Cart.store.Model({cluster: {id: C, version: 1}, records}, {layer_kind: 'source-catalog'});
const R = Cart.lib.layout.relations;
const p = R.project(m);
const brief = e => ({from: e.from.split('#')[1], to: e.to.split('#')[1], kind: e.kind, label: e.label, inverse: e.inverseLabel,
  relator: e.relator ? e.relator.split('#')[1] : null});
const raw = R.project(m, {collapseRelations: false});
const paths = R.findPaths(m, C + '#sheet', C + '#application-frame', {maxPaths: 3, maxDepth: 6});
console.log(JSON.stringify({
  edges: p.edges.map(brief).sort((a, b) => (a.from + a.to < b.from + b.to ? -1 : 1)),
  hidden: Array.from(p.hidden).map(q => q.split('#')[1]).sort(),
  suppressed: p.suppressed,
  rawDomainRange: raw.edges.filter(e => e.pred === 'domain' || e.pred === 'range').length,
  paths: paths.map(hops => hops.map(h => h.from.split('#')[1] + ' -' + h.label + '-> ' + h.to.split('#')[1]))
}));
")

(fiveam:test ui-relation-projector-collapses-and-orients
  (if (not (ui-node))
      (fiveam:skip "node is not installed; relation projector not checked")
      (let* ((core (namestring (ui-source-root)))
             (result (parse-json (uiop:run-program (list "node" "-e" *ui-relations-harness* core)
                                                   :output :string :error-output :string)))
             (edges (coerce (gethash "edges" result) 'list)))
        (flet ((edge (from to)
                 (find-if (lambda (e) (and (equal from (gethash "from" e)) (equal to (gethash "to" e)))) edges)))
          (let ((contains (edge "application-frame" "pane")))
            (fiveam:is-true contains "N:1 containment relator is drawn whole -> part: ~A" (json-string result))
            (when contains
              (fiveam:is (equal "contains" (gethash "kind" contains)))
              (fiveam:is (equal "contains (1:N)" (gethash "label" contains)))
              (fiveam:is (equal "belongs to (N:1)" (gethash "inverse" contains)))
              (fiveam:is (equal "pane-frame" (gethash "relator" contains)))))
          (let ((owns (edge "port" "frame-manager")))
            (fiveam:is-true owns "relation-kind owns orients owner -> owned: ~A" (json-string result))
            (when owns
              (fiveam:is (equal "owns" (gethash "kind" owns)))
              (fiveam:is (equal "hosts (1:N)" (gethash "label" owns)))
              (fiveam:is (equal "realizes on (N:1)" (gethash "inverse" owns)))))
          (let ((isa (edge "pane" "sheet")))
            (fiveam:is (and isa (equal "taxonomy" (gethash "kind" isa)) (equal "is a" (gethash "label" isa)))))
          (let ((op (edge "redisplay" "pane")))
            (fiveam:is (and op (equal "process" (gethash "kind" op)))))
          (fiveam:is (null (edge "pane" "application-frame")) "redundant structural-relations edge is suppressed")
          (fiveam:is (= 1 (gethash "suppressed" result)))
          (fiveam:is (equal '("frame-manager-port" "pane-frame") (coerce (gethash "hidden" result) 'list)))
          (fiveam:is (= 4 (gethash "rawDomainRange" result)) "uncollapsed projection keeps domain/range edges")
          (fiveam:is (equalp #(#("sheet -has subtype-> pane" "pane -belongs to (N:1)-> application-frame"))
                             (gethash "paths" result))
                     "findPaths returns directed labelled hops: ~A" (json-string (gethash "paths" result)))))))

(defparameter *ui-store-scale-harness* "
const fs = require('fs'), vm = require('vm');
const [dir] = process.argv.slice(1);
globalThis.window = globalThis;
const calls = [];
let resolveExport = null, resolveGaps = null, resolveFull = null;
const jsonlBase = [
  JSON.stringify({record: 'cluster', id: 'nh', version: 3, imports: []}),
  JSON.stringify({record: 'entity', qid: 'nh#excalibur', slug: 'excalibur', canonical_name: 'Excalibur', meta_kind: 'concept', type: 'artifact', is_stub: false}),
  JSON.stringify({record: 'fact', id: 'f1', subject: 'nh#excalibur', predicate: 'weight', status: 'active', object: {literal: 40}})
].join('\\n');
const jsonlFull = jsonlBase + '\\n' + JSON.stringify({record: 'justification', id: 'j1', fact_id: 'f1', support: 'premise', antecedents: []});
globalThis.fetch = function (url) {
  calls.push(url);
  const mkResp = (body) => ({ok: true, status: 200, text: () => Promise.resolve(body)});
  if (url.includes('list_clusters')) {
    return Promise.resolve(mkResp(JSON.stringify({clusters: [{id: 'nh', layer_kind: 'general', version: 3, imports: []}]})));
  }
  if (url.includes('justifications=false')) {
    return new Promise((res) => { resolveExport = () => res(mkResp(jsonlBase)); });
  }
  if (url.includes('justifications=true')) {
    return new Promise((res) => { resolveFull = () => res(mkResp(jsonlFull)); });
  }
  if (url.includes('get_gaps')) {
    return new Promise((res) => { resolveGaps = () => res(mkResp(JSON.stringify({findings: [{kind: 'sample-gap', severity: 'advisory', subjects: ['nh#excalibur']}]}))); });
  }
  throw new Error('Unexpected fetch: ' + url);
};
for (const f of ['core/00-dom.js', 'core/10-api.js', 'core/20-store.js']) {
  vm.runInThisContext(';(function(){' + fs.readFileSync(dir + f, 'utf8') + '\\n})();', {filename: f});
}
(async () => {
  const notifications = [];
  Cart.store.subscribe((id, detail) => notifications.push({id, kind: detail && detail.kind, count: detail && detail.model ? detail.model.findings.length : null}));
  const exportUrlPlain = Cart.api.exportUrl('nh', 'jsonl');
  const loadP = Cart.store.cluster('nh');
  await new Promise(r => setImmediate(r));
  const gapsCalledBeforeExportResolved = calls.some(u => u.includes('get_gaps'));
  const exportUrlCalled = calls.find(u => u.includes('/export?'));
  resolveExport();
  const model = await loadP;
  const findingsBeforeGaps = model.findings.length;
  const peekedMatches = Cart.store.peek('nh') === model;
  await new Promise(r => setImmediate(r));
  const gapsCalledAfterExportResolved = calls.some(u => u.includes('get_gaps'));
  resolveGaps();
  const waitedFindings = await Cart.store.findings('nh');
  const findingsAfterGaps = model.findings.length;
  const subjectFindings = (model.findingsBySubject.get('nh#excalibur') || []).length;
  const justsBefore = model.justificationsLoaded;
  const justP = Cart.store.loadJustifications('nh');
  await new Promise(r => setImmediate(r));
  const fullUrlCalled = calls.find(u => u.includes('justifications=true'));
  resolveFull();
  await justP;
  console.log(JSON.stringify({
    exportUrlPlain,
    exportUrlCalled,
    fullUrlCalled,
    gapsCalledBeforeExportResolved,
    gapsCalledAfterExportResolved,
    findingsBeforeGaps,
    findingsAfterGaps,
    waitedFindingsLen: waitedFindings.length,
    subjectFindings,
    peekedMatches,
    notifications,
    justsBefore,
    justsAfter: model.justificationsLoaded,
    justCount: (model.justsByFact.get('f1') || []).length
  }));
})().catch(e => { console.error(e); process.exit(1); });
")

(fiveam:test ui-store-sequential-load-and-lightweight-export
  (if (not (ui-node))
      (fiveam:skip "node is not installed; sequential store load not checked")
      (let* ((root (namestring (ui-source-root)))
             (res (parse-json (uiop:run-program (list "node" "-e" *ui-store-scale-harness* root)
                                                :output :string :error-output :string))))
        (fiveam:is (equal "/api/clusters/nh/export?format=jsonl" (gethash "exportUrlPlain" res)))
        (fiveam:is (equal "/api/clusters/nh/export?format=jsonl&justifications=false" (gethash "exportUrlCalled" res)))
        (fiveam:is (equal "/api/clusters/nh/export?format=jsonl&justifications=true" (gethash "fullUrlCalled" res)))
        (fiveam:is (null (gethash "gapsCalledBeforeExportResolved" res)) "get_gaps must not run concurrently with exportJsonl")
        (fiveam:is-true (gethash "gapsCalledAfterExportResolved" res) "get_gaps runs sequentially after exportJsonl")
        (fiveam:is (= 0 (gethash "findingsBeforeGaps" res)) "Model resolves immediately before findings arrive")
        (fiveam:is-true (gethash "peekedMatches" res) "Model is cached immediately on exportJsonl resolve")
        (fiveam:is (= 1 (gethash "findingsAfterGaps" res)))
        (fiveam:is (= 1 (gethash "waitedFindingsLen" res)))
        (fiveam:is (= 1 (gethash "subjectFindings" res)))
        (let ((notes (coerce (gethash "notifications" res) 'list)))
          (fiveam:is (= 1 (length notes)))
          (fiveam:is (equal "nh" (gethash "id" (first notes))))
          (fiveam:is (equal "findings" (gethash "kind" (first notes))))
          (fiveam:is (= 1 (gethash "count" (first notes)))))
        (fiveam:is (null (gethash "justsBefore" res)))
        (fiveam:is-true (gethash "justsAfter" res))
        (fiveam:is (= 1 (gethash "justCount" res))))))

(defparameter *ui-scale-views-harness* "
const fs = require('fs'), vm = require('vm');
const [dir] = process.argv.slice(1);
globalThis.window = globalThis;
globalThis.Cart = {registerView: () => {}};
for (const f of [
  'core/00-dom.js', 'core/10-api.js', 'core/20-store.js', 'core/30-present.js',
  'lib/layout/attrs.js', 'lib/layout/common.js', 'lib/layout/relations.js',
  'views/containment/view.js', 'views/graph/view.js', 'views/compass/view.js'
]) {
  vm.runInThisContext(';(function(){' + fs.readFileSync(dir + f, 'utf8') + '\\n})();', {filename: f});
}
const C = 'nh';
let fid = 0;
const ent = (slug, type, meta) => ({qid: C + '#' + slug, slug, canonical_name: slug.replace(/-/g, ' '), meta_kind: meta || 'concept', type, is_stub: false});
const fact = (s, p, o) => ({id: 'f' + (++fid), subject: C + '#' + s, predicate: p, status: 'active',
  object: typeof o === 'string' && o.startsWith('#') ? {entity: C + o} : {literal: o}});

// 1. Containment: large cluster (>40 unnested + 1 nested hierarchy)
const ctEnts = [ent('dungeon', 'dungeon-branch'), ent('mines', 'dungeon-branch'), ent('sokoban', 'dungeon-branch')];
for (let i = 0; i < 20; i++) ctEnts.push(ent('mon-' + i, 'monster'));
for (let i = 0; i < 25; i++) ctEnts.push(ent('item-' + i, 'item'));
for (let i = 0; i < 10; i++) ctEnts.push(ent('role-' + i, 'role'));
const ctFacts = [fact('dungeon', 'contains', '#mines'), fact('dungeon', 'contains', '#sokoban')];
const ctModel = new Cart.store.Model({cluster: {id: C, version: 1}, records: {entity: ctEnts, fact: ctFacts}}, {layer_kind: 'general'});
const ctProj = Cart.lib.layout.relations.project(ctModel);
const ctAuto = Cart.lib.layout.containment.buildForest(ctModel, ctProj, 'contain', null);
const ctShown = Cart.lib.layout.containment.buildForest(ctModel, ctProj, 'contain', true);
const ctSmallEnts = [ent('dungeon', 'dungeon-branch'), ent('mines', 'dungeon-branch'), ent('a', 'role'), ent('b', 'item')];
const ctSmallModel = new Cart.store.Model({cluster: {id: C, version: 1}, records: {entity: ctSmallEnts, fact: [fact('dungeon', 'contains', '#mines')]}}, {layer_kind: 'general'});
const ctSmallAuto = Cart.lib.layout.containment.buildForest(ctSmallModel, Cart.lib.layout.relations.project(ctSmallModel), 'contain', null);

// 2. Graph: typeCounts & large-graph guard (>250 nodes)
const gNodes = [];
const gEdges = [];
for (let i = 0; i < 8; i++) gNodes.push({qid: C + '#branch-' + i, degree: 4, e: ent('branch-' + i, 'dungeon-branch')});
for (let i = 0; i < 7; i++) gEdges.push({s: C + '#branch-' + i, t: C + '#branch-' + (i + 1)});
for (let i = 0; i < 12; i++) {
  gNodes.push({qid: C + '#role-' + i, degree: 2, e: ent('role-' + i, 'role')});
  gEdges.push({s: C + '#role-' + i, t: C + '#branch-' + (i % 8)});
}
for (let i = 0; i < 180; i++) {
  const deg = i < 2 ? 12 : 1;
  gNodes.push({qid: C + '#mon-' + i, degree: deg, e: ent('mon-' + i, 'monster')});
  if (i < 2) {
    for (let k = 0; k < 5; k++) gEdges.push({s: C + '#mon-' + i, t: C + '#branch-' + k});
  } else {
    gEdges.push({s: C + '#mon-' + i, t: C + '#branch-0'});
  }
}
for (let i = 0; i < 160; i++) gNodes.push({qid: C + '#item-' + i, degree: 0, e: ent('item-' + i, 'item')});
const G = Cart.lib.layout.graph;
const gTypes = G.typeCounts(gNodes);
const gGuardBackbone = G.applyLargeGraphGuard(gNodes, gEdges, {});
const gGuardEgo = G.applyLargeGraphGuard(gNodes, gEdges, {selected: C + '#branch-3'});
const gGuardByType = G.applyLargeGraphGuard(gNodes, gEdges, {typeFilter: 'monster'});
const gGuardOverride = G.applyLargeGraphGuard(gNodes, gEdges, {showAllOverride: true});

// 3. Compass inverse-pair folding + Cart.attrs classification
const cpEnts = [ent('stoning', 'condition'), ent('acid-blob', 'monster'), ent('cockatrice', 'monster'), ent('amulet-of-life-saving', 'item')];
const cpFacts = [
  fact('acid-blob', 'cures-condition', '#stoning'),
  fact('stoning', 'cured-by', '#acid-blob'),
  fact('cockatrice', 'causes-condition', '#stoning'),
  fact('stoning', 'prevented-by', '#amulet-of-life-saving'),
  fact('acid-blob', 'weight', 30),
  fact('acid-blob', 'cost', 0),
  fact('acid-blob', 'ac-base', 8),
  fact('acid-blob', 'burns', false),
  fact('acid-blob', 'rots', false),
  fact('acid-blob', 'corrodes', true),
  fact('acid-blob', 'rusts', 'false'),
  fact('acid-blob', 'monster-flag', 'acid'),
  fact('acid-blob', 'monster-flag', 'amorphous'),
  fact('acid-blob', 'monster-flag', 'mindless'),
  fact('acid-blob', 'monster-flag', 'unsolid'),
  fact('acid-blob', 'anchored-in', 'nh:src/monst.c'),
  fact('acid-blob', 'statement', 'Acid blobs are passive creatures whose corpse cures petrification when eaten.')
];
const cpModel = new Cart.store.Model({cluster: {id: C, version: 1}, records: {entity: cpEnts, fact: cpFacts}}, {layer_kind: 'general'});
const cpProj = Cart.lib.layout.relations.project(cpModel);
const cpFolded = Cart.lib.layout.compass.collectZones(cpModel, cpProj, C + '#stoning', {foldInverses: true});
const cpUnfolded = Cart.lib.layout.compass.collectZones(cpModel, cpProj, C + '#stoning', {foldInverses: false});
const foldedAcid = cpFolded.right.find(g => g.q === C + '#acid-blob');
const classified = Cart.attrs.classify(Cart.attrs.literalFactsOf(cpModel, C + '#acid-blob'));

console.log(JSON.stringify({
  containment: {
    autoShowLoose: ctAuto.showLoose,
    autoLooseCount: ctAuto.looseCount,
    autoRootIds: ctAuto.roots.map(r => r.id),
    shownLabels: ctShown.roots.filter(r => r.synthetic).map(r => r.label).sort(),
    smallAutoShowLoose: ctSmallAuto.showLoose,
    autoHideZeroNested: Cart.lib.layout.containment.shouldAutoHideUnnested(50, 0)
  },
  graph: {
    types: gTypes,
    backboneMode: gGuardBackbone.guard && gGuardBackbone.guard.mode,
    backboneTotal: gGuardBackbone.guard && gGuardBackbone.guard.total,
    backboneCount: gGuardBackbone.nodes.length,
    backboneHasAllBranches: gGuardBackbone.nodes.filter(n => n.e.type === 'dungeon-branch').length,
    backboneHasAllRoles: gGuardBackbone.nodes.filter(n => n.e.type === 'role').length,
    backboneHasHubMonsters: gGuardBackbone.nodes.filter(n => n.qid === C + '#mon-0' || n.qid === C + '#mon-1').length,
    egoMode: gGuardEgo.guard && gGuardEgo.guard.mode,
    egoCenter: gGuardEgo.guard && gGuardEgo.guard.center,
    egoHasBranch3: gGuardEgo.nodes.some(n => n.qid === C + '#branch-3'),
    egoUnderCap: gGuardEgo.nodes.length < 30,
    byTypeGuarded: !!gGuardByType.guard,
    overrideGuarded: !!gGuardOverride.guard
  },
  compass: {
    foldedCount: cpFolded.foldedCount,
    foldedLeft: cpFolded.left.map(g => g.q.split('#')[1]).sort(),
    foldedRight: cpFolded.right.map(g => g.q.split('#')[1]).sort(),
    acidBidir: !!(foldedAcid && foldedAcid.bidirectional),
    acidPill: foldedAcid ? Cart.lib.layout.compass.pillLabel(foldedAcid) : null,
    unfoldedLeft: cpUnfolded.left.map(g => g.q.split('#')[1]).sort(),
    unfoldedRight: cpUnfolded.right.map(g => g.q.split('#')[1]).sort()
  },
  attrs: {
    scalars: classified.scalars.map(x => x.predicate),
    bools: classified.bools.map(x => [x.predicate, x.value]),
    tags: classified.tags.map(x => [x.predicate, x.facts.length]),
    prose: classified.prose.map(x => x.predicate),
    compactCount: classified.compactCount
  }
}));
")

(fiveam:test ui-scale-views-containment-graph-compass-and-attrs
  (if (not (ui-node))
      (fiveam:skip "node is not installed; UI scale helpers not checked")
      (let* ((root (namestring (ui-source-root)))
             (res (parse-json (uiop:run-program (list "node" "-e" *ui-scale-views-harness* root)
                                                :output :string :error-output :string)))
             (ct (gethash "containment" res))
             (gr (gethash "graph" res))
             (cp (gethash "compass" res))
             (at (gethash "attrs" res)))
        ;; Containment
        (fiveam:is (null (gethash "autoShowLoose" ct)) "unnested defaults OFF when >40 unnested and >=1 nested hierarchy")
        (fiveam:is (= 55 (gethash "autoLooseCount" ct)))
        (fiveam:is (equal '("nh#dungeon") (coerce (gethash "autoRootIds" ct) 'list)))
        (fiveam:is (equal '("Unnested item" "Unnested monster" "Unnested role")
                          (coerce (gethash "shownLabels" ct) 'list))
                   "unnested entities on large clusters group by entity.type")
        (fiveam:is-true (gethash "smallAutoShowLoose" ct) "small clusters keep unnested ON by default")
        (fiveam:is (null (gethash "autoHideZeroNested" ct)) "zero nested hierarchies does not auto-hide unnested")
        ;; Graph
        (let ((types (coerce (gethash "types" gr) 'list)))
          (fiveam:is (equal '("dungeon-branch" "role" "item" "monster")
                            (mapcar (lambda (x) (gethash "type" x)) types)))
          (fiveam:is (equal '(8 12 160 180)
                            (mapcar (lambda (x) (gethash "count" x)) types))))
        (fiveam:is (equal "backbone" (gethash "backboneMode" gr)))
        (fiveam:is (= 360 (gethash "backboneTotal" gr)))
        (fiveam:is (<= (gethash "backboneCount" gr) 120))
        (fiveam:is (= 8 (gethash "backboneHasAllBranches" gr)))
        (fiveam:is (= 12 (gethash "backboneHasAllRoles" gr)))
        (fiveam:is (= 2 (gethash "backboneHasHubMonsters" gr)))
        (fiveam:is (equal "ego" (gethash "egoMode" gr)))
        (fiveam:is (equal "nh#branch-3" (gethash "egoCenter" gr)))
        (fiveam:is-true (gethash "egoHasBranch3" gr))
        (fiveam:is-true (gethash "egoUnderCap" gr))
        (fiveam:is (null (gethash "byTypeGuarded" gr)))
        (fiveam:is (null (gethash "overrideGuarded" gr)))
        ;; Compass
        (fiveam:is (= 1 (gethash "foldedCount" cp)))
        (fiveam:is (equal '("cockatrice") (coerce (gethash "foldedLeft" cp) 'list)))
        (fiveam:is (equal '("acid-blob" "amulet-of-life-saving") (coerce (gethash "foldedRight" cp) 'list)))
        (fiveam:is-true (gethash "acidBidir" cp))
        (fiveam:is (equal "cured by / cures condition" (gethash "acidPill" cp)))
        (fiveam:is (equal '("acid-blob" "cockatrice") (coerce (gethash "unfoldedLeft" cp) 'list)))
        (fiveam:is (equal '("acid-blob" "amulet-of-life-saving") (coerce (gethash "unfoldedRight" cp) 'list)))
        ;; Attributes classifier (Compass / Inspector / Cards)
        (fiveam:is (equal '("ac-base" "cost" "weight") (coerce (gethash "scalars" at) 'list)))
        (fiveam:is (equalp #(#("burns" nil) #("corrodes" t) #("rots" nil) #("rusts" nil)) (gethash "bools" at)))
        (fiveam:is (equalp #(#("monster-flag" 4)) (gethash "tags" at)))
        (fiveam:is (equal '("statement") (coerce (gethash "prose" at) 'list)))
        (fiveam:is (= 8 (gethash "compactCount" at))))))

(defparameter *ui-completeness-harness* "
const fs = require('fs'), vm = require('vm');
const [dir] = process.argv.slice(1);

// Minimal DOM shim for testing attrs, prose, Inspector, Cards, Compass and Gaps Scorecard rendering
class FakeNode {
  constructor() { this.childNodes = []; this.parentNode = null; }
  get firstChild() { return this.childNodes[0] || null; }
  appendChild(c) { c.parentNode = this; this.childNodes.push(c); return c; }
  removeChild(c) { const i = this.childNodes.indexOf(c); if (i >= 0) { this.childNodes.splice(i, 1); c.parentNode = null; } return c; }
  get textContent() { return this.childNodes.map(c => c.textContent).join(''); }
}
class FakeText extends FakeNode {
  constructor(s) { super(); this._t = String(s); }
  get textContent() { return this._t; }
}
class FakeEl extends FakeNode {
  constructor(tag) {
    super();
    this.tagName = String(tag).toUpperCase();
    this.attrs = {};
    this.style = {};
    this.dataset = {};
    this.value = '';
    this.checked = false;
    this.hidden = false;
    this.classList = {
      add: (...cs) => { const set = new Set((this.attrs['class'] || '').split(/\\s+/).filter(Boolean)); cs.forEach(c => set.add(c)); this.attrs['class'] = Array.from(set).join(' '); },
      remove: (...cs) => { const set = new Set((this.attrs['class'] || '').split(/\\s+/).filter(Boolean)); cs.forEach(c => set.delete(c)); this.attrs['class'] = Array.from(set).join(' '); },
      toggle: (c, on) => { const has = this.classList.contains(c); const next = on === undefined ? !has : !!on; if (next) this.classList.add(c); else this.classList.remove(c); return next; },
      contains: c => (this.attrs['class'] || '').split(/\\s+/).includes(c)
    };
  }
  setAttribute(k, v) { this.attrs[k] = String(v); }
  getAttribute(k) { return k in this.attrs ? this.attrs[k] : null; }
  removeAttribute(k) { delete this.attrs[k]; }
  addEventListener() {}
  removeEventListener() {}
  getBoundingClientRect() { return {width: 800, height: 600, left: 0, top: 0}; }
  focus() {}
  scrollIntoView() {}
  get className() { return this.attrs['class'] || ''; }
  set className(v) { this.attrs['class'] = String(v); }
  walk(fn) { fn(this); this.childNodes.forEach(c => { if (c.walk) c.walk(fn); }); }
  findAll(pred) { const out = []; this.walk(el => { if (pred(el)) out.push(el); }); return out; }
  querySelectorAll(sel) {
    if (sel.startsWith('.')) { const cls = sel.slice(1); return this.findAll(el => el.classList.contains(cls)); }
    return this.findAll(el => el.tagName === sel.toUpperCase());
  }
  querySelector(sel) { return this.querySelectorAll(sel)[0] || null; }
}
globalThis.Node = FakeNode;
globalThis.document = {
  createElement: tag => new FakeEl(tag),
  createElementNS: (_ns, tag) => new FakeEl(tag),
  createTextNode: s => new FakeText(s),
  addEventListener: () => {},
  removeEventListener: () => {},
  body: new FakeEl('body'),
  documentElement: new FakeEl('html')
};
globalThis.window = globalThis;
globalThis.requestAnimationFrame = () => {};
globalThis.cancelAnimationFrame = () => {};
const registeredViews = {};
globalThis.Cart = {
  registerView: spec => { registeredViews[spec.id] = spec; },
  state: {model: null, clusters: []},
  shell: {focusKey: () => null, resolveFocus: () => null, isEnabled: () => true},
  cmd: {
    pendingFacts: () => [],
    pendingRetractions: () => new Set(),
    sourceRef: () => 'test:ref',
    objectFor: (k, v) => k === 'entity' ? {entity: v} : {literal: v},
    queue: {isOpen: () => false, size: () => 0, subscribe: () => {}}
  }
};
for (const f of [
  'core/00-dom.js', 'core/10-api.js', 'core/20-store.js', 'core/30-present.js',
  'lib/forms/schema-slots.js', 'lib/layout/attrs.js', 'lib/layout/common.js',
  'lib/layout/force.js', 'lib/layout/panzoom.js', 'lib/layout/relations.js',
  'views/inspector/view.js', 'views/cards/view.js', 'views/compass/view.js', 'views/gaps/view.js'
]) {
  vm.runInThisContext(';(function(){' + fs.readFileSync(dir + f, 'utf8') + '\\n})();', {filename: f});
}

const C = 'nh';
let fid = 0;
const ent = (slug, type, meta) => ({qid: C + '#' + slug, slug, canonical_name: slug.replace(/-/g, ' '), meta_kind: meta || 'concept', type, is_stub: false});
const fact = (s, p, o, ref) => ({
  id: 'f' + (++fid), subject: C + '#' + s, predicate: p, status: 'active',
  source_ref: ref || 'nethack-5.0.0:include/monsters.h',
  object: o === null ? {absent: true} : (typeof o === 'string' && o.startsWith('#') ? {entity: C + o} : {literal: o})
});

const records = {
  'schema-card': [
    {type: 'creature', meta_kind: 'concept', expected_predicates: ['supertype']},
    {type: 'monster', parent_type: 'creature', meta_kind: 'concept', expected_predicates: ['attacks', 'corpse-effect']}
  ],
  entity: [
    ent('animal', 'monster'),
    ent('newt', 'monster'),
    ent('acid-blob', 'monster'),
    ent('grid-bug', 'monster'),
    ent('ghost-stub', 'monster')
  ],
  fact: [
    // animal is a taxonomy root (newt, acid-blob, grid-bug point to it via supertype)
    fact('newt', 'supertype', '#animal'),
    fact('acid-blob', 'supertype', '#animal'),
    fact('grid-bug', 'supertype', '#animal'),
    // animal: attacks positive, corpse-effect verified absent
    fact('animal', 'attacks', 'bite 1d2'),
    fact('animal', 'corpse-effect', null, 'nethack-5.0.0:include/monsters.h'),
    // newt: attacks positive, corpse-effect positive
    fact('newt', 'attacks', 'bite 1d2'),
    fact('newt', 'corpse-effect', 'energy boost'),
    // acid-blob: attacks verified absent, corpse-effect positive, plus absence-contradiction test on extra pred
    fact('acid-blob', 'attacks', null, 'nethack-5.0.0:src/monst.c'),
    fact('acid-blob', 'corpse-effect', 'cures stoning'),
    fact('acid-blob', 'special-drop', null, 'nethack-5.0.0:src/monst.c'),
    fact('acid-blob', 'special-drop', 'acid venom', 'nethack-5.0.0:src/monst.c'),
    // grid-bug: attacks unchecked, corpse-effect verified absent
    fact('grid-bug', 'corpse-effect', null, 'nethack-5.0.0:include/monsters.h'),
    // absent entity-valued predicate should NOT create edges
    fact('newt', 'drops-item', null, 'nethack-5.0.0:src/monst.c')
  ],
  'source-anchor': [
    {id: 'a1', anchor_key: 'nh:mon/newt', kind: 'symbol', locator: 'src/monst.c:10', title: 'newt', coverage_status: 'cataloged'},
    {id: 'a2', anchor_key: 'nh:mon/acid-blob', kind: 'symbol', locator: 'src/monst.c:42', title: 'acid blob', coverage_status: 'cataloged'},
    {id: 'a3', anchor_key: 'nh:mon/debug', kind: 'symbol', locator: 'src/monst.c:99', title: 'debug mon', coverage_status: 'out-of-scope', scope_rationale: 'Debug only'},
    {id: 'a4', anchor_key: 'nh:mon/kobold', kind: 'symbol', locator: 'src/monst.c:120', title: 'kobold', coverage_status: 'uncataloged'}
  ]
};
records.entity[4].is_stub = true;

const m = new Cart.store.Model({cluster: {id: C, version: 2}, records}, {layer_kind: 'general'});
Cart.state.model = m;

// 1. Store helpers & facetStatus
const absentFact = records.fact[4]; // animal corpse-effect absent
const posFact = records.fact[3];
const animalStatus = m.facetStatus(C + '#animal');
const gridBugMissing = m.missingFacets(C + '#grid-bug');
const animalMissing = m.missingFacets(C + '#animal');
const acidDisputes = m.disputesOf(C + '#acid-blob');

// 2. Relations projector & Compass zones exclude absent facts
const proj = Cart.lib.layout.relations.project(m);
const absentEdges = proj.edges.filter(e => e.pred === 'drops-item' || e.pred === 'corpse-effect' || e.pred === 'attacks');
const cpZones = Cart.lib.layout.compass.collectZones(m, proj, C + '#newt');

// 3. Attrs classifier & rendered chip + tooltip
const animalClassified = Cart.attrs.classify(Cart.attrs.literalFactsOf(m, C + '#animal'));
const animalAttrEl = Cart.attrs.render(animalClassified, {m});
const absentChips = animalAttrEl.querySelectorAll('.attr-absent');

// 4. Prose / Fact description / Schema slots valueText
const proseGrid = Cart.prose.facets(m, C + '#grid-bug');
const proseText = proseGrid.map(s => s.node.textContent).join(' ');
const factDesc = Cart.presentation.describe(absentFact, 'fact');
const slotValText = Cart.forms.slots.valueText(absentFact.object);
const slotKey = Cart.forms.slots.objectKey(absentFact.object);

// 5. Mount Inspector, Cards, Compass views and verify clean rendering (no undefined / [object Object])
const baseCtx = {
  cluster: C, info: {id: C, layer_kind: 'general', gate_status: 'draft', version: 2},
  model: m, mode: 'general', selection: new Set(),
  api: {tool: () => Promise.resolve({findings: [], counts: {}, stubs: [], total: 0})},
  store: Cart.store, isEnabled: () => true, onSelection: () => {},
  navigate: () => {}, setFocus: () => {}, select: () => {}, refresh: () => {}
};
const inspEl = new FakeEl('div');
registeredViews.inspector.mount(inspEl, Object.assign({}, baseCtx, {focus: {obj: C + '#animal', type: 'entity'}}));
const cardsEl = new FakeEl('div');
registeredViews.cards.mount(cardsEl, baseCtx);
const compEl = new FakeEl('div');
registeredViews.compass.mount(compEl, Object.assign({}, baseCtx, {focus: {obj: C + '#animal', type: 'entity'}}));

// 6. Gaps & Gate Completeness Scorecard
const findings = [
  {kind: 'absence-contradiction', severity: 'blocking', subjects: [C + '#acid-blob'], detail: {predicate: 'special-drop'}},
  {kind: 'single-valued-contradiction', severity: 'blocking', subjects: [C + '#newt'], detail: {predicate: 'supertype'}},
  {kind: 'missing-expected-facet', severity: 'advisory', subjects: [C + '#grid-bug'], detail: {predicates: ['attacks']}}
];
const sc = Cart.gaps.computeScorecard(m, findings);
const scEl = Cart.gaps.renderScorecard(m, findings);
const scText = scEl.textContent;
const emptyModel = new Cart.store.Model({cluster: {id: 'empty', version: 1}, records: {entity: [], fact: []}}, {layer_kind: 'general'});

console.log(JSON.stringify({
  helpers: {
    isAbsentTrue: Cart.store.isAbsent({absent: true}),
    isAbsentFalse: Cart.store.isAbsent({literal: true}),
    isAbsentFactTrue: Cart.store.isAbsentFact(absentFact),
    isAbsentFactFalse: Cart.store.isAbsentFact(posFact),
    absentObjectQidIsNull: Cart.store.objectQid(absentFact) === null,
    absentFactValueUndef: Cart.store.factValue(absentFact) === undefined,
    byObjectCount: m.byObject.size
  },
  facets: {
    animalSupertype: animalStatus.find(s => s.facet === 'supertype' && s.source === 'schema'),
    animalSupertypePillar: animalStatus.find(s => s.facet === 'supertype' && s.source === 'pillar'),
    animalCorpse: animalStatus.find(s => s.facet === 'corpse-effect'),
    animalMissing,
    gridBugMissing,
    acidDisputePreds: acidDisputes.map(x => x.predicate)
  },
  relations: {
    absentEdgeCount: absentEdges.length,
    totalEdges: proj.edges.length,
    compassTop: cpZones.top.map(g => g.q)
  },
  attrs: {
    absentCount: animalClassified.absentCount,
    chipCount: absentChips.length,
    chipText: absentChips[0] ? absentChips[0].textContent : null,
    chipTitle: absentChips[0] ? absentChips[0].getAttribute('title') : null
  },
  text: {
    factDesc,
    slotValText,
    slotKey,
    proseHasNoneVerified: proseText.includes('none (verified)'),
    proseHasUndefined: proseText.includes('undefined') || proseText.includes('[object Object]'),
    inspectorHasNoneVerified: inspEl.textContent.includes('none (verified)'),
    inspectorHasUndefined: inspEl.textContent.includes('undefined') || inspEl.textContent.includes('[object Object]'),
    cardsHasNoneVerified: cardsEl.textContent.includes('none (verified)'),
    cardsHasUndefined: cardsEl.textContent.includes('undefined') || cardsEl.textContent.includes('[object Object]'),
    compassHasNoneVerified: compEl.textContent.includes('none (verified)'),
    compassHasUndefined: compEl.textContent.includes('undefined') || compEl.textContent.includes('[object Object]')
  },
  scorecard: {
    symbols: sc.symbols,
    facets: sc.facets,
    contraTotal: sc.contradictions.total,
    contraAbsence: sc.contradictions.absence.length,
    contraSingle: sc.contradictions.singleValued.length,
    renderedHasSymbolHeading: scText.includes('Symbol Enumeration Coverage'),
    renderedHasFacetHeading: scText.includes('Schema Facet Completeness'),
    renderedHasAbsenceContra: scText.includes('absence-contradiction'),
    renderedHasSingleContra: scText.includes('single-valued-contradiction'),
    renderedHasKobold: scText.includes('nh:mon/kobold'),
    emptyScorecardIsNull: Cart.gaps.renderScorecard(emptyModel, []) === null
  }
}));
")

(fiveam:test ui-absent-facts-and-completeness-scorecard
  (if (not (ui-node))
      (fiveam:skip "node is not installed; completeness UI not checked")
      (let* ((root (namestring (ui-source-root)))
             (res (parse-json (uiop:run-program (list "node" "-e" *ui-completeness-harness* root)
                                                :output :string :error-output :string)))
             (hp (gethash "helpers" res))
             (fc (gethash "facets" res))
             (rl (gethash "relations" res))
             (at (gethash "attrs" res))
             (tx (gethash "text" res))
             (sc (gethash "scorecard" res)))
        ;; Store helpers
        (fiveam:is-true (gethash "isAbsentTrue" hp))
        (fiveam:is (null (gethash "isAbsentFalse" hp)))
        (fiveam:is-true (gethash "isAbsentFactTrue" hp))
        (fiveam:is (null (gethash "isAbsentFactFalse" hp)))
        (fiveam:is-true (gethash "absentObjectQidIsNull" hp))
        (fiveam:is-true (gethash "absentFactValueUndef" hp))
        (fiveam:is (= 1 (gethash "byObjectCount" hp)) "only animal has incoming entity links; absent facts are skipped")
        ;; Facet status (verified-none & taxonomy roots)
        (let ((sup (gethash "animalSupertype" fc))
              (sup-p (gethash "animalSupertypePillar" fc))
              (crp (gethash "animalCorpse" fc)))
          (fiveam:is-true (gethash "satisfied" sup))
          (fiveam:is-true (gethash "taxonomyRoot" sup))
          (fiveam:is (equal "taxonomy-root" (gethash "via" sup)))
          (fiveam:is-true (gethash "satisfied" sup-p))
          (fiveam:is-true (gethash "taxonomyRoot" sup-p))
          (fiveam:is-true (gethash "satisfied" crp))
          (fiveam:is-true (gethash "verifiedNone" crp))
          (fiveam:is (equal "verified-none" (gethash "status" crp))))
        (fiveam:is (equalp #() (gethash "schema" (gethash "animalMissing" fc))))
        (fiveam:is (equalp #("attacks") (gethash "schema" (gethash "gridBugMissing" fc))))
        (fiveam:is (equal '("special-drop") (coerce (gethash "acidDisputePreds" fc) 'list)))
        ;; Relations & Compass exclude absent facts
        (fiveam:is (= 0 (gethash "absentEdgeCount" rl)))
        (fiveam:is (= 3 (gethash "totalEdges" rl)))
        (fiveam:is (equal '("nh#animal") (coerce (gethash "compassTop" rl) 'list)))
        ;; Attrs chip & tooltip
        (fiveam:is (= 1 (gethash "absentCount" at)))
        (fiveam:is (= 1 (gethash "chipCount" at)))
        (fiveam:is (equal "none (verified)" (gethash "chipText" at)))
        (fiveam:is (equal "Verified absent — source: nethack-5.0.0:include/monsters.h" (gethash "chipTitle" at)))
        ;; Views render none (verified) and NEVER undefined or [object Object]
        (fiveam:is (equal "animal corpse-effect none (verified)" (gethash "factDesc" tx)))
        (fiveam:is (equal "none (verified)" (gethash "slotValText" tx)))
        (fiveam:is (equal "a:true" (gethash "slotKey" tx)))
        (fiveam:is-true (gethash "proseHasNoneVerified" tx))
        (fiveam:is (null (gethash "proseHasUndefined" tx)))
        (fiveam:is-true (gethash "inspectorHasNoneVerified" tx))
        (fiveam:is (null (gethash "inspectorHasUndefined" tx)))
        (fiveam:is-true (gethash "cardsHasNoneVerified" tx))
        (fiveam:is (null (gethash "cardsHasUndefined" tx)))
        (fiveam:is-true (gethash "compassHasNoneVerified" tx))
        (fiveam:is (null (gethash "compassHasUndefined" tx)))
        ;; Gaps & Gate Completeness Scorecard
        (let* ((sym (gethash "symbols" sc))
               (fac (gethash "facets" sc))
               (rows (coerce (gethash "rows" fac) 'list)))
          (fiveam:is (= 4 (gethash "total" sym)))
          (fiveam:is (= 2 (gethash "cataloged" sym)))
          (fiveam:is (= 1 (gethash "outOfScope" sym)))
          (fiveam:is (= 1 (gethash "uncatalogedCount" sym)))
          (fiveam:is (= 75 (gethash "pct" sym)))
          ;; Abstract parent type 'creature' has 0 direct entities and is skipped; 'monster' has 3 expected predicates
          (fiveam:is (= 3 (length rows)))
          (flet ((row (pred) (find-if (lambda (r) (equal pred (gethash "predicate" r))) rows)))
            (let ((atk (row "attacks"))
                  (crp (row "corpse-effect"))
                  (sup (row "supertype")))
              (fiveam:is (= 4 (gethash "entities" atk)))
              (fiveam:is (= 2 (gethash "asserted" atk)))
              (fiveam:is (= 1 (gethash "verifiedNone" atk)))
              (fiveam:is (= 1 (gethash "unchecked" atk)))
              (fiveam:is (= 75 (gethash "pct" atk)))
              (fiveam:is (= 4 (gethash "entities" crp)))
              (fiveam:is (= 2 (gethash "asserted" crp)))
              (fiveam:is (= 2 (gethash "verifiedNone" crp)))
              (fiveam:is (= 0 (gethash "unchecked" crp)))
              (fiveam:is (= 100 (gethash "pct" crp)))
              ;; supertype: 3 asserted + 1 taxonomy root = 100% complete, 0 unchecked
              (fiveam:is (= 4 (gethash "entities" sup)))
              (fiveam:is (= 3 (gethash "asserted" sup)))
              (fiveam:is (= 1 (gethash "taxonomyRoots" sup)))
              (fiveam:is (= 0 (gethash "unchecked" sup)))
              (fiveam:is (= 100 (gethash "pct" sup)))))
          (fiveam:is (= 12 (gethash "totalChecks" fac)))
          (fiveam:is (= 1 (gethash "totalUnchecked" fac)))
          (fiveam:is (= 2 (gethash "contraTotal" sc)))
          (fiveam:is (= 1 (gethash "contraAbsence" sc)))
          (fiveam:is (= 1 (gethash "contraSingle" sc)))
          (fiveam:is-true (gethash "renderedHasSymbolHeading" sc))
          (fiveam:is-true (gethash "renderedHasFacetHeading" sc))
          (fiveam:is-true (gethash "renderedHasAbsenceContra" sc))
          (fiveam:is-true (gethash "renderedHasSingleContra" sc))
          (fiveam:is-true (gethash "renderedHasKobold" sc))
          (fiveam:is-true (gethash "emptyScorecardIsNull" sc))))))

(defparameter *ui-query-and-inspector-polish-harness* "
const fs = require('fs'), vm = require('vm');
const [dir] = process.argv.slice(1);

class FakeNode {
  constructor() { this.childNodes = []; this.parentNode = null; }
  get firstChild() { return this.childNodes[0] || null; }
  appendChild(c) { c.parentNode = this; this.childNodes.push(c); return c; }
  removeChild(c) { const i = this.childNodes.indexOf(c); if (i >= 0) { this.childNodes.splice(i, 1); c.parentNode = null; } return c; }
  get textContent() { return this.childNodes.map(c => c.textContent).join(''); }
}
class FakeText extends FakeNode {
  constructor(s) { super(); this._t = String(s); }
  get textContent() { return this._t; }
}
class FakeEl extends FakeNode {
  constructor(tag) {
    super();
    this.tagName = String(tag).toUpperCase();
    this.attrs = {};
    this.style = {};
    this.dataset = {};
    this.value = '';
    this.checked = false;
    this.disabled = false;
    this.hidden = false;
    this.classList = {
      add: (...cs) => { const set = new Set((this.attrs['class'] || '').split(/\\s+/).filter(Boolean)); cs.forEach(c => set.add(c)); this.attrs['class'] = Array.from(set).join(' '); },
      remove: (...cs) => { const set = new Set((this.attrs['class'] || '').split(/\\s+/).filter(Boolean)); cs.forEach(c => set.delete(c)); this.attrs['class'] = Array.from(set).join(' '); },
      toggle: (c, on) => { const has = this.classList.contains(c); const next = on === undefined ? !has : !!on; if (next) this.classList.add(c); else this.classList.remove(c); return next; },
      contains: c => (this.attrs['class'] || '').split(/\\s+/).includes(c)
    };
  }
  setAttribute(k, v) { this.attrs[k] = String(v); }
  getAttribute(k) { return k in this.attrs ? this.attrs[k] : null; }
  removeAttribute(k) { delete this.attrs[k]; }
  addEventListener() {}
  removeEventListener() {}
  getBoundingClientRect() { return {width: 800, height: 600, left: 0, top: 0}; }
  focus() {}
  scrollIntoView() {}
  get className() { return this.attrs['class'] || ''; }
  set className(v) { this.attrs['class'] = String(v); }
  walk(fn) { fn(this); this.childNodes.forEach(c => { if (c.walk) c.walk(fn); }); }
  findAll(pred) { const out = []; this.walk(el => { if (pred(el)) out.push(el); }); return out; }
  querySelectorAll(sel) {
    if (sel.startsWith('.')) { const cls = sel.slice(1); return this.findAll(el => el.classList.contains(cls)); }
    return this.findAll(el => el.tagName === sel.toUpperCase());
  }
  querySelector(sel) { return this.querySelectorAll(sel)[0] || null; }
}
globalThis.Node = FakeNode;
globalThis.document = {
  createElement: tag => new FakeEl(tag),
  createElementNS: (_ns, tag) => new FakeEl(tag),
  createTextNode: s => new FakeText(s),
  addEventListener: () => {},
  removeEventListener: () => {},
  body: new FakeEl('body'),
  documentElement: new FakeEl('html')
};
globalThis.window = globalThis;
const registeredViews = {};
globalThis.Cart = {
  registerView: spec => { registeredViews[spec.id] = spec; },
  state: {model: null, clusters: []},
  shell: {focusKey: () => null, resolveFocus: () => null, isEnabled: () => true},
  cmd: {
    pendingFacts: () => [],
    pendingRetractions: () => new Set(),
    sourceRef: () => 'test:ref',
    objectFor: (k, v) => k === 'entity' ? {entity: v} : {literal: v},
    queue: {isOpen: () => false, size: () => 0, subscribe: () => {}}
  }
};
for (const f of [
  'core/00-dom.js', 'core/10-api.js', 'core/20-store.js', 'core/30-present.js',
  'lib/layout/attrs.js',
  'views/query/view.js', 'views/inspector/view.js', 'views/cards/view.js'
]) {
  vm.runInThisContext(';(function(){' + fs.readFileSync(dir + f, 'utf8') + '\\n})();', {filename: f});
}

const C = 'nh';
let fid = 0;
const ent = (slug, name, type, summary, extra) => Object.assign({
  qid: C + '#' + slug, slug, canonical_name: name, meta_kind: 'concept',
  type, summary: summary || '', is_stub: false
}, extra || {});
const fact = (s, p, o, ref) => ({
  id: 'f' + (++fid), subject: C + '#' + s, predicate: p, status: 'active',
  source_ref: ref || 'nethack-5.0.0:src/objects.c',
  object: o === null ? {absent: true} : (typeof o === 'string' && o.startsWith('#') ? {entity: C + o} : {literal: o})
});

const entities = [
  ent('cat-scroll', 'Scrolls', 'category', 'Magical parchment scrolls'),
  ent('mat-iron', 'Iron', 'material', 'Ferrous metal subject to rust'),
  ent('dsm-silver', 'Silver Dragon Scale Mail', 'item', 'Reflective dragon scale armor'),
  ent('mithril-coat', 'Elven Mithril-coat', 'item', 'Light rustproof elven armor'),
  ent('plate-mail', 'Plate Mail', 'item', 'Heavy iron armor that rusts'),
  ent('leather-armor', 'Leather Armor', 'item', 'Basic light armor'),
  ent('scroll-identify', 'Scroll of Identify', 'item', 'Reveals properties of items'),
  ent('scroll-enchant-armor', 'Scroll of Enchant Armor', 'item', 'Increases armor enchantment'),
  ent('scroll-genocide', 'Scroll of Genocide', 'item', 'Wipes out a monster species'),
  ent('rust-monster', 'Rust Monster', 'monster', 'Corrodes metal equipment'),
  ent('xorn', 'Xorn', 'monster', 'Phases through stone and eats metal'),
  ent('acid-blob', 'Acid Blob', 'monster', 'Passive acidic blob'),
  ent('newt', 'Newt', 'monster', 'Tiny harmless dungeon lizard'),
  ent('petrification', 'Petrification', 'instadeath', 'Turned to stone'),
  ent('sliming', 'Sliming', 'instadeath', 'Turned into green slime'),
  ent('drawbridge', 'Crushed by Drawbridge', 'instadeath', 'Fatal drawbridge crush')
];
const facts = [
  // Armor items
  fact('dsm-silver', 'armor-slot', 'suit'), fact('dsm-silver', 'rusts', false), fact('dsm-silver', 'ac-base', 9),
  fact('mithril-coat', 'armor-slot', 'suit'), fact('mithril-coat', 'rusts', 'false'), fact('mithril-coat', 'ac-base', 5),
  fact('plate-mail', 'armor-slot', 'suit'), fact('plate-mail', 'rusts', true), fact('plate-mail', 'ac-base', 7),
  fact('leather-armor', 'armor-slot', 'suit'), fact('leather-armor', 'rusts', false), fact('leather-armor', 'ac-base', 2),
  // Scrolls
  fact('scroll-identify', 'supertype', '#cat-scroll'), fact('scroll-identify', 'cost', 20),
  fact('scroll-enchant-armor', 'supertype', '#cat-scroll'), fact('scroll-enchant-armor', 'cost', 80),
  fact('scroll-genocide', 'supertype', '#cat-scroll'), fact('scroll-genocide', 'cost', 60),
  // Monsters (note: rust-monster ONLY has inverse fact via mat-iron eaten-by rust-monster!)
  fact('mat-iron', 'eaten-by', '#rust-monster'),
  fact('xorn', 'eats-material', '#mat-iron'),
  fact('acid-blob', 'corpse-effect', null, 'nethack-5.0.0:src/eat.c'),
  fact('newt', 'corpse-effect', 'energy boost'),
  // Instadeaths
  fact('petrification', 'life-saving-works', true),
  fact('sliming', 'life-saving-works', false),
  fact('drawbridge', 'life-saving-works', false)
];
const schemaCards = [
  {type: 'equipment', meta_kind: 'concept', expected_predicates: ['cost']},
  {type: 'item', parent_type: 'equipment', meta_kind: 'concept', expected_predicates: ['armor-slot', 'ac-base', 'rusts']},
  {type: 'monster', meta_kind: 'concept', expected_predicates: ['corpse-effect']},
  {type: 'instadeath', meta_kind: 'concept', expected_predicates: ['life-saving-works']}
];
const predicateDefs = [
  {slug: 'eats-material', cardinality: 'multi', value_kind: 'entity', inverse: 'eaten-by'},
  {slug: 'eaten-by', cardinality: 'multi', value_kind: 'entity', inverse: 'eats-material'}
];

const m = new Cart.store.Model({
  cluster: {id: C, version: 5},
  records: {entity: entities, fact: facts, 'schema-card': schemaCards, 'predicate-def': predicateDefs}
}, {layer_kind: 'general'});
Cart.state.model = m;

const Q = Cart.queryView;
const inv = Q.buildInverseMap(m);

// 1. Multi-condition: type=item AND armor-slot=suit AND rusts=false AND ac-base>=5
const qArmor = Q.evaluateQuery(m, {
  type: 'item',
  clauses: [
    {predicate: 'armor-slot', op: 'eq', value: 'suit'},
    {predicate: 'rusts', op: 'eq', value: 'false'},
    {predicate: 'ac-base', op: 'gte', value: '5'}
  ],
  sort: 'pred:ac-base:desc'
});

// 2. Numeric <= + >= range
const qRange = Q.evaluateQuery(m, {
  type: 'item',
  clauses: [
    {predicate: 'ac-base', op: 'gte', value: '5'},
    {predicate: 'ac-base', op: 'lte', value: '8'}
  ],
  sort: 'pred:ac-base:asc'
});

// 3. Inverse predicate resolution: type=monster AND eats-material=mat-iron
const qInv = Q.evaluateQuery(m, {
  type: 'monster',
  clauses: [{predicate: 'eats-material', op: 'eq', value: 'mat-iron'}]
});
const monsterPreds = Q.availablePredicates(m, 'monster', inv);
const eatsSuggs = Q.valueSuggestions(m, 'monster', 'eats-material', inv);

// 4. Boolean equals on instadeath: life-saving-works=false
const qInsta = Q.evaluateQuery(m, {
  type: 'instadeath',
  clauses: [{predicate: 'life-saving-works', op: 'eq', value: 'false'}]
});

// 5. Entity equals + numeric equals: type=item AND supertype=cat-scroll AND cost=60
const qScroll = Q.evaluateQuery(m, {
  type: 'item',
  clauses: [
    {predicate: 'supertype', op: 'eq', value: 'cat-scroll'},
    {predicate: 'cost', op: 'eq', value: '60'}
  ]
});

// 6. Unary ops: present / absent / missing on monster corpse-effect
const qPres = Q.evaluateQuery(m, {type: 'monster', clauses: [{predicate: 'corpse-effect', op: 'present'}]});
const qAbs = Q.evaluateQuery(m, {type: 'monster', clauses: [{predicate: 'corpse-effect', op: 'absent'}]});
const qMiss = Q.evaluateQuery(m, {type: 'monster', clauses: [{predicate: 'corpse-effect', op: 'missing'}]});

// 7. neq, contains, search, type inheritance (equipment includes item), name Z-A sort
const qNeq = Q.evaluateQuery(m, {
  type: 'item',
  clauses: [
    {predicate: 'armor-slot', op: 'present'},
    {predicate: 'rusts', op: 'neq', value: 'true'}
  ]
});
const qContains = Q.evaluateQuery(m, {
  type: 'monster',
  clauses: [{predicate: 'corpse-effect', op: 'contains', value: 'BOOST'}]
});
const qSearch = Q.evaluateQuery(m, {type: 'item', search: 'dragon armor'});
const qInherit = Q.evaluateQuery(m, {type: 'equipment'});
const qNameDesc = Q.evaluateQuery(m, {type: 'instadeath', sort: 'name:desc'});

// 8. Export TSV & JSON + Presets
const tsv = Q.formatTsv(qArmor);
const jsonExport = JSON.parse(Q.formatJson(qAbs));
const presets = Q.suggestPresets(m, inv);

// 9. Pagination with 235 items
const bigEnts = [];
for (let i = 0; i < 235; i++) bigEnts.push(ent('bulk-' + String(i).padStart(3, '0'), 'Bulk ' + i, 'item', 'Bulk item'));
const bigModel = new Cart.store.Model({cluster: {id: C, version: 1}, records: {entity: bigEnts, fact: []}}, {layer_kind: 'general'});
const p1 = Q.evaluateQuery(bigModel, {type: 'item', limit: 200, offset: 0});
const p2 = Q.evaluateQuery(bigModel, {type: 'item', limit: 200, offset: 200});

// 10. Mount Query view in FakeEl DOM
const baseCtx = {
  cluster: C, info: {id: C, layer_kind: 'general', gate_status: 'draft', version: 5},
  model: m, mode: 'general', selection: new Set(),
  store: Cart.store, isEnabled: () => true, onSelection: () => {},
  navigate: () => {}, setFocus: () => {}, select: () => {}, refresh: () => {}
};
const queryEl = new FakeEl('div');
registeredViews.query.mount(queryEl, baseCtx);

// 11. Inspector & Cards polish: no 4-pillar noise on general/app-design, kept on source-catalog
const inspGeneral = new FakeEl('div');
registeredViews.inspector.mount(inspGeneral, Object.assign({}, baseCtx, {focus: {obj: C + '#newt', type: 'entity'}}));

const appModel = new Cart.store.Model({
  cluster: {id: 'app', version: 1},
  records: {entity: [{qid: 'app#svc', slug: 'svc', canonical_name: 'Service', meta_kind: 'concept', type: 'service', is_stub: false}], fact: []}
}, {layer_kind: 'app-design'});
const inspApp = new FakeEl('div');
registeredViews.inspector.mount(inspApp, Object.assign({}, baseCtx, {
  cluster: 'app', info: {id: 'app', layer_kind: 'app-design', version: 1}, model: appModel,
  focus: {obj: 'app#svc', type: 'entity'}
}));

const catModel = new Cart.store.Model({
  cluster: {id: 'cat', version: 1},
  records: {entity: [{qid: 'cat#frame', slug: 'frame', canonical_name: 'Frame', meta_kind: 'concept', type: 'concept', is_stub: false}], fact: []}
}, {layer_kind: 'source-catalog'});
const inspCat = new FakeEl('div');
registeredViews.inspector.mount(inspCat, Object.assign({}, baseCtx, {
  cluster: 'cat', info: {id: 'cat', layer_kind: 'source-catalog', version: 1}, model: catModel,
  focus: {obj: 'cat#frame', type: 'entity'}
}));

const cardsEl = new FakeEl('div');
registeredViews.cards.mount(cardsEl, baseCtx);

console.log(JSON.stringify({
  query: {
    armorSlugs: qArmor.matches.map(r => r.entity.slug),
    armorActivePreds: qArmor.activePredicates,
    rangeSlugs: qRange.matches.map(r => r.entity.slug),
    invSlugs: qInv.matches.map(r => r.entity.slug),
    monsterHasEats: monsterPreds.some(p => p.predicate === 'eats-material'),
    eatsSuggValues: eatsSuggs.map(s => s.value),
    instaSlugs: qInsta.matches.map(r => r.entity.slug),
    scrollSlugs: qScroll.matches.map(r => r.entity.slug),
    presSlugs: qPres.matches.map(r => r.entity.slug),
    absSlugs: qAbs.matches.map(r => r.entity.slug),
    missSlugs: qMiss.matches.map(r => r.entity.slug),
    neqSlugs: qNeq.matches.map(r => r.entity.slug),
    containsSlugs: qContains.matches.map(r => r.entity.slug),
    searchSlugs: qSearch.matches.map(r => r.entity.slug),
    inheritCount: qInherit.totalMatches,
    nameDescSlugs: qNameDesc.matches.map(r => r.entity.slug),
    tsvFirstLine: tsv.split('\\n')[0],
    tsvLineCount: tsv.split('\\n').length,
    jsonAbsObj: jsonExport[0] ? jsonExport[0]['corpse-effect'] : null,
    presetCount: presets.length,
    page1Rows: p1.rows.length,
    page1Total: p1.totalMatches,
    page1HasMore: p1.hasMore,
    page2Rows: p2.rows.length,
    page2HasMore: p2.hasMore,
    mountedHasShowing: queryEl.textContent.includes('Showing 16 of 16 entities'),
    mountedHasUndefined: queryEl.textContent.includes('undefined') || queryEl.textContent.includes('[object Object]')
  },
  polish: {
    generalHasCorpse: inspGeneral.textContent.includes('corpse-effect'),
    generalHasIdentityBasis: inspGeneral.textContent.includes('identity-basis'),
    generalHasLifetimeOwner: inspGeneral.textContent.includes('lifetime-owner'),
    generalHasNotReported: inspGeneral.textContent.includes('(not reported)'),
    appHasIdentityBasis: inspApp.textContent.includes('identity-basis'),
    appHasNotReported: inspApp.textContent.includes('(not reported)'),
    catHasIdentityBasis: inspCat.textContent.includes('identity-basis'),
    catHasLifetimeOwner: inspCat.textContent.includes('lifetime-owner'),
    cardsHasPillarMissing: cardsEl.textContent.includes('identity-basis  · missing')
  }
}));
")

(fiveam:test ui-query-view-and-inspector-polish
  (let ((attrs-css (uiop:read-file-string (merge-pathnames "lib/layout/attrs.css" (ui-source-root)) :external-format :utf-8)))
    (fiveam:is-true (ppcre:scan "\\.attr-absent\\{[^}]*white-space:\\s*nowrap" attrs-css)
                    ".attr-absent must set white-space: nowrap")
    (fiveam:is-true (ppcre:scan "\\.attr-grid\\{[^}]*minmax\\(2[0-9][0-9]px" attrs-css)
                    ".attr-grid must bump minmax column width to >= 200px"))
  (if (not (ui-node))
      (fiveam:skip "node is not installed; query view and inspector polish not checked")
      (let* ((root (namestring (ui-source-root)))
             (res (parse-json (uiop:run-program (list "node" "-e" *ui-query-and-inspector-polish-harness* root)
                                                :output :string :error-output :string)))
             (q (gethash "query" res))
             (p (gethash "polish" res)))
        ;; Multi-condition armor query (sorted by ac-base desc)
        (fiveam:is (equal '("dsm-silver" "mithril-coat") (coerce (gethash "armorSlugs" q) 'list)))
        (fiveam:is (equal '("armor-slot" "rusts" "ac-base") (coerce (gethash "armorActivePreds" q) 'list)))
        ;; Numeric range >= and <= sorted asc
        (fiveam:is (equal '("mithril-coat" "plate-mail") (coerce (gethash "rangeSlugs" q) 'list)))
        ;; Inverse predicate resolution
        (fiveam:is (equal '("rust-monster" "xorn") (coerce (gethash "invSlugs" q) 'list)))
        (fiveam:is-true (gethash "monsterHasEats" q))
        (fiveam:is (equal '("mat-iron") (coerce (gethash "eatsSuggValues" q) 'list)))
        ;; Boolean equals
        (fiveam:is (equal '("drawbridge" "sliming") (coerce (gethash "instaSlugs" q) 'list)))
        ;; Entity equals + numeric equals
        (fiveam:is (equal '("scroll-genocide") (coerce (gethash "scrollSlugs" q) 'list)))
        ;; Unary ops: present / absent (verified none) / missing (unchecked)
        (fiveam:is (equal '("newt") (coerce (gethash "presSlugs" q) 'list)))
        (fiveam:is (equal '("acid-blob") (coerce (gethash "absSlugs" q) 'list)))
        (fiveam:is (equal '("rust-monster" "xorn") (coerce (gethash "missSlugs" q) 'list)))
        ;; neq, contains, free-text search, type inheritance, Name Z-A sort
        (fiveam:is (equal '("mithril-coat" "leather-armor" "dsm-silver") (coerce (gethash "neqSlugs" q) 'list)))
        (fiveam:is (equal '("newt") (coerce (gethash "containsSlugs" q) 'list)))
        (fiveam:is (equal '("dsm-silver") (coerce (gethash "searchSlugs" q) 'list)))
        (fiveam:is (= 7 (gethash "inheritCount" q)))
        (fiveam:is (equal '("sliming" "petrification" "drawbridge") (coerce (gethash "nameDescSlugs" q) 'list)))
        ;; TSV / JSON export & presets
        (fiveam:is (equal (format nil "qid~Cname~Ctype~Carmor-slot~Crusts~Cac-base~Csummary"
                                  #\Tab #\Tab #\Tab #\Tab #\Tab #\Tab)
                          (gethash "tsvFirstLine" q)))
        (fiveam:is (= 3 (gethash "tsvLineCount" q)))
        (fiveam:is-true (gethash "absent" (gethash "jsonAbsObj" q)))
        (fiveam:is (>= (gethash "presetCount" q) 2))
        ;; Pagination
        (fiveam:is (= 200 (gethash "page1Rows" q)))
        (fiveam:is (= 235 (gethash "page1Total" q)))
        (fiveam:is-true (gethash "page1HasMore" q))
        (fiveam:is (= 35 (gethash "page2Rows" q)))
        (fiveam:is (null (gethash "page2HasMore" q)))
        ;; Mounted DOM check
        (fiveam:is-true (gethash "mountedHasShowing" q))
        (fiveam:is (null (gethash "mountedHasUndefined" q)))
        ;; Inspector & Cards polish: no 4-pillar noise on general / app-design, kept on source-catalog
        (fiveam:is-true (gethash "generalHasCorpse" p))
        (fiveam:is (null (gethash "generalHasIdentityBasis" p)))
        (fiveam:is (null (gethash "generalHasLifetimeOwner" p)))
        (fiveam:is (null (gethash "generalHasNotReported" p)))
        (fiveam:is (null (gethash "appHasIdentityBasis" p)))
        (fiveam:is (null (gethash "appHasNotReported" p)))
        (fiveam:is-true (gethash "catHasIdentityBasis" p))
        (fiveam:is-true (gethash "catHasLifetimeOwner" p))
        (fiveam:is (null (gethash "cardsHasPillarMissing" p))))))

(defparameter *ui-cycle5-harness* "
const fs = require('fs'), vm = require('vm');
const [dir] = process.argv.slice(1);

class FakeNode {
  constructor() { this.childNodes = []; this.parentNode = null; }
  get firstChild() { return this.childNodes[0] || null; }
  appendChild(c) { c.parentNode = this; this.childNodes.push(c); return c; }
  removeChild(c) { const i = this.childNodes.indexOf(c); if (i >= 0) { this.childNodes.splice(i, 1); c.parentNode = null; } return c; }
  get textContent() { return this.childNodes.map(c => c.textContent).join(''); }
}
class FakeText extends FakeNode {
  constructor(s) { super(); this._t = String(s); }
  get textContent() { return this._t; }
}
class FakeEl extends FakeNode {
  constructor(tag) {
    super();
    this.tagName = String(tag).toUpperCase();
    this.attrs = {};
    this.style = {};
    this.dataset = {};
    this.value = '';
    this.checked = false;
    this.disabled = false;
    this.hidden = false;
    this._listeners = {};
    this.classList = {
      add: (...cs) => { const set = new Set((this.attrs['class'] || '').split(/\\s+/).filter(Boolean)); cs.forEach(c => set.add(c)); this.attrs['class'] = Array.from(set).join(' '); },
      remove: (...cs) => { const set = new Set((this.attrs['class'] || '').split(/\\s+/).filter(Boolean)); cs.forEach(c => set.delete(c)); this.attrs['class'] = Array.from(set).join(' '); },
      toggle: (c, on) => { const has = this.classList.contains(c); const next = on === undefined ? !has : !!on; if (next) this.classList.add(c); else this.classList.remove(c); return next; },
      contains: c => (this.attrs['class'] || '').split(/\\s+/).includes(c)
    };
  }
  setAttribute(k, v) { this.attrs[k] = String(v); }
  getAttribute(k) { return k in this.attrs ? this.attrs[k] : null; }
  removeAttribute(k) { delete this.attrs[k]; }
  addEventListener(ev, fn) { (this._listeners[ev] = this._listeners[ev] || []).push(fn); }
  removeEventListener() {}
  click() { (this._listeners.click || []).forEach(fn => fn({currentTarget: this, target: this, preventDefault: () => {}, stopPropagation: () => {}})); }
  getBoundingClientRect() { return {width: 800, height: 600, left: 0, top: 0}; }
  focus() {}
  scrollIntoView() {}
  contains(node) { let cur = node; while (cur) { if (cur === this) return true; cur = cur.parentNode; } return false; }
  get className() { return this.attrs['class'] || ''; }
  set className(v) { this.attrs['class'] = String(v); }
  walk(fn) { fn(this); this.childNodes.forEach(c => { if (c.walk) c.walk(fn); }); }
  findAll(pred) { const out = []; this.walk(el => { if (pred(el)) out.push(el); }); return out; }
  querySelectorAll(sel) {
    if (sel.startsWith('.')) { const cls = sel.slice(1); return this.findAll(el => el.classList.contains(cls)); }
    return this.findAll(el => el.tagName === sel.toUpperCase());
  }
  querySelector(sel) { return this.querySelectorAll(sel)[0] || null; }
}
globalThis.Node = FakeNode;
globalThis.document = {
  createElement: tag => new FakeEl(tag),
  createElementNS: (_ns, tag) => new FakeEl(tag),
  createTextNode: s => new FakeText(s),
  addEventListener: () => {},
  removeEventListener: () => {},
  body: new FakeEl('body'),
  documentElement: new FakeEl('html'),
  contains: () => true
};
globalThis.window = globalThis;
globalThis.location = {hash: '', origin: 'http://localhost:7070', pathname: '/ui', search: ''};
globalThis.history = {
  pushState: (_s, _t, u) => { globalThis.location.hash = u; },
  replaceState: (_s, _t, u) => { globalThis.location.hash = u; }
};
globalThis.requestAnimationFrame = () => {};
globalThis.cancelAnimationFrame = () => {};

for (const f of [
  'core/00-dom.js', 'core/10-api.js', 'core/20-store.js', 'core/30-present.js', 'core/40-cmd.js', 'core/50-shell.js',
  'lib/layout/attrs.js', 'lib/layout/common.js', 'lib/layout/force.js', 'lib/layout/panzoom.js', 'lib/layout/relations.js',
  'views/query/view.js', 'views/graph/view.js', 'views/inspector/view.js', 'views/cards/view.js', 'views/compass/view.js'
]) {
  vm.runInThisContext(';(function(){' + fs.readFileSync(dir + f, 'utf8') + '\\n})();', {filename: f});
}

const C = 'nh';
let fid = 0;
const ent = (slug, name, type, summary, extra) => Object.assign({
  qid: C + '#' + slug, slug, canonical_name: name, meta_kind: 'concept',
  type, summary: summary || '', is_stub: false
}, extra || {});
const fact = (s, p, o, extra) => Object.assign({
  id: 'f' + (++fid), subject: C + '#' + s, predicate: p, status: 'active',
  source_ref: 'nethack-5.0.0:src/objects.c',
  object: o === null ? {absent: true} : (typeof o === 'string' && o.startsWith('#') ? {entity: C + o} : {literal: o})
}, extra || {});

const entities = [
  ent('mat-iron', 'Iron', 'material', 'Ferrous metal'),
  ent('mat-copper', 'Copper', 'material', 'Conductive reddish metal'),
  ent('dsm-silver', 'Silver Dragon Scale Mail', 'item', 'Reflective dragon armor', {aliases: ['SDSM', 'silver armor']}),
  ent('mithril-coat', 'Elven Mithril-coat', 'item', 'Rustproof elven mail'),
  ent('plate-mail', 'Plate Mail', 'item', 'Heavy iron armor'),
  ent('leather-armor', 'Leather Armor', 'item', 'Light armor'),
  ent('rust-monster', 'Rust Monster', 'monster', 'Eats ferrous metal'),
  ent('xorn', 'Xorn', 'monster', 'Phases through rock and eats metal'),
  ent('acid-blob', 'Acid Blob', 'monster', 'Passive acidic blob'),
  ent('newt', 'Newt', 'monster', 'Harmless dungeon lizard'),
  ent('dwarf', 'Dwarf', 'monster', 'Peaceful miner'),
  ent('gnome', 'Gnome', 'monster', 'Small mines dweller'),
  ent('petrification', 'Petrification', 'instadeath', 'Turned to stone'),
  ent('sliming', 'Sliming', 'instadeath', 'Turned to green slime'),
  ent('drawbridge', 'Drawbridge Crush', 'instadeath', 'Crushed under drawbridge'),
  ent('elbereth', 'Engraving Elbereth', 'tactic', 'Wards off most monsters'),
  ent('price-id', 'Price Identification', 'tactic', 'Identify items by shop prices'),
  ent('altar-id', 'Altar BUC Testing', 'tactic', 'Drop items on altar to check BUC')
];
for (let i = 1; i <= 20; i++) {
  entities.push(ent('eater-' + String(i).padStart(2, '0'), 'Copper Eater ' + i, 'monster', 'Eats copper'));
}

const facts = [
  // Items (concrete type 'item' under abstract supertype 'item-category')
  fact('dsm-silver', 'ac-base', 9), fact('dsm-silver', 'rusts', false),
  fact('mithril-coat', 'ac-base', 5), fact('mithril-coat', 'rusts', false),
  fact('plate-mail', 'ac-base', 7), fact('plate-mail', 'rusts', true),
  fact('leather-armor', 'ac-base', 2), fact('leather-armor', 'rusts', false),
  // Monsters (concrete type 'monster' under abstract supertype 'creature')
  fact('rust-monster', 'eats-material', '#mat-iron'),
  fact('xorn', 'eats-material', '#mat-iron'),
  fact('mat-iron', 'eaten-by', '#xorn'), // already explicit -> must NOT be duplicated in inferredInverseFacts!
  fact('newt', 'eats-material', '#mat-iron', {status: 'retracted'}), // retracted -> must NOT be inferred!
  fact('acid-blob', 'eats-material', null), // absent -> must NOT be inferred!
  fact('dwarf', 'eats-material', 'nh#mat-iron'), // literal (not entity!) -> must NOT be inferred!
  fact('acid-blob', 'corpse-effect', null),
  fact('newt', 'corpse-effect', 'energy boost'),
  fact('dwarf', 'allied-with', '#gnome'), // bidirectional -> infers gnome allied-with dwarf
  // Instadeaths (bool)
  fact('petrification', 'life-saving-works', true),
  fact('sliming', 'life-saving-works', false),
  fact('drawbridge', 'life-saving-works', false),
  // Tactics (entity + categorical)
  fact('elbereth', 'counters', '#rust-monster'),
  fact('price-id', 'counters', '#rust-monster'),
  fact('elbereth', 'stage', 'early'),
  fact('price-id', 'stage', 'early'),
  fact('altar-id', 'stage', 'mid')
];
for (let i = 1; i <= 20; i++) {
  facts.push(fact('eater-' + String(i).padStart(2, '0'), 'eats-material', '#mat-copper'));
}

const schemaCards = [
  {type: 'item-category', meta_kind: 'concept', expected_predicates: ['weight']},
  {type: 'item', parent_type: 'item-category', meta_kind: 'concept', expected_predicates: ['ac-base', 'rusts']},
  {type: 'creature', meta_kind: 'concept', expected_predicates: []},
  {type: 'monster', parent_type: 'creature', meta_kind: 'concept', expected_predicates: ['corpse-effect']},
  {type: 'instadeath', meta_kind: 'concept', expected_predicates: ['life-saving-works']},
  {type: 'tactic', meta_kind: 'concept', expected_predicates: ['stage']}
];
const predicateDefs = [
  {slug: 'eats-material', cardinality: 'multi', value_kind: 'entity', inverse: 'eaten-by'},
  {slug: 'counters', cardinality: 'multi', value_kind: 'entity', inverse_slug: 'countered-by'},
  {slug: 'allied-with', cardinality: 'multi', value_kind: 'entity', bidirectional: true}
];

const m = new Cart.store.Model({
  cluster: {id: C, version: 7},
  records: {entity: entities, fact: facts, 'schema-card': schemaCards, 'predicate-def': predicateDefs}
}, {layer_kind: 'general'});
Cart.state.model = m;

// 1. Concrete & diverse Query examples
const Q = Cart.queryView;
const examples = Q.buildExamples(m);
const exTypes = examples.map(p => p.spec.type);
const exDistinctTypes = Array.from(new Set(exTypes));
const exHasAbstract = exTypes.some(t => t === 'item-category' || t === 'creature');

// 2. Query URL hash encode/decode roundtrip + shell parseHash/buildHash
const origState = {
  type: 'instadeath',
  search: 'green slime',
  sort: 'name:desc',
  excludeStubs: true,
  clauses: [
    {predicate: 'life-saving-works', op: 'eq', value: 'false'},
    {predicate: 'corpse-effect', op: 'absent', value: ''},
    {predicate: 'anchored-in', op: 'contains', value: 'nh:src/monst.c'}
  ]
};
const encodedQs = Q.encodeQueryHash(origState);
const decodedState = Q.decodeQueryHash(encodedQs);
const fullHash = Cart.shell.buildHash({view: 'query', cluster: C, focus: null, query: encodedQs});
const parsedHash = Cart.shell.parseHash(fullHash);
const shareUrl = Q.buildShareUrl(C, origState);

// Mount Query view with hashQuery deep link
let syncedQs = '';
const qEl = new FakeEl('div');
const qView = Cart.shell.views().find(v => v.id === 'query');
qView.mount(qEl, {
  cluster: C, info: {id: C, layer_kind: 'general', version: 7}, model: m, mode: 'general',
  hashQuery: 'type=instadeath&w=life-saving-works:equals:false',
  setHashQuery: qs => { syncedQs = qs; },
  selection: new Set(), store: Cart.store, isEnabled: () => true, onSelection: () => {},
  navigate: () => {}, setFocus: () => {}, select: () => {}, refresh: () => {}
});
const qDeepText = qEl.textContent;
const qHasCopyLink = qEl.querySelectorAll('button').some(b => b.textContent === 'Copy link');
const qShowInGraphBtn = qEl.querySelectorAll('button').find(b => b.textContent === 'Show in Graph');

// 3. Query -> Graph subset handoff & >250 bypass up to 300
const instaEval = Q.evaluateQuery(m, {type: 'instadeath', clauses: [{predicate: 'life-saving-works', op: 'eq', value: 'false'}]});
const subsetSmall = Q.buildGraphSubset(C, instaEval);
const fake350 = {matches: Array.from({length: 350}, (_, i) => ({qid: C + '#n' + i}))};
const subsetCapped = Q.buildGraphSubset(C, fake350);

const G = Cart.lib.layout.graph;
const gNodes = [];
const gEdges = [];
for (let i = 0; i < 320; i++) {
  gNodes.push({qid: C + '#n' + i, degree: 2, e: ent('n' + i, 'Node ' + i, 'item')});
  if (i > 0) gEdges.push({s: C + '#n' + (i - 1), t: C + '#n' + i});
}
const sub280 = {cluster: C, qids: gNodes.slice(0, 280).map(n => n.qid), label: 'Query (280 matches)'};
const subRes280 = G.applySubsetFilter(gNodes, gEdges, sub280, C);
const subWrongCluster = G.applySubsetFilter(gNodes, gEdges, sub280, 'other');
const guardBypass280 = G.applyLargeGraphGuard(subRes280.nodes, subRes280.edges, {subsetActive: true});
const guardOver300 = G.applyLargeGraphGuard(gNodes.slice(0, 310), gEdges.slice(0, 309), {subsetActive: true});

// Mount Graph with active Cart.state.graphSubset and test toolbar pill + Clear
Cart.state.graphSubset = {cluster: C, qids: [C + '#mat-iron', C + '#rust-monster'], label: 'Query (2 matches)'};
const gEl = new FakeEl('div');
const gView = Cart.shell.views().find(v => v.id === 'graph');
const gMounted = gView.mount(gEl, {
  cluster: C, info: {id: C, layer_kind: 'general', version: 7}, model: m, mode: 'general',
  selection: new Set(), store: Cart.store, isEnabled: () => true, onSelection: () => {},
  navigate: () => {}, setFocus: () => {}, select: () => {}, refresh: () => {}
});
const gSubsetPillBefore = gEl.querySelector('.gsubset-pill') ? gEl.querySelector('.gsubset-pill').textContent : '';
const gClearBtn = gEl.querySelector('.gsubset-btn');
if (gClearBtn) gClearBtn.click();
const gSubsetCleared = Cart.state.graphSubset === null;
const gSubsetHiddenAfter = gEl.querySelector('.gsubset') ? gEl.querySelector('.gsubset').hidden : false;
if (gMounted && gMounted.unmount) gMounted.unmount();

// 4. Quick-Jump filtering helper + target view resolution
const qjAll = Cart.shell.filterQuickJump(m, '');
const qjAlias = Cart.shell.filterQuickJump(m, 'sdsm');
const qjSlug = Cart.shell.filterQuickJump(m, 'mithril-coat');
const qjType = Cart.shell.filterQuickJump(m, 'instadeath');
const qjFuzzy = Cart.shell.filterQuickJump(m, 'rmon');
Cart.state.view = 'query';
const jtFromQuery = Cart.shell.jumpTargetView(false);
const jtShiftCompass = Cart.shell.jumpTargetView(true);
Cart.state.view = 'cards';
const jtFromCards = Cart.shell.jumpTargetView(false);

// 5. Model.inferredInverseFacts + Inspector & Cards rendering
const ironInferred = m.inferredInverseFacts(C + '#mat-iron');
const gnomeInferred = m.inferredInverseFacts(C + '#gnome');
const copperInferred = m.inferredInverseFacts(C + '#mat-copper');
const rustInferred = m.inferredInverseFacts(C + '#rust-monster');

const inspEl = new FakeEl('div');
const inspView = Cart.shell.views().find(v => v.id === 'inspector');
inspView.mount(inspEl, {
  cluster: C, info: {id: C, layer_kind: 'general', version: 7}, model: m, mode: 'general',
  focus: {obj: C + '#mat-copper', type: 'entity'},
  selection: new Set(), store: Cart.store, isEnabled: () => true, onSelection: () => {},
  navigate: () => {}, setFocus: () => {}, select: () => {}, refresh: () => {}
});
const inspText = inspEl.textContent;
const inspInferredVals = inspEl.querySelectorAll('.inferred-val').length;

const cardsEl = new FakeEl('div');
const cardsView = Cart.shell.views().find(v => v.id === 'cards');
cardsView.mount(cardsEl, {
  cluster: C, info: {id: C, layer_kind: 'general', version: 7}, model: m, mode: 'general',
  selection: new Set(), store: Cart.store, isEnabled: () => true, onSelection: () => {},
  navigate: () => {}, setFocus: () => {}, select: () => {}, refresh: () => {}
});
const cardsText = cardsEl.textContent;

console.log(JSON.stringify({
  examples: {
    count: examples.length,
    types: exTypes,
    distinctCount: exDistinctTypes.length,
    hasAbstract: exHasAbstract
  },
  hash: {
    encodedQs,
    decodedState,
    fullHash,
    parsedHash,
    shareUrlEndsWithFullHash: shareUrl.endsWith(fullHash),
    syncedQs,
    deepMatchedTwo: qDeepText.includes('Showing 2 of'),
    deepHasSliming: qDeepText.includes('Sliming'),
    deepHasPetrification: qDeepText.includes('Petrification'),
    hasCopyLink: qHasCopyLink,
    showInGraphEnabled: !!(qShowInGraphBtn && !qShowInGraphBtn.disabled)
  },
  subset: {
    smallQids: subsetSmall.qids,
    smallLabel: subsetSmall.label,
    cappedLen: subsetCapped.qids.length,
    cappedFlag: subsetCapped.capped,
    sub280Nodes: subRes280.nodes.length,
    sub280Edges: subRes280.edges.length,
    wrongClusterSubset: !!subWrongCluster.subset,
    guardBypass280: !!guardBypass280.guard,
    guardBypass280Count: guardBypass280.nodes.length,
    guardOver300Mode: guardOver300.guard && guardOver300.guard.mode,
    gSubsetPillBefore,
    gSubsetCleared,
    gSubsetHiddenAfter
  },
  quickJump: {
    allCount: qjAll.length,
    aliasTop: qjAlias[0] ? qjAlias[0].slug : null,
    aliasHasSnippet: !!(qjAlias[0] && qjAlias[0].snippet),
    slugTop: qjSlug[0] ? qjSlug[0].slug : null,
    typeCount: qjType.length,
    typeAllInsta: qjType.length === 3 && qjType.every(h => h.type === 'instadeath'),
    fuzzyTop: qjFuzzy[0] ? qjFuzzy[0].slug : null,
    jtFromQuery,
    jtShiftCompass,
    jtFromCards
  },
  inverses: {
    ironTargets: ironInferred.map(x => x.predicate + ':' + x.target.split('#')[1]),
    gnomeTargets: gnomeInferred.map(x => x.predicate + ':' + x.target.split('#')[1]),
    copperCount: copperInferred.length,
    rustCounteredBy: rustInferred.map(x => x.predicate + ':' + x.target.split('#')[1]),
    inspHasHeading: inspText.includes('Inferred inverses'),
    inspHasBadge: inspText.includes('(inverse)'),
    inspInferredVals,
    inspHasPlus8: inspText.includes('+8 more'),
    inspHasOpenQuery: inspText.includes('open in Query'),
    cardsHasHeading: cardsText.includes('Inferred inverses'),
    cardsHasBadge: cardsText.includes('(inverse)'),
    cardsHasPlus8: cardsText.includes('+8 more'),
    cardsHasOpenQuery: cardsText.includes('open in Query'),
    noBadText: !inspText.includes('undefined') && !inspText.includes('[object Object]') &&
               !cardsText.includes('undefined') && !cardsText.includes('[object Object]')
  }
}));
")

(fiveam:test ui-cycle5-query-quickjump-graph-and-inverses
  (if (not (ui-node))
      (fiveam:skip "node is not installed; Cycle 5 UI helpers not checked")
      (let* ((root (namestring (ui-source-root)))
             (res (parse-json (uiop:run-program (list "node" "-e" *ui-cycle5-harness* root)
                                                :output :string :error-output :string)))
             (ex (gethash "examples" res))
             (hs (gethash "hash" res))
             (sb (gethash "subset" res))
             (qj (gethash "quickJump" res))
             (iv (gethash "inverses" res)))
        ;; 1. Concrete & diverse Query examples
        (fiveam:is (= 4 (gethash "count" ex)))
        (fiveam:is (= 4 (gethash "distinctCount" ex)) "examples diversify across 4 distinct types: ~S" (gethash "types" ex))
        (fiveam:is (null (gethash "hasAbstract" ex)) "examples never pick abstract supertypes: ~S" (gethash "types" ex))
        ;; 2. Query URL hash encode/decode + shell router preservation
        (fiveam:is (search "type=instadeath" (gethash "encodedQs" hs)))
        (fiveam:is (search "w=life-saving-works:equals:false" (gethash "encodedQs" hs)))
        (fiveam:is (search "w=corpse-effect:absent" (gethash "encodedQs" hs)))
        (fiveam:is (search "hideStubs=1" (gethash "encodedQs" hs)))
        (let* ((dec (gethash "decodedState" hs))
               (clauses (coerce (gethash "clauses" dec) 'list))
               (ph (gethash "parsedHash" hs)))
          (fiveam:is (equal "instadeath" (gethash "type" dec)))
          (fiveam:is (equal "green slime" (gethash "search" dec)))
          (fiveam:is (equal "name:desc" (gethash "sort" dec)))
          (fiveam:is-true (gethash "excludeStubs" dec))
          (fiveam:is (= 3 (length clauses)))
          (fiveam:is (equal "life-saving-works" (gethash "predicate" (first clauses))))
          (fiveam:is (equal "eq" (gethash "op" (first clauses))))
          (fiveam:is (equal "false" (gethash "value" (first clauses))))
          (fiveam:is (equal "absent" (gethash "op" (second clauses))))
          (fiveam:is (equal "nh:src/monst.c" (gethash "value" (third clauses))) "colon in clause value survives roundtrip")
          (fiveam:is (equal "query" (gethash "view" ph)))
          (fiveam:is (equal "nh" (gethash "cluster" ph)))
          (fiveam:is (equal (gethash "encodedQs" hs) (gethash "query" ph))))
        (fiveam:is-true (gethash "shareUrlEndsWithFullHash" hs))
        (fiveam:is-true (gethash "deepMatchedTwo" hs))
        (fiveam:is-true (gethash "deepHasSliming" hs))
        (fiveam:is (null (gethash "deepHasPetrification" hs)))
        (fiveam:is-true (gethash "hasCopyLink" hs))
        (fiveam:is-true (gethash "showInGraphEnabled" hs))
        ;; 3. Query -> Graph subset handoff
        (fiveam:is (equal '("nh#drawbridge" "nh#sliming") (coerce (gethash "smallQids" sb) 'list)))
        (fiveam:is (equal "Query (2 matches)" (gethash "smallLabel" sb)))
        (fiveam:is (= 300 (gethash "cappedLen" sb)))
        (fiveam:is-true (gethash "cappedFlag" sb))
        (fiveam:is (= 280 (gethash "sub280Nodes" sb)))
        (fiveam:is (= 279 (gethash "sub280Edges" sb)))
        (fiveam:is (null (gethash "wrongClusterSubset" sb)))
        (fiveam:is (null (gethash "guardBypass280" sb)) "subset <= 300 bypasses >250 auto-focus cap")
        (fiveam:is (= 280 (gethash "guardBypass280Count" sb)))
        (fiveam:is (equal "backbone" (gethash "guardOver300Mode" sb)))
        (fiveam:is (search "Query subset: 2 nodes" (gethash "gSubsetPillBefore" sb)))
        (fiveam:is-true (gethash "gSubsetCleared" sb))
        (fiveam:is-true (gethash "gSubsetHiddenAfter" sb))
        ;; 4. Quick-Jump fuzzy filter & target view
        (fiveam:is (= 25 (gethash "allCount" qj)) "caps results at 25")
        (fiveam:is (equal "dsm-silver" (gethash "aliasTop" qj)))
        (fiveam:is-true (gethash "aliasHasSnippet" qj))
        (fiveam:is (equal "mithril-coat" (gethash "slugTop" qj)))
        (fiveam:is-true (gethash "typeAllInsta" qj))
        (fiveam:is (equal "rust-monster" (gethash "fuzzyTop" qj)))
        (fiveam:is (equal "inspector" (gethash "jtFromQuery" qj)))
        (fiveam:is (equal "compass" (gethash "jtShiftCompass" qj)))
        (fiveam:is (equal "cards" (gethash "jtFromCards" qj)))
        ;; 5. Model.inferredInverseFacts + Inspector & Cards display
        (fiveam:is (equal '("eaten-by:rust-monster") (coerce (gethash "ironTargets" iv) 'list))
                   "deduplicates explicit xorn and excludes retracted, absent, literal facts")
        (fiveam:is (equal '("allied-with:dwarf") (coerce (gethash "gnomeTargets" iv) 'list))
                   "bidirectional predicate infers symmetric link")
        (fiveam:is (= 20 (gethash "copperCount" iv)))
        (fiveam:is (equal '("countered-by:elbereth" "countered-by:price-id")
                          (coerce (gethash "rustCounteredBy" iv) 'list)))
        (fiveam:is-true (gethash "inspHasHeading" iv))
        (fiveam:is-true (gethash "inspHasBadge" iv))
        (fiveam:is (= 12 (gethash "inspInferredVals" iv)) "caps displayed inferred inverses to 12")
        (fiveam:is-true (gethash "inspHasPlus8" iv))
        (fiveam:is-true (gethash "inspHasOpenQuery" iv))
        (fiveam:is-true (gethash "cardsHasHeading" iv))
        (fiveam:is-true (gethash "cardsHasBadge" iv))
        (fiveam:is-true (gethash "cardsHasPlus8" iv))
        (fiveam:is-true (gethash "cardsHasOpenQuery" iv))
        (fiveam:is-true (gethash "noBadText" iv)))))

(defparameter *ui-cycle6-harness* "
const fs = require('fs'), vm = require('vm');
const [dir] = process.argv.slice(1);

class FakeNode {
  constructor() { this.childNodes = []; this.parentNode = null; }
  get firstChild() { return this.childNodes[0] || null; }
  appendChild(c) { c.parentNode = this; this.childNodes.push(c); return c; }
  removeChild(c) { const i = this.childNodes.indexOf(c); if (i >= 0) { this.childNodes.splice(i, 1); c.parentNode = null; } return c; }
  get textContent() { return this.childNodes.map(c => c.textContent).join(''); }
}
class FakeText extends FakeNode {
  constructor(s) { super(); this._t = String(s); }
  get textContent() { return this._t; }
}
class FakeEl extends FakeNode {
  constructor(tag) {
    super();
    this.tagName = String(tag).toUpperCase();
    this.attrs = {};
    this.style = {};
    this.dataset = {};
    this.value = '';
    this.checked = false;
    this.disabled = false;
    this.hidden = false;
    this._listeners = {};
    this.classList = {
      add: (...cs) => { const set = new Set((this.attrs['class'] || '').split(/\\s+/).filter(Boolean)); cs.forEach(c => set.add(c)); this.attrs['class'] = Array.from(set).join(' '); },
      remove: (...cs) => { const set = new Set((this.attrs['class'] || '').split(/\\s+/).filter(Boolean)); cs.forEach(c => set.delete(c)); this.attrs['class'] = Array.from(set).join(' '); },
      toggle: (c, on) => { const has = this.classList.contains(c); const next = on === undefined ? !has : !!on; if (next) this.classList.add(c); else this.classList.remove(c); return next; },
      contains: c => (this.attrs['class'] || '').split(/\\s+/).includes(c)
    };
  }
  setAttribute(k, v) { this.attrs[k] = String(v); }
  getAttribute(k) { return k in this.attrs ? this.attrs[k] : null; }
  removeAttribute(k) { delete this.attrs[k]; }
  addEventListener(ev, fn) { (this._listeners[ev] = this._listeners[ev] || []).push(fn); }
  removeEventListener() {}
  fire(ev) { (this._listeners[ev] || []).forEach(fn => fn({currentTarget: this, target: this, preventDefault: () => {}, stopPropagation: () => {}})); }
  click() { this.fire('click'); }
  getBoundingClientRect() { return {width: 800, height: 600, left: 0, top: 0}; }
  focus() {}
  scrollIntoView() {}
  contains(node) { let cur = node; while (cur) { if (cur === this) return true; cur = cur.parentNode; } return false; }
  get className() { return this.attrs['class'] || ''; }
  set className(v) { this.attrs['class'] = String(v); }
  walk(fn) { fn(this); this.childNodes.forEach(c => { if (c.walk) c.walk(fn); }); }
  findAll(pred) { const out = []; this.walk(el => { if (pred(el)) out.push(el); }); return out; }
  querySelectorAll(sel) {
    if (sel.startsWith('.')) { const cls = sel.slice(1); return this.findAll(el => el.classList.contains(cls)); }
    return this.findAll(el => el.tagName === sel.toUpperCase());
  }
  querySelector(sel) { return this.querySelectorAll(sel)[0] || null; }
}
globalThis.Node = FakeNode;
globalThis.document = {
  createElement: tag => new FakeEl(tag),
  createElementNS: (_ns, tag) => new FakeEl(tag),
  createTextNode: s => new FakeText(s),
  addEventListener: () => {},
  removeEventListener: () => {},
  body: new FakeEl('body'),
  documentElement: new FakeEl('html'),
  contains: () => true
};
globalThis.window = globalThis;
globalThis.location = {hash: '', origin: 'http://localhost:7070', pathname: '/ui', search: ''};
globalThis.history = {
  pushState: (_s, _t, u) => { globalThis.location.hash = u; },
  replaceState: (_s, _t, u) => { globalThis.location.hash = u; }
};
globalThis.requestAnimationFrame = () => {};
globalThis.cancelAnimationFrame = () => {};

for (const f of [
  'core/00-dom.js', 'core/10-api.js', 'core/20-store.js', 'core/30-present.js', 'core/40-cmd.js', 'core/50-shell.js',
  'lib/layout/attrs.js', 'lib/forms/schema-slots.js', 'lib/forms/widgets.js',
  'views/matrix/view.js'
]) {
  vm.runInThisContext(';(function(){' + fs.readFileSync(dir + f, 'utf8') + '\\n})();', {filename: f});
}

// 1. attrs.js wide cell detection
const C = 'nh';
let fid = 0;
const ent = (slug, name, type, extra) => Object.assign({
  qid: C + '#' + slug, slug, canonical_name: name, meta_kind: 'concept', type, is_stub: false
}, extra || {});
const fact = (s, p, o) => ({
  id: 'f' + (++fid), subject: C + '#' + s, predicate: p, status: 'active',
  source_ref: 'nethack-5.0.0:include/objclass.h',
  object: o === null ? {absent: true} : (typeof o === 'string' && o.startsWith('#') ? {entity: C + o} : {literal: o})
});

const attrModel = new Cart.store.Model({
  cluster: {id: C, version: 1},
  records: {
    entity: [ent('mat-flesh', 'Flesh', 'material')],
    fact: [
      fact('mat-flesh', 'source-symbol', 'objclass.h:material:mat-flesh'),
      fact('mat-flesh', 'ac-base', 12),
      fact('mat-flesh', 'short-code', '12'),
      fact('mat-flesh', 'long-note', 'a plain text scalar over thirty chars'),
      fact('mat-flesh', 'corpse-effect', null)
    ]
  }
}, {layer_kind: 'general'});

const attrClassified = Cart.attrs.classify(Cart.attrs.literalFactsOf(attrModel, C + '#mat-flesh'));
const attrEl = Cart.attrs.render(attrClassified, {m: attrModel});
const cellByPred = pred => attrEl.findAll(el => el.classList.contains('attr-cell') && el.getAttribute('data-pred') === pred)[0] || null;

// 2. Synthetic >120-entity model for Matrix Type selector & large-cluster guard
const bigEnts = [];
const bigFacts = [];
for (let i = 0; i < 8; i++) {
  bigEnts.push(ent('branch-' + String(i).padStart(2, '0'), 'Branch ' + i, 'dungeon-branch'));
  bigFacts.push(fact('branch-' + String(i).padStart(2, '0'), 'depth-min', i + 1));
  if (i > 0) bigFacts.push(fact('branch-' + String(i).padStart(2, '0'), 'supertype', '#branch-' + String(i - 1).padStart(2, '0')));
}
for (let i = 0; i < 12; i++) {
  bigEnts.push(ent('role-' + String(i).padStart(2, '0'), 'Role ' + i, 'role'));
  bigFacts.push(fact('role-' + String(i).padStart(2, '0'), 'alignment', i % 2 === 0 ? 'lawful' : 'neutral'));
  bigFacts.push(fact('role-' + String(i).padStart(2, '0'), 'quest-branch', '#branch-' + String(i % 8).padStart(2, '0')));
}
for (let i = 0; i < 130; i++) {
  bigEnts.push(ent('mon-' + String(i).padStart(3, '0'), 'Monster ' + i, 'monster'));
  if (i % 3 === 0) bigFacts.push(fact('mon-' + String(i).padStart(3, '0'), 'corpse-effect', 'none'));
  bigFacts.push(fact('mon-' + String(i).padStart(3, '0'), 'spawns-in', '#branch-' + String(i % 8).padStart(2, '0')));
  if (i > 0) bigFacts.push(fact('mon-' + String(i).padStart(3, '0'), 'hunts', '#mon-' + String(i - 1).padStart(3, '0')));
}
for (let i = 0; i < 5; i++) {
  bigEnts.push(ent('stub-' + i, 'Stub ' + i, 'monster', {is_stub: true}));
}
const bigSchema = [
  {type: 'dungeon-branch', meta_kind: 'concept', expected_predicates: ['depth-min']},
  {type: 'role', meta_kind: 'concept', expected_predicates: ['alignment']},
  {type: 'monster', meta_kind: 'concept', expected_predicates: ['corpse-effect']}
];
const bigModel = new Cart.store.Model({
  cluster: {id: C, version: 5},
  records: {entity: bigEnts, fact: bigFacts, 'schema-card': bigSchema}
}, {layer_kind: 'general'});

const M = Cart.matrixView;
const tc = M.typeCounts(bigModel);
const gDefault = M.applyLargeMatrixGuard(Array.from({length: 150}, (_, i) => i), {});
const gFiltered = M.applyLargeMatrixGuard(Array.from({length: 150}, (_, i) => i), {typeFilter: 'monster'});
const gSmall = M.applyLargeMatrixGuard(Array.from({length: 120}, (_, i) => i), {});

// Mount Matrix view on bigModel
const matrixEl = new FakeEl('div');
const matrixView = Cart.shell.views().find(v => v.id === 'matrix');
const selSet = new Set();
const mounted = matrixView.mount(matrixEl, {
  cluster: C, info: {id: C, layer_kind: 'general', version: 5}, model: bigModel, mode: 'general',
  selection: selSet, store: Cart.store, isEnabled: () => true, onSelection: () => {},
  navigate: () => {}, setFocus: () => {}, select: (q, on) => { if (on) selSet.add(q); else selSet.delete(q); }, refresh: () => {}
});

const getTypeSelect = () => matrixEl.findAll(el => el.tagName === 'SELECT' && el.getAttribute('aria-label') === 'Type')[0] || null;
const getBodyRows = () => {
  const tbody = matrixEl.querySelector('tbody');
  return tbody ? tbody.querySelectorAll('tr') : [];
};
const typeSelInit = getTypeSelect();
const typeOptsInit = typeSelInit ? typeSelInit.querySelectorAll('option').map(o => o.textContent) : [];
const initRowCount = getBodyRows().length;
const initGuardBanner = matrixEl.querySelector('.xguard') ? matrixEl.querySelector('.xguard').textContent : '';
const initShowAllBtn = matrixEl.querySelector('.xguard-btn');
const initShowAllLabel = initShowAllBtn ? initShowAllBtn.textContent : '';

// Filter by Type = 'role'
typeSelInit.value = 'role';
typeSelInit.fire('change');
const roleRowCount = getBodyRows().length;
const roleHasGuard = !!matrixEl.querySelector('.xguard');

// Reset Type = '' and click Show all 150
typeSelInit.value = '';
typeSelInit.fire('change');
const backToGuardCount = getBodyRows().length;
const showAllBtn2 = matrixEl.querySelector('.xguard-btn');
if (showAllBtn2) showAllBtn2.click();
const expandedRowCount = getBodyRows().length;

// Filter by search 'branch-00'
const searchInput = matrixEl.findAll(el => el.tagName === 'INPUT' && el.getAttribute('aria-label') === 'Filter entities')[0];
searchInput.value = 'branch-00';
searchInput.fire('change');
const searchRowCount = getBodyRows().length;
searchInput.value = '';
searchInput.fire('change');

// Switch to Adjacency mode
const adjTab = matrixEl.querySelectorAll('.xmode').find(b => b.textContent === 'Adjacency');
adjTab.click();
const adjTypeSel = getTypeSelect();
const adjTypeOpts = adjTypeSel ? adjTypeSel.querySelectorAll('option').map(o => o.textContent) : [];
const adjInitCols = matrixEl.querySelectorAll('.xvert').length;
const adjInitGuard = matrixEl.querySelector('.xguard') ? matrixEl.querySelector('.xguard').textContent : '';

// Filter Adjacency by Type = 'dungeon-branch'
adjTypeSel.value = 'dungeon-branch';
adjTypeSel.fire('change');
const adjBranchCols = matrixEl.querySelectorAll('.xvert').length;
const adjBranchHasGuard = !!matrixEl.querySelector('.xguard');

// Reset Adjacency Type = '' and click Show all
adjTypeSel.value = '';
adjTypeSel.fire('change');
const adjShowAllBtn = matrixEl.querySelector('.xguard-btn');
if (adjShowAllBtn) adjShowAllBtn.click();
const adjExpandedCols = matrixEl.querySelectorAll('.xvert').length;

if (mounted && mounted.unmount) mounted.unmount();

// Small cluster sanity check (20 entities -> no guard)
const smallModel = new Cart.store.Model({
  cluster: {id: 'sm', version: 1},
  records: {entity: bigEnts.slice(0, 20), fact: bigFacts.filter(f => !f.subject.includes('#mon-')), 'schema-card': bigSchema}
}, {layer_kind: 'general'});
const smallEl = new FakeEl('div');
const smallMounted = matrixView.mount(smallEl, {
  cluster: 'sm', info: {id: 'sm', layer_kind: 'general', version: 1}, model: smallModel, mode: 'general',
  selection: new Set(), store: Cart.store, isEnabled: () => true, onSelection: () => {},
  navigate: () => {}, setFocus: () => {}, select: () => {}, refresh: () => {}
});
// Ensure completeness mode for small check
const compTab = smallEl.querySelectorAll('.xmode').find(b => b.textContent === 'Facet completeness');
if (compTab) compTab.click();
const smallTbody = smallEl.querySelector('tbody');
const smallRows = smallTbody ? smallTbody.querySelectorAll('tr').length : 0;
const smallHasGuard = !!smallEl.querySelector('.xguard');
if (smallMounted && smallMounted.unmount) smallMounted.unmount();

console.log(JSON.stringify({
  attrs: {
    wideSourceSymbolFn: Cart.attrs.isWideScalar('objclass.h:material:mat-flesh'),
    wideShortNumFn: Cart.attrs.isWideScalar('12'),
    wideLongPlainFn: Cart.attrs.isWideScalar('a plain text scalar over thirty chars'),
    cellSourceSymbolWide: !!(cellByPred('source-symbol') && cellByPred('source-symbol').classList.contains('is-wide')),
    cellAcBaseWide: !!(cellByPred('ac-base') && cellByPred('ac-base').classList.contains('is-wide')),
    cellShortCodeWide: !!(cellByPred('short-code') && cellByPred('short-code').classList.contains('is-wide')),
    cellLongNoteWide: !!(cellByPred('long-note') && cellByPred('long-note').classList.contains('is-wide')),
    cellAbsentWide: !!(cellByPred('corpse-effect') && cellByPred('corpse-effect').classList.contains('is-wide')),
    cellAbsentClass: !!(cellByPred('corpse-effect') && cellByPred('corpse-effect').classList.contains('is-absent'))
  },
  matrix: {
    typeCountsTotal: tc.total,
    typeCountsList: tc.types,
    guardDefaultGuarded: gDefault.guarded,
    guardDefaultShown: gDefault.shown,
    guardFilteredGuarded: gFiltered.guarded,
    guardSmallGuarded: gSmall.guarded,
    typeOptsInit,
    initRowCount,
    initGuardBanner,
    initShowAllLabel,
    roleRowCount,
    roleHasGuard,
    backToGuardCount,
    expandedRowCount,
    searchRowCount,
    adjTypeOpts,
    adjInitCols,
    adjInitGuard,
    adjBranchCols,
    adjBranchHasGuard,
    adjExpandedCols,
    smallRows,
    smallHasGuard
  }
}));
")

(fiveam:test ui-cycle6-attrs-wide-and-matrix-scale
  (let ((attrs-css (uiop:read-file-string (merge-pathnames "lib/layout/attrs.css" (ui-source-root)) :external-format :utf-8)))
    (fiveam:is-true (ppcre:scan "\\.attr-cell\\.is-wide\\{[^}]*grid-column:\\s*span\\s+2" attrs-css)
                    ".attr-cell.is-wide must span 2 grid columns")
    (fiveam:is-true (ppcre:scan "@media\\s*\\(max-width:\\s*540px\\)\\s*\\{\\s*\\.attr-cell\\.is-wide\\{[^}]*grid-column:\\s*auto" attrs-css)
                    ".attr-cell.is-wide must collapse to auto under 540px"))
  (if (not (ui-node))
      (fiveam:skip "node is not installed; Cycle 6 UI helpers not checked")
      (let* ((root (namestring (ui-source-root)))
             (res (parse-json (uiop:run-program (list "node" "-e" *ui-cycle6-harness* root)
                                                :output :string :error-output :string)))
             (at (gethash "attrs" res))
             (mx (gethash "matrix" res)))
        ;; 1. attrs.js .is-wide
        (fiveam:is-true (gethash "wideSourceSymbolFn" at))
        (fiveam:is (null (gethash "wideShortNumFn" at)))
        (fiveam:is-true (gethash "wideLongPlainFn" at))
        (fiveam:is-true (gethash "cellSourceSymbolWide" at) "long monospace identifier gets .is-wide")
        (fiveam:is (null (gethash "cellAcBaseWide" at)) "numeric scalar 12 does not get .is-wide")
        (fiveam:is (null (gethash "cellShortCodeWide" at)) "short scalar '12' does not get .is-wide")
        (fiveam:is-true (gethash "cellLongNoteWide" at) "plain string >30 chars gets .is-wide")
        (fiveam:is (null (gethash "cellAbsentWide" at)) "verified-none chip does not get .is-wide")
        (fiveam:is-true (gethash "cellAbsentClass" at))
        ;; 2. Matrix Type selector & large-cluster guard
        (fiveam:is (= 150 (gethash "typeCountsTotal" mx)) "stubs excluded from typeCounts total")
        (fiveam:is-true (gethash "guardDefaultGuarded" mx))
        (fiveam:is (= 80 (gethash "guardDefaultShown" mx)))
        (fiveam:is (null (gethash "guardFilteredGuarded" mx)))
        (fiveam:is (null (gethash "guardSmallGuarded" mx)))
        (fiveam:is (equal '("All types" "dungeon-branch (8)" "role (12)" "monster (130)")
                          (coerce (gethash "typeOptsInit" mx) 'list)))
        (fiveam:is (= 80 (gethash "initRowCount" mx)) "large-cluster guard defaults to 80 rows")
        (fiveam:is (search "Showing 80 of 150 entities" (gethash "initGuardBanner" mx)))
        (fiveam:is (equal "Show all 150" (gethash "initShowAllLabel" mx)))
        (fiveam:is (= 12 (gethash "roleRowCount" mx)) "Type filter shows all 12 roles")
        (fiveam:is (null (gethash "roleHasGuard" mx)) "Type filter clears large-matrix guard")
        (fiveam:is (= 80 (gethash "backToGuardCount" mx)) "clearing Type filter restores 80-row guard")
        (fiveam:is (= 150 (gethash "expandedRowCount" mx)) "clicking Show all 150 renders all 150 rows")
        (fiveam:is (= 1 (gethash "searchRowCount" mx)) "search filter narrows rows cleanly")
        ;; Adjacency mode Type selector & column cap
        (fiveam:is (equal '("All types" "dungeon-branch (8)" "role (12)" "monster (130)")
                          (coerce (gethash "adjTypeOpts" mx) 'list)))
        (fiveam:is (= 40 (gethash "adjInitCols" mx)) "Adjacency caps columns cleanly on >120 unfiltered entities")
        (fiveam:is (search "Showing 40 of 150 linked entities" (gethash "adjInitGuard" mx)))
        (fiveam:is (= 8 (gethash "adjBranchCols" mx)) "Adjacency Type filter shows all 8 dungeon-branch columns")
        (fiveam:is (null (gethash "adjBranchHasGuard" mx)))
        (fiveam:is (= 150 (gethash "adjExpandedCols" mx)) "clicking Show all in Adjacency expands columns")
        ;; Small cluster unchanged
        (fiveam:is (= 20 (gethash "smallRows" mx)))
        (fiveam:is (null (gethash "smallHasGuard" mx))))))

(defparameter *ui-cycle7-manifests-harness* "
const fs = require('fs'), vm = require('vm');
const [dir] = process.argv.slice(1);

class FakeNode {
  constructor() { this.childNodes = []; this.parentNode = null; }
  get firstChild() { return this.childNodes[0] || null; }
  appendChild(c) { c.parentNode = this; this.childNodes.push(c); return c; }
  removeChild(c) { const i = this.childNodes.indexOf(c); if (i >= 0) { this.childNodes.splice(i, 1); c.parentNode = null; } return c; }
  get textContent() { return this.childNodes.map(c => c.textContent).join(''); }
}
class FakeText extends FakeNode {
  constructor(s) { super(); this._t = String(s); }
  get textContent() { return this._t; }
}
class FakeEl extends FakeNode {
  constructor(tag) {
    super();
    this.tagName = String(tag).toUpperCase();
    this.attrs = {};
    this.style = {};
    this.dataset = {};
    this.value = '';
    this.checked = false;
    this.disabled = false;
    this.hidden = false;
    this.open = false;
    this._listeners = {};
    this.classList = {
      add: (...cs) => { const set = new Set((this.attrs['class'] || '').split(/\\s+/).filter(Boolean)); cs.forEach(c => set.add(c)); this.attrs['class'] = Array.from(set).join(' '); },
      remove: (...cs) => { const set = new Set((this.attrs['class'] || '').split(/\\s+/).filter(Boolean)); cs.forEach(c => set.delete(c)); this.attrs['class'] = Array.from(set).join(' '); },
      toggle: (c, on) => { const has = this.classList.contains(c); const next = on === undefined ? !has : !!on; if (next) this.classList.add(c); else this.classList.remove(c); return next; },
      contains: c => (this.attrs['class'] || '').split(/\\s+/).includes(c)
    };
  }
  setAttribute(k, v) { this.attrs[k] = String(v); if (k === 'open') this.open = true; }
  getAttribute(k) { return k in this.attrs ? this.attrs[k] : null; }
  removeAttribute(k) { delete this.attrs[k]; if (k === 'open') this.open = false; }
  addEventListener(ev, fn) { (this._listeners[ev] = this._listeners[ev] || []).push(fn); }
  removeEventListener() {}
  fire(ev) { (this._listeners[ev] || []).forEach(fn => fn({currentTarget: this, target: this, preventDefault: () => {}, stopPropagation: () => {}})); }
  click() { this.fire('click'); }
  getBoundingClientRect() { return {width: 800, height: 600, left: 0, top: 0}; }
  focus() {}
  scrollIntoView() {}
  get className() { return this.attrs['class'] || ''; }
  set className(v) { this.attrs['class'] = String(v); }
  walk(fn) { fn(this); this.childNodes.forEach(c => { if (c.walk) c.walk(fn); }); }
  findAll(pred) { const out = []; this.walk(el => { if (pred(el)) out.push(el); }); return out; }
  querySelectorAll(sel) {
    if (sel.startsWith('.')) { const cls = sel.slice(1); return this.findAll(el => el.classList.contains(cls)); }
    return this.findAll(el => el.tagName === sel.toUpperCase());
  }
  querySelector(sel) { return this.querySelectorAll(sel)[0] || null; }
}
globalThis.Node = FakeNode;
globalThis.document = {
  createElement: tag => new FakeEl(tag),
  createElementNS: (_ns, tag) => new FakeEl(tag),
  createTextNode: s => new FakeText(s),
  addEventListener: () => {},
  removeEventListener: () => {},
  body: new FakeEl('body'),
  documentElement: new FakeEl('html')
};
globalThis.window = globalThis;
const registeredViews = {};
globalThis.Cart = {
  registerView: spec => { registeredViews[spec.id] = spec; },
  state: {model: null, clusters: []},
  shell: {focusKey: () => null, resolveFocus: () => null, isEnabled: () => true},
  render: {findings: () => new FakeEl('div')}
};
for (const f of ['core/00-dom.js', 'core/10-api.js', 'core/20-store.js', 'core/30-present.js', 'views/gaps/view.js']) {
  vm.runInThisContext(';(function(){' + fs.readFileSync(dir + f, 'utf8') + '\\n})();', {filename: f});
}

(async () => {
  const G = Cart.gapsView;
  const emptyModel = new Cart.store.Model({cluster: {id: 'empty', version: 1}, records: {entity: [], fact: [], 'source-anchor': []}}, {layer_kind: 'source-catalog'});
  const emptyManifests = G.manifestCoverage(emptyModel);

  // Multi-manifest model exercising prefix parsing, source_path fallback, (other), pct, and tie-breaking sort
  const anchors = [
    // objects.h: 4 total, 2 cataloged, 1 out-of-scope, 1 uncataloged -> 75%
    {id: 'a1', anchor_key: 'objects.h:DAGGER', kind: 'symbol', locator: 'include/objects.h:10', coverage_status: 'cataloged'},
    {id: 'a2', anchor_key: 'objects.h:LONG_SWORD', kind: 'symbol', locator: 'include/objects.h:12', coverage_status: 'cataloged'},
    {id: 'a3', anchor_key: 'objects.h:DEBUG_OBJ', kind: 'symbol', locator: 'include/objects.h:99', coverage_status: 'out-of-scope'},
    {id: 'a4', anchor_key: 'objects.h:AXE', kind: 'symbol', locator: 'include/objects.h:20', title: 'Battle axe', coverage_status: 'uncataloged'},
    // src: 5 total, 2 cataloged, 0 out-of-scope, 3 uncataloged -> 40%
    {id: 'a5', anchor_key: 'src:eat.c', kind: 'module', locator: 'src/eat.c', coverage_status: 'cataloged'},
    {id: 'a6', anchor_key: 'src:do_wear.c', kind: 'module', locator: 'src/do_wear.c', coverage_status: 'cataloged'},
    {id: 'a7', anchor_key: 'src:monmove.c', kind: 'module', locator: 'src/monmove.c', title: 'Monster movement', coverage_status: 'uncataloged'},
    {id: 'a8', anchor_key: 'src:mhitu.c', kind: 'module', locator: 'src/mhitu.c', title: 'Monster attacks', coverage_status: 'uncataloged'},
    {id: 'a9', anchor_key: 'src:uhitm.c', kind: 'module', locator: 'src/uhitm.c', title: 'Hero attacks', coverage_status: 'uncataloged'},
    // dat: 3 total, 2 cataloged, 1 out-of-scope, 0 uncataloged -> 100%
    {id: 'a10', anchor_key: 'dat:castle.lua', kind: 'level', locator: 'dat/castle.lua', coverage_status: 'cataloged'},
    {id: 'a11', anchor_key: 'dat:medusa.lua', kind: 'level', locator: 'dat/medusa.lua', coverage_status: 'cataloged'},
    {id: 'a12', anchor_key: 'dat:test.lua', kind: 'level', locator: 'dat/test.lua', coverage_status: 'out-of-scope'},
    // monflag.h: 3 total, 3 cataloged, 0 out-of-scope, 0 uncataloged -> 100% (ties dat on uncat=0 & total=3, sorts after dat)
    {id: 'a13', anchor_key: 'monflag.h:M3_COVETOUS', kind: 'flag', locator: 'include/monflag.h:1', coverage_status: 'cataloged'},
    {id: 'a14', anchor_key: 'monflag.h:M3_WANTSAMUL', kind: 'flag', locator: 'include/monflag.h:2', coverage_status: 'cataloged'},
    {id: 'a15', anchor_key: 'monflag.h:M3_INFRAVISIBLE', kind: 'flag', locator: 'include/monflag.h:3', coverage_status: 'cataloged'},
    // Multi-colon key -> takes substring before first ':'
    {id: 'a16', anchor_key: 'objclass.h:material:IRON', kind: 'symbol', locator: 'include/objclass.h:5', coverage_status: 'cataloged'},
    // No colon -> falls back to source_path
    {id: 'a17', anchor_key: 'STANDALONE_CFG', source_path: 'include/config.h', kind: 'symbol', coverage_status: 'cataloged'},
    // No colon & no source_path -> falls back to (other)
    {id: 'a18', anchor_key: 'ORPHAN_SYM', kind: 'symbol', coverage_status: 'uncataloged'}
  ];
  const m = new Cart.store.Model({cluster: {id: 'nh5', version: 1}, records: {entity: [], fact: [], 'source-anchor': anchors}}, {layer_kind: 'source-catalog'});
  Cart.state.model = m;

  const rows = G.manifestCoverage(m);

  // Mount full Gaps & Gate view to verify manifest breakdown renders inside Gaps & Gate
  const viewEl = new FakeEl('div');
  registeredViews.gaps.mount(viewEl, {
    cluster: 'nh5',
    info: {id: 'nh5', layer_kind: 'source-catalog', gate_status: 'draft', version: 1},
    model: m, mode: 'catalog', selection: new Set(),
    api: {tool: () => Promise.resolve({findings: [], counts: {}, gate_status: 'draft', counters: {}, stubs: [], total: 0})},
    store: Cart.store, isEnabled: () => true, onSelection: () => {},
    navigate: () => {}, setFocus: () => {}, select: () => {}, refresh: () => {}
  });
  await new Promise(r => setImmediate(r));
  await new Promise(r => setImmediate(r));

  const badgeText = viewEl.querySelector('.sc-mcount') ? viewEl.querySelector('.sc-mcount').textContent : '';
  const manifestDetails = viewEl.querySelector('.sc-manifests');
  const manifestTable = viewEl.querySelector('.sc-mtable');
  const headerTexts = manifestTable ? manifestTable.querySelector('thead').querySelectorAll('th').map(th => th.textContent) : [];
  const renderedOrder = manifestTable ? manifestTable.querySelector('tbody').querySelectorAll('tr').map(tr => tr.getAttribute('data-manifest')) : [];
  const clickableManifests = viewEl.querySelectorAll('.sc-mbtn').map(b => b.getAttribute('data-manifest'));
  const nonClickableManifests = viewEl.querySelectorAll('.sc-mname').map(s => s.textContent);

  const uncatDetails = viewEl.querySelector('.sc-uncat');
  const getUncatKeys = () => viewEl.querySelectorAll('.sc-uitem').map(li => li.querySelector('.pres-anchor') ? li.querySelector('.pres-anchor').textContent : li.textContent);
  const getUncatCount = () => viewEl.querySelector('.sc-ucount') ? viewEl.querySelector('.sc-ucount').textContent : '';
  const initUncatOpen = !!(uncatDetails && uncatDetails.getAttribute('open') !== null);
  const initUncatCount = getUncatCount();
  const initUncatKeys = getUncatKeys();

  // Click 'src' manifest button -> opens uncataloged details and filters to 3 src:* anchors
  const srcBtn = viewEl.querySelectorAll('.sc-mbtn').find(b => b.getAttribute('data-manifest') === 'src');
  srcBtn.click();
  const afterSrcOpen = !!(uncatDetails && uncatDetails.getAttribute('open') !== null);
  const afterSrcCount = getUncatCount();
  const afterSrcKeys = getUncatKeys();
  const afterSrcChip = viewEl.querySelector('.sc-mchip') ? viewEl.querySelector('.sc-mchip').textContent : '';
  const srcBtnActive = srcBtn.classList.contains('is-active') && srcBtn.getAttribute('aria-pressed') === 'true';

  // Switch filter to 'objects.h'
  const objBtn = viewEl.querySelectorAll('.sc-mbtn').find(b => b.getAttribute('data-manifest') === 'objects.h');
  objBtn.click();
  const afterObjCount = getUncatCount();
  const afterObjKeys = getUncatKeys();
  const afterObjChip = viewEl.querySelector('.sc-mchip') ? viewEl.querySelector('.sc-mchip').textContent : '';
  const srcBtnInactiveAfterSwitch = !srcBtn.classList.contains('is-active');
  const objBtnActive = objBtn.classList.contains('is-active');

  // Click active-filter clear chip button
  const clearChipBtn = viewEl.querySelector('.sc-mchip-clear');
  if (clearChipBtn) clearChipBtn.click();
  const afterClearChip = !!viewEl.querySelector('.sc-mchip');
  const afterClearCount = getUncatCount();
  const afterClearKeys = getUncatKeys();

  // Click 'objects.h' twice to verify toggle-off behavior
  objBtn.click();
  objBtn.click();
  const afterToggleKeys = getUncatKeys();
  const afterToggleChip = !!viewEl.querySelector('.sc-mchip');

  // > 8 manifests (10 manifests) ALL 100% -> collapsed <details> with summary 'Manifest breakdown (10 manifests)'
  const tenAllCompleteAnchors = [];
  for (let i = 1; i <= 10; i++) {
    tenAllCompleteAnchors.push({id: 'c' + i, anchor_key: 'm' + String(i).padStart(2, '0') + '.h:SYM', kind: 'symbol', coverage_status: 'cataloged'});
  }
  const m10Complete = new Cart.store.Model({cluster: {id: 'ten100', version: 1}, records: {entity: [], fact: [], 'source-anchor': tenAllCompleteAnchors}}, {layer_kind: 'source-catalog'});
  const sc10Complete = G.renderScorecard(m10Complete, []);
  const det10Complete = sc10Complete.querySelector('.sc-manifests');
  const det10CompleteOpen = !!(det10Complete && det10Complete.getAttribute('open') !== null);
  const det10CompleteSummary = det10Complete && det10Complete.querySelector('summary') ? det10Complete.querySelector('summary').textContent : '';
  const det10CompleteRows = det10Complete ? det10Complete.querySelector('tbody').querySelectorAll('tr').length : 0;

  // > 8 manifests (10 manifests) with 1 incomplete -> OPEN <details> by default, incomplete manifest sorted first
  const tenWithGapAnchors = tenAllCompleteAnchors.slice();
  tenWithGapAnchors[7] = {id: 'c8', anchor_key: 'm08.h:SYM', kind: 'symbol', coverage_status: 'uncataloged'};
  const m10Gap = new Cart.store.Model({cluster: {id: 'tengap', version: 1}, records: {entity: [], fact: [], 'source-anchor': tenWithGapAnchors}}, {layer_kind: 'source-catalog'});
  const sc10Gap = G.renderScorecard(m10Gap, []);
  const det10Gap = sc10Gap.querySelector('.sc-manifests');
  const det10GapOpen = !!(det10Gap && det10Gap.getAttribute('open') !== null);
  const det10GapFirstManifest = det10Gap ? det10Gap.querySelector('tbody').querySelectorAll('tr')[0].getAttribute('data-manifest') : null;

  console.log(JSON.stringify({
    sameExport: Cart.gaps.manifestCoverage === Cart.gapsView.manifestCoverage,
    emptyLen: emptyManifests.length,
    rows,
    badgeText,
    manifestDetailsOpen: !!(manifestDetails && manifestDetails.getAttribute('open') !== null),
    headerTexts,
    renderedOrder,
    clickableManifests,
    nonClickableManifests,
    initUncatOpen,
    initUncatCount,
    initUncatKeys,
    afterSrcOpen,
    afterSrcCount,
    afterSrcKeys,
    afterSrcChip,
    srcBtnActive,
    afterObjCount,
    afterObjKeys,
    afterObjChip,
    srcBtnInactiveAfterSwitch,
    objBtnActive,
    afterClearChip,
    afterClearCount,
    afterClearKeys,
    afterToggleKeys,
    afterToggleChip,
    det10CompleteOpen,
    det10CompleteSummary,
    det10CompleteRows,
    det10GapOpen,
    det10GapFirstManifest
  }));
})().catch(e => { console.error(e); process.exit(1); });
")

(fiveam:test ui-cycle7-manifest-coverage-breakdown
  (if (not (ui-node))
      (fiveam:skip "node is not installed; Cycle 7 manifest coverage not checked")
      (let* ((root (namestring (ui-source-root)))
             (res (parse-json (uiop:run-program (list "node" "-e" *ui-cycle7-manifests-harness* root)
                                                :output :string :error-output :string)))
             (rows (coerce (gethash "rows" res) 'list)))
        (fiveam:is-true (gethash "sameExport" res))
        (fiveam:is (= 0 (gethash "emptyLen" res)))
        ;; Manifest grouping, counts, pct, and sort order (uncataloged DESC, total DESC, manifest ASC)
        (fiveam:is (equal '("src" "objects.h" "(other)" "dat" "monflag.h" "include/config.h" "objclass.h")
                          (mapcar (lambda (r) (gethash "manifest" r)) rows)))
        (flet ((mrow (name) (find-if (lambda (r) (equal name (gethash "manifest" r))) rows)))
          (let ((src (mrow "src"))
                (obj (mrow "objects.h"))
                (dat (mrow "dat"))
                (oth (mrow "(other)")))
            (fiveam:is (= 5 (gethash "total" src)))
            (fiveam:is (= 2 (gethash "cataloged" src)))
            (fiveam:is (= 0 (gethash "outOfScope" src)))
            (fiveam:is (= 3 (gethash "uncataloged" src)))
            (fiveam:is (= 40 (gethash "pct" src)))
            (fiveam:is (= 4 (gethash "total" obj)))
            (fiveam:is (= 2 (gethash "cataloged" obj)))
            (fiveam:is (= 1 (gethash "outOfScope" obj)))
            (fiveam:is (= 1 (gethash "uncataloged" obj)))
            (fiveam:is (= 75 (gethash "pct" obj)))
            (fiveam:is (= 3 (gethash "total" dat)))
            (fiveam:is (= 2 (gethash "cataloged" dat)))
            (fiveam:is (= 1 (gethash "outOfScope" dat)))
            (fiveam:is (= 0 (gethash "uncataloged" dat)))
            (fiveam:is (= 100 (gethash "pct" dat)))
            (fiveam:is (= 1 (gethash "total" oth)))
            (fiveam:is (= 1 (gethash "uncataloged" oth)))
            (fiveam:is (= 0 (gethash "pct" oth)))))
        ;; Rendered manifest breakdown table & summary badge inside Gaps & Gate
        (fiveam:is (equal "7 manifests" (gethash "badgeText" res)))
        (fiveam:is-true (gethash "manifestDetailsOpen" res))
        (fiveam:is (equal '("Manifest" "Total" "Cataloged" "Out of Scope" "Uncataloged" "% Coverage")
                          (coerce (gethash "headerTexts" res) 'list)))
        (fiveam:is (equal '("src" "objects.h" "(other)" "dat" "monflag.h" "include/config.h" "objclass.h")
                          (coerce (gethash "renderedOrder" res) 'list)))
        (fiveam:is (equal '("src" "objects.h" "(other)")
                          (coerce (gethash "clickableManifests" res) 'list)))
        (fiveam:is (equal '("dat" "monflag.h" "include/config.h" "objclass.h")
                          (coerce (gethash "nonClickableManifests" res) 'list)))
        ;; Clicking incomplete manifest filters uncataloged anchors & expands details
        (fiveam:is (null (gethash "initUncatOpen" res)))
        (fiveam:is (equal "5 of 5 uncataloged" (gethash "initUncatCount" res)))
        (fiveam:is (= 5 (length (gethash "initUncatKeys" res))))
        (fiveam:is-true (gethash "afterSrcOpen" res))
        (fiveam:is (equal "3 of 5 uncataloged" (gethash "afterSrcCount" res)))
        (fiveam:is (equal '("src:mhitu.c" "src:monmove.c" "src:uhitm.c")
                          (coerce (gethash "afterSrcKeys" res) 'list)))
        (fiveam:is (search "src" (gethash "afterSrcChip" res)))
        (fiveam:is-true (gethash "srcBtnActive" res))
        ;; Switching to another incomplete manifest updates filter & active chip
        (fiveam:is (equal "1 of 5 uncataloged" (gethash "afterObjCount" res)))
        (fiveam:is (equal '("objects.h:AXE") (coerce (gethash "afterObjKeys" res) 'list)))
        (fiveam:is (search "objects.h" (gethash "afterObjChip" res)))
        (fiveam:is-true (gethash "srcBtnInactiveAfterSwitch" res))
        (fiveam:is-true (gethash "objBtnActive" res))
        ;; Clicking clear chip restores full uncataloged list
        (fiveam:is (null (gethash "afterClearChip" res)))
        (fiveam:is (equal "5 of 5 uncataloged" (gethash "afterClearCount" res)))
        (fiveam:is (= 5 (length (gethash "afterClearKeys" res))))
        ;; Clicking same manifest button twice toggles filter off
        (fiveam:is (= 5 (length (gethash "afterToggleKeys" res))))
        (fiveam:is (null (gethash "afterToggleChip" res)))
        ;; > 8 manifests collapsible <details> behavior
        (fiveam:is (null (gethash "det10CompleteOpen" res)) ">8 manifests all 100% collapses by default")
        (fiveam:is (search "Manifest breakdown (10 manifests)" (gethash "det10CompleteSummary" res)))
        (fiveam:is (= 10 (gethash "det10CompleteRows" res)))
        (fiveam:is-true (gethash "det10GapOpen" res) ">8 manifests with any uncataloged opens by default")
        (fiveam:is (equal "m08.h" (gethash "det10GapFirstManifest" res))))))
