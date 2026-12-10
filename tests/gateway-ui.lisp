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
                    "ui/core/40-dialogs.js" "ui/core/42-cmd.js" "ui/core/45-edit-queue.js"
                    "ui/core/50-shell.js" "ui/core/60-palettes.js"
                    "ui/core/base.css" "ui/core/theme-genera.css"
                    "ui/boot/99-boot.js"))
      (fiveam:is (member path paths :test #'string=) "bundle has ~A" path))
    (fiveam:is (not (member "ui/core/40-cmd.js" paths :test #'string=)) "legacy core/40-cmd.js was split")
    (dolist (view '("clusters" "feed" "gaps" "synthesis-legacy" "diff"
                    "inspector" "cards" "wiki"
                    "graph" "hierarchy" "jtms" "rules"
                    "miller" "matrix" "frame" "alignment"
                    "compass" "containment" "query"))
      (fiveam:is (member (format nil "ui/views/~A/view.js" view) paths :test #'string=) "bundle has view ~A" view))
    (dolist (split '("ui/views/graph/00-model.js"
                     "ui/views/jtms/00-nogoods.js"
                     "ui/views/query/00-engine.js"
                     "ui/views/query/10-presets.js"
                     "ui/views/query/20-codec-history.js"))
      (fiveam:is (member split paths :test #'string=) "bundle has multi-file view module ~A" split))
    (dolist (view '("compass" "containment" "gaps" "query" "rules"))
      (fiveam:is (member (format nil "ui/views/~A/view.css" view) paths :test #'string=) "bundle has ~A styles" view))
    (dolist (lib '("ui/lib/layout/attrs.js" "ui/lib/layout/attrs.css"
                   "ui/lib/layout/common.js" "ui/lib/layout/relprose.js"
                   "ui/lib/layout/force.js" "ui/lib/layout/layered.js" "ui/lib/layout/jtms-sim.js"
                   "ui/lib/layout/relations.js" "ui/lib/layout/relations.css"
                   "ui/lib/query/clauses.js"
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
          (dialogs (search "/* ui/core/40-dialogs.js */" js))
          (cmd (search "/* ui/core/42-cmd.js */" js))
          (queue (search "/* ui/core/45-edit-queue.js */" js))
          (shell (search "/* ui/core/50-shell.js */" js))
          (palettes (search "/* ui/core/60-palettes.js */" js))
          (clauses (search "/* ui/lib/query/clauses.js */" js))
          (relprose (search "/* ui/lib/layout/relprose.js */" js))
          (q-eng (search "/* ui/views/query/00-engine.js */" js))
          (q-pre (search "/* ui/views/query/10-presets.js */" js))
          (q-cod (search "/* ui/views/query/20-codec-history.js */" js))
          (q-view (search "/* ui/views/query/view.js */" js))
          (g-mod (search "/* ui/views/graph/00-model.js */" js))
          (g-view (search "/* ui/views/graph/view.js */" js))
          (j-ng (search "/* ui/views/jtms/00-nogoods.js */" js))
          (j-view (search "/* ui/views/jtms/view.js */" js))
          (view (search "/* ui/views/" js))
          (boot (search "/* ui/boot/99-boot.js */" js)))
      (fiveam:is (and dom dialogs cmd queue shell palettes view boot
                      (< dom dialogs cmd queue shell palettes view boot))
                 "core (including split dialogs/cmd/queue/palettes), views, then boot")
      (fiveam:is (and clauses relprose (< palettes relprose view) (< palettes clauses view))
                 "lib modules load after core and before views")
      (fiveam:is (and q-eng q-pre q-cod q-view (< q-eng q-pre q-cod q-view))
                 "query multi-file view loads in deterministic sorted order")
      (fiveam:is (and g-mod g-view (< g-mod g-view))
                 "graph 00-model.js loads before view.js")
      (fiveam:is (and j-ng j-view (< j-ng j-view))
                 "jtms 00-nogoods.js loads before view.js"))
    (fiveam:is (search (format nil "/* ui/core/00-dom.js */~%;(function(){~%") js) "each file runs in its own IIFE")
    (fiveam:is (< (search "/* ui/core/base.css */" css) (search "/* ui/core/theme-genera.css */" css)
                  (search "/* ui/views/" css)))
    (fiveam:is (null (gw::ui-asset-violations (list (list "bundle.css" :css nil css) (list "bundle.js" :js nil js)))))))

(fiveam:test ui-view-allowlist-and-dev-directory
  (fiveam:is (eq :all (gw::ui-view-allowlist nil)))
  (fiveam:is (eq :all (gw::ui-view-allowlist " , ")))
  (fiveam:is (equal '("inspector" "cards") (gw::ui-view-allowlist " inspector , cards ")))
  (let ((selected (gw::select-ui-assets gw::*ui-assets* '("inspector" "query"))))
    (fiveam:is (member "ui/core/50-shell.js" (ui-asset-paths selected) :test #'string=))
    (fiveam:is (member "ui/core/60-palettes.js" (ui-asset-paths selected) :test #'string=))
    (fiveam:is (member "ui/lib/layout/relprose.js" (ui-asset-paths selected) :test #'string=)
               "relprose stays loaded when cards is excluded via CARTULARY_UI_VIEWS")
    (fiveam:is (member "ui/views/inspector/view.js" (ui-asset-paths selected) :test #'string=))
    (fiveam:is (member "ui/views/query/00-engine.js" (ui-asset-paths selected) :test #'string=))
    (fiveam:is (member "ui/views/query/view.js" (ui-asset-paths selected) :test #'string=))
    (fiveam:is (not (member "ui/views/cards/view.js" (ui-asset-paths selected) :test #'string=)))
    (fiveam:is (not (member "ui/views/graph/00-model.js" (ui-asset-paths selected) :test #'string=)))
    (fiveam:is (not (member "ui/views/jtms/00-nogoods.js" (ui-asset-paths selected) :test #'string=)))
    (fiveam:is (every (lambda (asset) (member (third asset) '(nil "inspector" "query") :test #'equal)) selected)))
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
             (put "views/zeta/00-helper.js" "var zh = 1;")
             (put "views/zeta/view.js" "var z;")
             (put "views/alpha/view.css" "[data-view=\"alpha\"] p{margin:0}")
             (ensure-directories-exist (merge-pathnames "views/empty/" root))
             (let ((assets (gw::read-ui-assets root)))
               (fiveam:is (equal '("ui/views/alpha/view.css" "ui/core/00-a.js" "ui/core/10-b.js"
                                   "ui/views/zeta/00-helper.js" "ui/views/zeta/view.js")
                                 (ui-asset-paths assets))
                          "multi-file view dirs sort alphabetically and missing lib/ and boot/ are tolerated: ~S"
                          (ui-asset-paths assets))
               (fiveam:is (equal "zeta" (third (fourth assets))) "helper JS tagged with view directory name")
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
  'lib/layout/attrs.js', 'lib/layout/common.js', 'lib/layout/relations.js', 'lib/layout/relprose.js',
  'views/containment/view.js', 'views/graph/00-model.js', 'views/graph/view.js', 'views/compass/view.js'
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
  'lib/layout/force.js', 'lib/layout/panzoom.js', 'lib/layout/relations.js', 'lib/layout/relprose.js',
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
  'lib/layout/attrs.js', 'lib/layout/relations.js', 'lib/layout/relprose.js', 'lib/query/clauses.js',
  'views/query/00-engine.js', 'views/query/10-presets.js', 'views/query/20-codec-history.js', 'views/query/view.js',
  'views/inspector/view.js', 'views/cards/view.js'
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
  'core/00-dom.js', 'core/10-api.js', 'core/20-store.js', 'core/30-present.js',
  'core/40-dialogs.js', 'core/42-cmd.js', 'core/45-edit-queue.js', 'core/50-shell.js', 'core/60-palettes.js',
  'lib/layout/attrs.js', 'lib/layout/common.js', 'lib/layout/force.js', 'lib/layout/panzoom.js',
  'lib/layout/relations.js', 'lib/layout/relprose.js', 'lib/query/clauses.js',
  'views/query/00-engine.js', 'views/query/10-presets.js', 'views/query/20-codec-history.js', 'views/query/view.js',
  'views/graph/00-model.js', 'views/graph/view.js',
  'views/inspector/view.js', 'views/cards/view.js', 'views/compass/view.js'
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
  'core/00-dom.js', 'core/10-api.js', 'core/20-store.js', 'core/30-present.js',
  'core/40-dialogs.js', 'core/42-cmd.js', 'core/45-edit-queue.js', 'core/50-shell.js', 'core/60-palettes.js',
  'lib/layout/attrs.js', 'lib/layout/relations.js', 'lib/layout/relprose.js',
  'lib/forms/schema-slots.js', 'lib/forms/widgets.js',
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

(defparameter *ui-wavea-stage2-harness* "
const fs = require('fs'), vm = require('vm');
const [dir] = process.argv.slice(1);

class FakeNode {
  constructor() { this.childNodes = []; this.parentNode = null; }
  get firstChild() { return this.childNodes[0] || null; }
  appendChild(c) { c.parentNode = this; this.childNodes.push(c); return c; }
  removeChild(c) { const i = this.childNodes.indexOf(c); if (i >= 0) { this.childNodes.splice(i, 1); c.parentNode = null; } return c; }
  get textContent() { return this.childNodes.map(c => c.textContent).join(''); }
  contains(node) { let cur = node; while (cur) { if (cur === this) return true; cur = cur.parentNode; } return false; }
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
    this.selected = false;
    this.disabled = false;
    this.hidden = false;
    this.open = false;
    this.isConnected = true;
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
  closest() { return null; }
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
  activeElement: null
};
const storeMem = {'cart.agent': 'human:tester'};
globalThis.localStorage = {
  getItem: k => (k in storeMem ? storeMem[k] : null),
  setItem: (k, v) => { storeMem[k] = String(v); },
  removeItem: k => { delete storeMem[k]; }
};
globalThis.window = globalThis;

const registeredViews = {};
const translators = [];
globalThis.Cart = {
  registerView: spec => { registeredViews[spec.id] = spec; },
  translator: spec => { translators.push(spec); },
  state: {model: null, clusters: [{id: 'lab', layer_kind: 'general', version: 3, imports: []}], view: 'frame'},
  shell: {focusKey: () => null, resolveFocus: () => null, isEnabled: () => true, noteWrite: () => {}, renderStatus: () => {}},
  context: {push: () => ({}), pop: () => {}, top: () => null}
};

// Mock fetch for API calls
let fetchLog = [];
let nextMutateStatus = 200;
let nextMutateBody = null;
let serverExportVersion = 3;
const baseJsonl = () => [
  JSON.stringify({record: 'cluster', id: 'lab', version: serverExportVersion, imports: []}),
  JSON.stringify({record: 'entity', qid: 'lab#sword', slug: 'sword', canonical_name: 'Sword', aliases: ['Blade'], summary: 'Old summary', meta_kind: 'concept', type: 'weapon', is_stub: false}),
  JSON.stringify({record: 'fact', id: 'f1', subject: 'lab#sword', predicate: 'weight', status: 'active', object: {literal: 10, datatype: 'integer'}}),
  JSON.stringify({record: 'fact', id: 'f2', subject: 'lab#sword', predicate: 'serial-no', status: 'active', object: {literal: 'SN-001', datatype: 'string'}})
].join('\\n');

globalThis.fetch = function (url, init) {
  const body = init && init.body ? JSON.parse(init.body) : null;
  fetchLog.push({url, method: init && init.method || 'GET', body});
  const ok = (obj) => Promise.resolve({ok: true, status: 200, text: () => Promise.resolve(typeof obj === 'string' ? obj : JSON.stringify(obj))});
  if (url.includes('list_clusters')) {
    return ok({clusters: [{id: 'lab', layer_kind: 'general', version: serverExportVersion, imports: []}]});
  }
  if (url.includes('/export?')) {
    return ok(baseJsonl());
  }
  if (url.includes('get_gaps')) {
    return ok({findings: [], counts: {}});
  }
  if (url.includes('/api/tools/mutate')) {
    if (nextMutateStatus !== 200) {
      const st = nextMutateStatus, b = nextMutateBody;
      nextMutateStatus = 200; nextMutateBody = null;
      return Promise.resolve({ok: false, status: st, text: () => Promise.resolve(JSON.stringify(b))});
    }
    return ok({retracted: (body.untells || []).map(u => u.fact_id), cascaded: [], fact_ids: (body.facts || []).map((_, i) => 'nf-' + i),
      created_entities: [], updated_entities: [], cluster_version: (body.expected_version || 3) + 1,
      missing_expected_facets: [], frontier_stubs: [], active_contradictions: [], possible_duplicates: []});
  }
  if (url.includes('/api/tools/unjustify')) {
    return ok({fact_id: 'f1', justification_id: body.justification_id, fact_status: 'active', retracted_facts: [], remaining_justifications: 1, cluster_version: 4});
  }
  if (url.includes('/api/tools/define_type')) {
    return ok({type: body.type, inherited_expected: [], cluster_version: 5});
  }
  return ok({});
};

for (const f of [
  'core/00-dom.js', 'core/10-api.js', 'core/20-store.js', 'core/30-present.js',
  'core/40-dialogs.js', 'core/42-cmd.js', 'core/45-edit-queue.js',
  'lib/forms/schema-slots.js', 'lib/forms/widgets.js',
  'lib/layout/common.js', 'lib/layout/relations.js', 'lib/layout/relprose.js',
  'lib/layout/force.js', 'lib/layout/layered.js', 'lib/layout/panzoom.js', 'lib/layout/jtms-sim.js',
  'views/inspector/view.js', 'views/frame/view.js', 'views/jtms/00-nogoods.js', 'views/jtms/view.js'
]) {
  vm.runInThisContext(';(function(){' + fs.readFileSync(dir + f, 'utf8') + '\\n})();', {filename: f});
}

(async () => {
  // 1. parseLiteral & objectFor
  const P = Cart.cmd.parseLiteral;
  const O = Cart.cmd.objectFor;
  const parseChecks = {
    autoInt: P('42'),
    autoNegInt: P('-7'),
    autoZero: P('0'),
    autoDec: P('3.14'),
    autoNegDec: P('-0.5'),
    autoTrue: P('true'),
    autoFalse: P('false'),
    autoStr: P('hello world'),
    explicitInt: P('20', 'integer'),
    explicitDec: P('20', 'decimal'),
    explicitBool: P('false', 'boolean'),
    explicitDate: P('2026-12-09', 'date'),
    explicitJson: P('{\"k\":1}', 'json'),
    explicitStrNum: P('42', 'string'),
    objEntity: O('entity', ' lab#sword '),
    objInt: O('literal', '20', 'integer'),
    objStrNum: O('literal', '42', 'string'),
    badIntThrows: (() => { try { P('abc', 'integer'); return false; } catch (e) { return true; } })(),
    badBoolThrows: (() => { try { P('yes', 'boolean'); return false; } catch (e) { return true; } })(),
    badJsonThrows: (() => { try { P('{bad', 'json'); return false; } catch (e) { return true; } })()
  };

  // 2. End Edits atomic mutate batching + non-mutate fallback + HTTP 409 CAS handling
  const loadedModel = await Cart.store.cluster('lab');
  fetchLog = [];
  Cart.cmd.queue.begin();
  await Cart.cmd.untell('lab', 'f1', 'replacing weight');
  await Cart.cmd.tell('lab', [{subject: 'lab#sword', predicate: 'weight', object: P('25', 'integer')}],
    {entities: [{slug: 'sword', canonical_name: 'Great Sword'}]});
  await Cart.cmd.tell('lab', [{subject: 'lab#sword', predicate: 'color', object: P('silver')}]);
  await Cart.cmd.defineType('lab', {type: 'relic', expected_predicates: [{slug: 'age', cardinality: 'single', value_kind: 'literal'}]});
  await Cart.cmd.queue.end();
  const endEditsCalls = fetchLog.filter(c => c.url.includes('/api/tools/') && !c.url.includes('list_clusters') && !c.url.includes('get_gaps'));

  // HTTP 409 stale-cluster-version test
  await Cart.store.cluster('lab');
  fetchLog = [];
  Cart.cmd.queue.begin();
  await Cart.cmd.untell('lab', 'f1', 'stale test');
  await Cart.cmd.tell('lab', [{subject: 'lab#sword', predicate: 'weight', object: P('99', 'integer')}]);
  await Cart.cmd.defineType('lab', {type: 'never-sent', expected_predicates: [{slug: 'x', cardinality: 'single', value_kind: 'literal'}]});
  nextMutateStatus = 409;
  nextMutateBody = {error: {code: -32013, message: 'Stale cluster version', data: {kind: 'stale-cluster-version', expected: 3, actual: 5}}};
  let conflictCaught = false;
  try { await Cart.cmd.queue.end(); } catch (e) { conflictCaught = Cart.cmd.isStaleVersionError(e); }
  const conflictCalls = fetchLog.filter(c => c.url.includes('/api/tools/') && !c.url.includes('list_clusters') && !c.url.includes('get_gaps'));
  const conflictQueueRestored = Cart.cmd.queue.isOpen() && Cart.cmd.queue.size() === 3;
  const conflictToastText = document.body.textContent;
  Cart.cmd.queue.abort();

  // Direct unjustify test
  fetchLog = [];
  await Cart.cmd.unjustify('lab', 'j-enabled', 'no longer valid', {expected_version: 3});
  const unjDirectCall = fetchLog.find(c => c.url.includes('/api/tools/unjustify'));

  // Shared rich model for Inspector, Frame, Schema Widgets, and JTMS
  const richSnap = {
    cluster: {id: 'lab', version: 3, imports: []},
    records: {
      entity: [
        {qid: 'lab#sword', slug: 'sword', canonical_name: 'Sword', aliases: ['Blade'], summary: 'Old summary', meta_kind: 'concept', type: 'weapon', is_stub: false},
        {qid: 'lab#hero', slug: 'hero', canonical_name: 'Hero', aliases: [], summary: '', meta_kind: 'concept', type: 'agent', is_stub: false}
      ],
      'schema-card': [
        {cluster: 'lab', type: 'weapon', meta_kind: 'concept', expected_predicates: ['weight', 'rarity', 'cursed', 'serial-no', 'owner']},
        {cluster: 'lab', type: 'relic', parent_type: 'weapon', meta_kind: 'concept', expected_predicates: ['rarity']},
        {cluster: 'lab', type: 'agent', meta_kind: 'concept', expected_predicates: []}
      ],
      'predicate-def': [
        {cluster: 'lab', slug: 'weight', cardinality: 'single', value_kind: 'literal', literal_datatype: 'integer', domain_types: ['weapon'], default_value: 5, description: 'Item weight'},
        {cluster: 'lab', slug: 'rarity', cardinality: 'single', value_kind: 'literal', literal_datatype: 'string', allowed_values: ['common', 'rare', 'legendary'], default_value: 'common', unique: false, read_only: false},
        {cluster: 'lab', slug: 'cursed', cardinality: 'single', value_kind: 'literal', literal_datatype: 'boolean', default_value: false},
        {cluster: 'lab', slug: 'serial-no', cardinality: 'single', value_kind: 'literal', literal_datatype: 'string', unique: true, read_only: true, domain_types: ['weapon']},
        {cluster: 'lab', slug: 'owner', cardinality: 'single', value_kind: 'entity', range_types: ['agent'], domain_types: ['weapon']},
        {cluster: 'lab', slug: 'ratio', cardinality: 'single', value_kind: 'literal', literal_datatype: 'decimal', default_value: 1.5}
      ],
      fact: [
        {id: 'f1', subject: 'lab#sword', predicate: 'weight', status: 'active', source_ref: 'doc:items.md', object: {literal: 10, datatype: 'integer'}},
        {id: 'f2', subject: 'lab#sword', predicate: 'serial-no', status: 'active', source_ref: 'doc:items.md', object: {literal: 'SN-001', datatype: 'string'}},
        {id: 'f3', subject: 'lab#sword', predicate: 'rarity', status: 'active', source_ref: 'doc:items.md', object: {literal: 'common', datatype: 'string'}},
        {id: 'f4', subject: 'lab#sword', predicate: 'cursed', status: 'retracted', source_ref: 'doc:items.md', object: {literal: true, datatype: 'boolean'}}
      ],
      justification: [
        {id: 'j-disabled', fact_id: 'f1', support: 'rule', rule_name: 'legacy-weight-rule', antecedents: [], detail: {disabled: true, disabled_reason: 'superseded rule'}},
        {id: 'j-enabled', fact_id: 'f1', support: 'source', rule_name: null, antecedents: [], detail: {source_ref: 'doc:manual.md'}},
        {id: 'j-only-disabled', fact_id: 'f4', support: 'rule', rule_name: 'curse-infer', antecedents: [], detail: {disabled: true, disabled_reason: 'cleared'}}
      ]
    }
  };
  const m = new Cart.store.Model(richSnap, {id: 'lab', layer_kind: 'general', version: 3});
  Cart.state.model = m;

  // 3. Schema-slots & Typed Widgets
  const rarityInfo = Cart.forms.slots.predicateInfo(m, 'rarity');
  const serialInfo = Cart.forms.slots.predicateInfo(m, 'serial-no');
  const weightInfo = Cart.forms.slots.predicateInfo(m, 'weight');
  const ownerInfo = Cart.forms.slots.predicateInfo(m, 'owner');
  const enumEd = Cart.forms.widgets.valueEditor({model: m, kind: 'literal', kinds: ['literal'], allowedValues: rarityInfo.allowedValues, datatype: rarityInfo.literalDatatype, defaultValue: rarityInfo.defaultValue});
  const enumSel = enumEd.querySelector('.cf-enum');
  const enumOptions = enumSel ? enumSel.querySelectorAll('option').map(o => o.value) : [];
  enumSel.value = 'legendary';
  const enumParsed = enumEd.object();
  const boolEd = Cart.forms.widgets.valueEditor({model: m, kind: 'literal', kinds: ['literal'], datatype: 'boolean'});
  const boolSel = boolEd.querySelector('.cf-bool');
  boolSel.value = 'true';
  const boolParsed = boolEd.object();
  const intEd = Cart.forms.widgets.valueEditor({model: m, kind: 'literal', kinds: ['literal'], datatype: 'integer', text: '25'});
  const intHint = intEd.querySelector('.cf-type-hint') ? intEd.querySelector('.cf-type-hint').textContent : '';
  const intParsed = intEd.object();
  const decEd = Cart.forms.widgets.valueEditor({model: m, kind: 'literal', kinds: ['literal'], datatype: 'decimal', text: '2.75'});
  const decHint = decEd.querySelector('.cf-type-hint') ? decEd.querySelector('.cf-type-hint').textContent : '';
  const decParsed = decEd.object();

  // 4. Inspector: inspectPredicate rich fields + atomic modifyFact
  const inspEl = new FakeEl('div');
  const inspCtx = {cluster: 'lab', model: m, mode: 'general', focus: {obj: 'serial-no', type: 'predicate'},
    isEnabled: () => true, navigate: () => {}, setFocus: () => {}, refresh: () => {}};
  registeredViews.inspector.mount(inspEl, inspCtx);
  const inspSerialText = inspEl.textContent;
  const inspEl2 = new FakeEl('div');
  registeredViews.inspector.mount(inspEl2, Object.assign({}, inspCtx, {focus: {obj: 'rarity', type: 'predicate'}}));
  const inspRarityText = inspEl2.textContent;
  const inspEl3 = new FakeEl('div');
  registeredViews.inspector.mount(inspEl3, Object.assign({}, inspCtx, {focus: {obj: 'owner', type: 'predicate'}}));
  const inspOwnerText = inspEl3.textContent;

  // Test Inspector modifyFact executes ONE atomic mutate
  const origForm = Cart.ui.form;
  const origMutate = Cart.cmd.mutate;
  const origTell = Cart.cmd.tell;
  const origUntell = Cart.cmd.untell;
  const origUnjust = Cart.cmd.unjustify;
  let spyCalls = [];
  Cart.cmd.mutate = (c, payload, opts) => { spyCalls.push({tool: 'mutate', cluster: c, payload, opts}); return Promise.resolve({cluster_version: 4}); };
  Cart.cmd.tell = (c, facts, opts) => { spyCalls.push({tool: 'tell', cluster: c, facts, opts}); return Promise.resolve({cluster_version: 4}); };
  Cart.cmd.untell = (c, fid, reason) => { spyCalls.push({tool: 'untell', cluster: c, fid, reason}); return Promise.resolve({cluster_version: 4}); };
  Cart.cmd.unjustify = (c, jid, reason, opts) => { spyCalls.push({tool: 'unjustify', cluster: c, jid, reason, opts}); return Promise.resolve({cluster_version: 4}); };
  Cart.ui.form = () => Promise.resolve({value: '20', kind: 'literal', retract: true, reason: 'reweighed'});
  const modTranslator = Cart.presentation.applicable({obj: m.facts.get('f1'), type: 'fact'}, null, {cluster: 'lab', model: m, view: 'inspector'})
    .find(t => t.name === 'Modify value…');
  await modTranslator.run(m.facts.get('f1'), {cluster: 'lab', model: m, view: 'inspector'});
  const inspectorModifyCalls = spyCalls.slice();

  // 5. Frame: Entity Frame metadata editing + read-only indicator + atomic apply()
  spyCalls = [];
  const frameEl = new FakeEl('div');
  const frameCtx = {cluster: 'lab', model: m, mode: 'general', focus: {obj: 'lab#sword', type: 'entity'},
    isEnabled: () => true, navigate: () => {}, setFocus: () => {}, refresh: () => {},
    api: {tool: () => Promise.resolve({exact: null, candidates: [], resolver: 'lexical'})}};
  registeredViews.frame.mount(frameEl, frameCtx);
  const serialSlot = frameEl.querySelectorAll('.fslot').find(s => s.getAttribute('data-facet') === 'serial-no');
  const serialReadOnlyBadge = serialSlot && serialSlot.querySelector('.freadonly-badge') ? serialSlot.querySelector('.freadonly-badge').textContent : '';
  const serialHasInput = !!(serialSlot && serialSlot.querySelector('input'));

  // Edit entity metadata + weight slot + untell reason, then click End (apply)
  const nameIn = frameEl.querySelector('.fmeta-name');
  nameIn.value = 'Excalibur'; nameIn.fire('input');
  const sumIn = frameEl.querySelector('.fmeta-summary');
  sumIn.value = 'Legendary blade'; sumIn.fire('input');
  const aliasIn = frameEl.querySelector('.fmeta-aliases');
  aliasIn.value = 'Caliburn, Sword of Kings'; aliasIn.fire('input');
  const typeSel = frameEl.querySelector('.fmeta-type');
  typeSel.value = 'relic'; typeSel.fire('change');
  const weightSlot = frameEl.querySelectorAll('.fslot').find(s => s.getAttribute('data-facet') === 'weight');
  const weightInput = weightSlot.querySelector('.cf-num');
  weightInput.value = '25'; weightInput.fire('input');
  const reasonTa = frameEl.querySelectorAll('textarea').find(t => t.getAttribute('aria-label') === 'Untell reason');
  reasonTa.value = 'upgraded blade'; reasonTa.fire('input');
  const endBtn = frameEl.querySelectorAll('button').find(b => b.textContent === 'End');
  endBtn.click();
  await new Promise(r => setImmediate(r));
  const frameApplyCalls = spyCalls.slice();

  // Frame: New Entity tab -> defaults prefill + empty-facts entity creation via mutate
  spyCalls = [];
  const newTabBtn = frameEl.querySelectorAll('.ftab').find(b => b.textContent === 'New Entity');
  newTabBtn.click();
  const newTypeSel = frameEl.querySelectorAll('select').find(s => s.getAttribute('aria-label') === 'Type');
  newTypeSel.value = 'weapon'; newTypeSel.fire('change');
  const newRaritySlot = frameEl.querySelectorAll('.fslot').find(s => s.getAttribute('data-facet') === 'rarity');
  const newRarityDefault = newRaritySlot && newRaritySlot.querySelector('.cf-enum') ? newRaritySlot.querySelector('.cf-enum').value : '';
  const newWeightSlot = frameEl.querySelectorAll('.fslot').find(s => s.getAttribute('data-facet') === 'weight');
  const newWeightDefault = newWeightSlot && newWeightSlot.querySelector('.cf-num') ? newWeightSlot.querySelector('.cf-num').value : '';
  // Switch back to (no type) so zero facts are filled, and create an entity with empty facts!
  const newTypeSel2 = frameEl.querySelectorAll('select').find(s => s.getAttribute('aria-label') === 'Type');
  newTypeSel2.value = ''; newTypeSel2.fire('change');
  const newNameIn = frameEl.querySelectorAll('input').find(i => i.getAttribute('aria-label') === 'Canonical name');
  newNameIn.value = 'Empty Blade'; newNameIn.fire('input');
  const createBtn = frameEl.querySelectorAll('button').find(b => b.textContent === 'Create entity');
  createBtn.click();
  await new Promise(r => setImmediate(r));
  const newEntityErr = frameEl.querySelector('.err-inline') ? frameEl.querySelector('.err-inline').textContent : '';
  const frameNewCalls = spyCalls.slice();

  // 6. JTMS: disabled justifications, mnemonics, & selective Unjustify
  spyCalls = [];
  const J = Cart.lib.layout.jtms;
  const net = J.build(m);
  const lab = J.label(net);
  const jtmsSimChecks = {
    f1In: lab.in.has('f1'),
    f1SupportId: lab.support.get('f1') ? lab.support.get('f1').id : null,
    f1SupportMnemonic: lab.support.get('f1') ? lab.support.get('f1').mnemonic : null,
    f4In: lab.in.has('f4'),
    disabledFlag: net.nodes.get('f1').links.find(l => l.id === 'j-disabled').disabled,
    disabledMnemonic: net.nodes.get('f1').links.find(l => l.id === 'j-disabled').mnemonic
  };

  Cart.ui.form = () => Promise.resolve({reason: 'bad source citation'});
  const jtmsEl = new FakeEl('div');
  registeredViews.jtms.mount(jtmsEl, {
    cluster: 'lab', model: m, mode: 'general', focus: {obj: m.facts.get('f1'), type: 'fact'},
    isEnabled: () => true, navigate: () => {}, setFocus: () => {}, refresh: () => {}
  });
  await new Promise(r => setImmediate(r));
  const jRows = jtmsEl.querySelectorAll('.jjust-row');
  const disabledRow = jRows.find(r => r.getAttribute('data-just-id') === 'j-disabled');
  const enabledRow = jRows.find(r => r.getAttribute('data-just-id') === 'j-enabled');
  const jtmsDomChecks = {
    rowCount: jRows.length,
    disabledHasClass: !!(disabledRow && disabledRow.classList.contains('is-disabled')),
    disabledBadge: disabledRow && disabledRow.querySelector('.jjust-disabled') ? disabledRow.querySelector('.jjust-disabled').textContent : '',
    disabledMnemonic: disabledRow && disabledRow.querySelector('.jmnemonic') ? disabledRow.querySelector('.jmnemonic').textContent : '',
    disabledHasUnjustifyBtn: !!(disabledRow && disabledRow.querySelector('.jbtn-unjustify')),
    disabledReasonShown: !!(disabledRow && disabledRow.textContent.includes('superseded rule')),
    enabledBadge: enabledRow && enabledRow.querySelector('.jjust-active') ? enabledRow.querySelector('.jjust-active').textContent : '',
    enabledMnemonic: enabledRow && enabledRow.querySelector('.jmnemonic') ? enabledRow.querySelector('.jmnemonic').textContent : '',
    enabledHasUnjustifyBtn: !!(enabledRow && enabledRow.querySelector('.jbtn-unjustify'))
  };
  const unjBtn = enabledRow && enabledRow.querySelector('.jbtn-unjustify');
  if (unjBtn) unjBtn.click();
  await new Promise(r => setImmediate(r));
  const jtmsUnjustifyCalls = spyCalls.slice();

  Cart.ui.form = origForm; Cart.cmd.mutate = origMutate; Cart.cmd.tell = origTell; Cart.cmd.untell = origUntell; Cart.cmd.unjustify = origUnjust;

  console.log(JSON.stringify({
    parseChecks,
    endEditsCalls: endEditsCalls.map(c => ({url: c.url, body: c.body})),
    conflictCaught,
    conflictCallUrls: conflictCalls.map(c => c.url),
    conflictQueueRestored,
    conflictToastHas409: conflictToastText.includes('409') && conflictToastText.includes('No changes were committed'),
    unjDirectCall: unjDirectCall ? {url: unjDirectCall.url, body: unjDirectCall.body} : null,
    schemaWidgets: {
      rarityAllowed: rarityInfo.allowedValues,
      rarityDefault: rarityInfo.defaultValue,
      serialUnique: serialInfo.unique,
      serialReadOnly: serialInfo.readOnly,
      weightDatatype: weightInfo.literalDatatype,
      ownerRangeTypes: ownerInfo.rangeTypes,
      enumOptions, enumParsed, boolParsed, intHint, intParsed, decHint, decParsed
    },
    inspectorRich: {
      serialHasUnique: inspSerialText.includes('unique') && inspSerialText.includes('true'),
      serialHasReadOnly: inspSerialText.includes('read only'),
      serialHasDomain: inspSerialText.includes('domain types') && inspSerialText.includes('weapon'),
      rarityHasAllowed: inspRarityText.includes('allowed values') && inspRarityText.includes('legendary'),
      rarityHasDefault: inspRarityText.includes('default value') && inspRarityText.includes('common'),
      rarityHasDatatype: inspRarityText.includes('literal datatype') && inspRarityText.includes('string'),
      ownerHasRange: inspOwnerText.includes('range types') && inspOwnerText.includes('agent')
    },
    inspectorModifyCalls,
    frameChecks: {
      serialReadOnlyBadge,
      serialHasInput,
      frameApplyCalls,
      newRarityDefault,
      newWeightDefault,
      newEntityErr,
      frameNewCalls
    },
    jtmsSimChecks,
    jtmsDomChecks,
    jtmsUnjustifyCalls
  }));
  process.exit(0);
})().catch(e => { console.error(e); process.exit(1); });
")

(fiveam:test ui-wavea-stage2-mutate-widgets-and-jtms
  (if (not (ui-node))
      (fiveam:skip "node is not installed; Wave A Stage 2 UI not checked")
      (let* ((root (namestring (ui-source-root)))
             (res (parse-json (uiop:run-program (list "node" "-e" *ui-wavea-stage2-harness* root)
                                                :output :string :error-output :string)))
             (pc (gethash "parseChecks" res))
             (sw (gethash "schemaWidgets" res))
             (ir (gethash "inspectorRich" res))
             (fc (gethash "frameChecks" res))
             (js (gethash "jtmsSimChecks" res))
             (jd (gethash "jtmsDomChecks" res)))
        ;; 1. parseLiteral & objectFor
        (fiveam:is (= 42 (gethash "literal" (gethash "autoInt" pc))))
        (fiveam:is (equal "integer" (gethash "datatype" (gethash "autoInt" pc))))
        (fiveam:is (= -7 (gethash "literal" (gethash "autoNegInt" pc))))
        (fiveam:is (equal "integer" (gethash "datatype" (gethash "autoNegInt" pc))))
        (fiveam:is (= 0 (gethash "literal" (gethash "autoZero" pc))))
        (fiveam:is (equal "decimal" (gethash "datatype" (gethash "autoDec" pc))))
        (fiveam:is (< (abs (- 3.14d0 (gethash "literal" (gethash "autoDec" pc)))) 1d-9))
        (fiveam:is (equal "decimal" (gethash "datatype" (gethash "autoNegDec" pc))))
        (fiveam:is (eq t (gethash "literal" (gethash "autoTrue" pc))))
        (fiveam:is (equal "boolean" (gethash "datatype" (gethash "autoTrue" pc))))
        (fiveam:is (eq nil (gethash "literal" (gethash "autoFalse" pc))))
        (fiveam:is (equal "boolean" (gethash "datatype" (gethash "autoFalse" pc))))
        (fiveam:is (equal "hello world" (gethash "literal" (gethash "autoStr" pc))))
        (fiveam:is (null (nth-value 1 (gethash "datatype" (gethash "autoStr" pc)))))
        (fiveam:is (= 20 (gethash "literal" (gethash "explicitInt" pc))))
        (fiveam:is (equal "integer" (gethash "datatype" (gethash "explicitInt" pc))))
        (fiveam:is (equal "decimal" (gethash "datatype" (gethash "explicitDec" pc))))
        (fiveam:is (equal "boolean" (gethash "datatype" (gethash "explicitBool" pc))))
        (fiveam:is (equal "2026-12-09" (gethash "literal" (gethash "explicitDate" pc))))
        (fiveam:is (equal "date" (gethash "datatype" (gethash "explicitDate" pc))))
        (fiveam:is (= 1 (gethash "k" (gethash "literal" (gethash "explicitJson" pc)))))
        (fiveam:is (equal "json" (gethash "datatype" (gethash "explicitJson" pc))))
        (fiveam:is (equal "42" (gethash "literal" (gethash "explicitStrNum" pc))))
        (fiveam:is (equal "string" (gethash "datatype" (gethash "explicitStrNum" pc))))
        (fiveam:is (equal "lab#sword" (gethash "entity" (gethash "objEntity" pc))))
        (fiveam:is (= 20 (gethash "literal" (gethash "objInt" pc))))
        (fiveam:is (equal "integer" (gethash "datatype" (gethash "objInt" pc))))
        (fiveam:is (equal "42" (gethash "literal" (gethash "objStrNum" pc))))
        (fiveam:is (equal "string" (gethash "datatype" (gethash "objStrNum" pc))))
        (fiveam:is-true (gethash "badIntThrows" pc))
        (fiveam:is-true (gethash "badBoolThrows" pc))
        (fiveam:is-true (gethash "badJsonThrows" pc))

        ;; 2. End Edits atomic mutate + non-mutate sequential fallback + 409 CAS conflict
        (let ((calls (coerce (gethash "endEditsCalls" res) 'list)))
          (fiveam:is (= 2 (length calls)) "End Edits batches untell+tells+entities into 1 mutate + 1 define_type")
          (fiveam:is (search "/api/tools/mutate" (gethash "url" (first calls))))
          (let ((b (gethash "body" (first calls))))
            (fiveam:is (= 3 (gethash "expected_version" b)))
            (fiveam:is (= 1 (length (gethash "untells" b))))
            (fiveam:is (= 1 (length (gethash "entities" b))))
            (fiveam:is (= 2 (length (gethash "facts" b)))))
          (fiveam:is (search "/api/tools/define_type" (gethash "url" (second calls)))))
        (fiveam:is-true (gethash "conflictCaught" res))
        (fiveam:is (= 1 (length (gethash "conflictCallUrls" res))) "409 stops before non-mutate tools (no partial commit)")
        (fiveam:is-true (gethash "conflictQueueRestored" res))
        (fiveam:is-true (gethash "conflictToastHas409" res))
        (let ((uc (gethash "unjDirectCall" res)))
          (fiveam:is-true uc)
          (fiveam:is (search "/api/tools/unjustify?mode=general" (gethash "url" uc)))
          (fiveam:is (equal "j-enabled" (gethash "justification_id" (gethash "body" uc))))
          (fiveam:is (= 3 (gethash "expected_version" (gethash "body" uc)))))

        ;; 3. Schema-driven typed widgets
        (fiveam:is (equal '("common" "rare" "legendary") (coerce (gethash "rarityAllowed" sw) 'list)))
        (fiveam:is (equal "common" (gethash "rarityDefault" sw)))
        (fiveam:is-true (gethash "serialUnique" sw))
        (fiveam:is-true (gethash "serialReadOnly" sw))
        (fiveam:is (equal "integer" (gethash "weightDatatype" sw)))
        (fiveam:is (equal '("agent") (coerce (gethash "ownerRangeTypes" sw) 'list)))
        (fiveam:is (equal '("" "common" "rare" "legendary") (coerce (gethash "enumOptions" sw) 'list)))
        (fiveam:is (equal "legendary" (gethash "literal" (gethash "enumParsed" sw))))
        (fiveam:is (equal "string" (gethash "datatype" (gethash "enumParsed" sw))))
        (fiveam:is (eq t (gethash "literal" (gethash "boolParsed" sw))))
        (fiveam:is (equal "boolean" (gethash "datatype" (gethash "boolParsed" sw))))
        (fiveam:is (equal "integer" (gethash "intHint" sw)))
        (fiveam:is (= 25 (gethash "literal" (gethash "intParsed" sw))))
        (fiveam:is (equal "integer" (gethash "datatype" (gethash "intParsed" sw))))
        (fiveam:is (equal "decimal" (gethash "decHint" sw)))
        (fiveam:is (equal "decimal" (gethash "datatype" (gethash "decParsed" sw))))

        ;; 4. Inspector rich predicate fields & atomic modifyFact
        (fiveam:is-true (gethash "serialHasUnique" ir))
        (fiveam:is-true (gethash "serialHasReadOnly" ir))
        (fiveam:is-true (gethash "serialHasDomain" ir))
        (fiveam:is-true (gethash "rarityHasAllowed" ir))
        (fiveam:is-true (gethash "rarityHasDefault" ir))
        (fiveam:is-true (gethash "rarityHasDatatype" ir))
        (fiveam:is-true (gethash "ownerHasRange" ir))
        (let ((mcalls (coerce (gethash "inspectorModifyCalls" res) 'list)))
          (fiveam:is (= 1 (length mcalls)) "Inspector modifyFact uses ONE atomic mutate")
          (fiveam:is (equal "mutate" (gethash "tool" (first mcalls))))
          (let ((pl (gethash "payload" (first mcalls))))
            (fiveam:is (= 3 (gethash "expected_version" pl)))
            (fiveam:is (= 1 (length (gethash "untells" pl))))
            (fiveam:is (= 1 (length (gethash "facts" pl))))
            (fiveam:is (= 20 (gethash "literal" (gethash "object" (elt (gethash "facts" pl) 0)))))
            (fiveam:is (equal "integer" (gethash "datatype" (gethash "object" (elt (gethash "facts" pl) 0)))))))

        ;; 5. Frame atomic apply, metadata editing, read-only indicator, defaults, empty-facts entity creation
        (fiveam:is (search "read-only" (gethash "serialReadOnlyBadge" fc)))
        (fiveam:is (null (gethash "serialHasInput" fc)) "Populated read_only slot renders read-only, not an input")
        (let ((acalls (coerce (gethash "frameApplyCalls" fc) 'list)))
          (fiveam:is (= 1 (length acalls)) "Frame apply() uses ONE atomic mutate")
          (fiveam:is (equal "mutate" (gethash "tool" (first acalls))))
          (let* ((pl (gethash "payload" (first acalls)))
                 (ent (elt (gethash "entities" pl) 0))
                 (fact (elt (gethash "facts" pl) 0)))
            (fiveam:is (= 3 (gethash "expected_version" pl)))
            (fiveam:is (= 1 (length (gethash "untells" pl))))
            (fiveam:is (equal "sword" (gethash "slug" ent)))
            (fiveam:is (equal "Excalibur" (gethash "canonical_name" ent)))
            (fiveam:is (equal "Legendary blade" (gethash "summary" ent)))
            (fiveam:is (equal '("Caliburn" "Sword of Kings") (coerce (gethash "aliases" ent) 'list)))
            (fiveam:is (equal "relic" (gethash "type" ent)))
            (fiveam:is (= 25 (gethash "literal" (gethash "object" fact))))
            (fiveam:is (equal "integer" (gethash "datatype" (gethash "object" fact))))))
        (fiveam:is (equal "common" (gethash "newRarityDefault" fc)))
        (fiveam:is (equal "5" (gethash "newWeightDefault" fc)))
        (fiveam:is (equal "" (gethash "newEntityErr" fc)) "Empty-facts entity creation produces no error")
        (let ((ncalls (coerce (gethash "frameNewCalls" fc) 'list)))
          (fiveam:is (= 1 (length ncalls)))
          (fiveam:is (equal "mutate" (gethash "tool" (first ncalls))))
          (let ((pl (gethash "payload" (first ncalls))))
            (fiveam:is (= 0 (length (gethash "facts" pl))))
            (fiveam:is (equal "empty-blade" (gethash "slug" (elt (gethash "entities" pl) 0))))))

        ;; 6. JTMS disabled justifications, mnemonics, & selective Unjustify
        (fiveam:is-true (gethash "f1In" js))
        (fiveam:is (equal "j-enabled" (gethash "f1SupportId" js)))
        (fiveam:is (equal "source:doc:manual.md" (gethash "f1SupportMnemonic" js)))
        (fiveam:is (null (gethash "f4In" js)) "Fact with only disabled justification is OUT")
        (fiveam:is-true (gethash "disabledFlag" js))
        (fiveam:is (equal "legacy-weight-rule" (gethash "disabledMnemonic" js)))
        (fiveam:is (= 2 (gethash "rowCount" jd)))
        (fiveam:is-true (gethash "disabledHasClass" jd))
        (fiveam:is (equal "disabled" (gethash "disabledBadge" jd)))
        (fiveam:is (equal "legacy-weight-rule" (gethash "disabledMnemonic" jd)))
        (fiveam:is (null (gethash "disabledHasUnjustifyBtn" jd)))
        (fiveam:is-true (gethash "disabledReasonShown" jd))
        (fiveam:is (equal "active support" (gethash "enabledBadge" jd)))
        (fiveam:is (equal "source:doc:manual.md" (gethash "enabledMnemonic" jd)))
        (fiveam:is-true (gethash "enabledHasUnjustifyBtn" jd))
        (let ((ucalls (coerce (gethash "jtmsUnjustifyCalls" res) 'list)))
          (fiveam:is (= 1 (length ucalls)))
          (fiveam:is (equal "unjustify" (gethash "tool" (first ucalls))))
          (fiveam:is (equal "j-enabled" (gethash "jid" (first ucalls))))
          (fiveam:is (equal "bad source citation" (gethash "reason" (first ucalls))))
          (fiveam:is (= 3 (gethash "expected_version" (gethash "opts" (first ucalls)))))))))

;;; Wave B UI + Wave C1 Statice Browser Ergonomics tests

(defparameter *ui-waveb-wavec1-harness* "
const fs = require('fs'), vm = require('vm');
const [dir] = process.argv.slice(1);

class FakeNode {
  constructor() { this.childNodes = []; this.parentNode = null; }
  get firstChild() { return this.childNodes[0] || null; }
  appendChild(c) {
    if (c.parentNode) c.parentNode.removeChild(c);
    c.parentNode = this;
    this.childNodes.push(c);
    return c;
  }
  removeChild(c) {
    const i = this.childNodes.indexOf(c);
    if (i >= 0) { this.childNodes.splice(i, 1); c.parentNode = null; }
    return c;
  }
  contains(node) {
    let cur = node;
    while (cur) { if (cur === this) return true; cur = cur.parentNode; }
    return false;
  }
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
    this.type = '';
    this.name = '';
    this._listeners = {};
    this.offsetWidth = 320;
    this.offsetHeight = 180;
    this.classList = {
      add: (...cs) => { const set = new Set((this.attrs['class'] || '').split(/\\s+/).filter(Boolean)); cs.forEach(c => set.add(c)); this.attrs['class'] = Array.from(set).join(' '); },
      remove: (...cs) => { const set = new Set((this.attrs['class'] || '').split(/\\s+/).filter(Boolean)); cs.forEach(c => set.delete(c)); this.attrs['class'] = Array.from(set).join(' '); },
      toggle: (c, on) => { const has = this.classList.contains(c); const next = on === undefined ? !has : !!on; if (next) this.classList.add(c); else this.classList.remove(c); return next; },
      contains: c => (this.attrs['class'] || '').split(/\\s+/).includes(c)
    };
  }
  setAttribute(k, v) {
    this.attrs[k] = String(v);
    if (k === 'type') this.type = String(v);
    if (k === 'name') this.name = String(v);
    if (k === 'value') this.value = String(v);
  }
  getAttribute(k) { return k in this.attrs ? this.attrs[k] : null; }
  removeAttribute(k) { delete this.attrs[k]; }
  addEventListener(ev, fn) { (this._listeners[ev] = this._listeners[ev] || []).push(fn); }
  removeEventListener(ev, fn) { this._listeners[ev] = (this._listeners[ev] || []).filter(f => f !== fn); }
  fire(ev, detail) {
    const e = Object.assign({target: this, currentTarget: this, preventDefault: () => {}, stopPropagation: () => {}}, detail || {});
    (this._listeners[ev] || []).slice().forEach(fn => fn(e));
    return e;
  }
  click(detail) {
    if (this.tagName === 'A' && this.attrs.href) globalThis.__downloadedUrls.push(this.attrs.href);
    this.fire('click', detail);
    if (this.type === 'submit' && this.parentNode) {
      let cur = this.parentNode;
      while (cur && cur.tagName !== 'FORM') cur = cur.parentNode;
      if (cur) cur.fire('submit');
    }
  }
  focus() { globalThis.document.activeElement = this; }
  select() {}
  scrollIntoView() {}
  getBoundingClientRect() { return {width: 800, height: 600, left: 40, top: 80, right: 840, bottom: 100}; }
  closest(sel) {
    let cur = this;
    while (cur && cur.tagName) {
      if (sel.startsWith('.') && cur.classList.contains(sel.slice(1))) return cur;
      if (sel.startsWith('[') && sel.endsWith(']')) {
        const attr = sel.slice(1, -1);
        if (cur.getAttribute && cur.getAttribute(attr) !== null) return cur;
      }
      cur = cur.parentNode;
    }
    return null;
  }
  get className() { return this.attrs['class'] || ''; }
  set className(v) { this.attrs['class'] = String(v); }
  walk(fn) { fn(this); this.childNodes.forEach(c => { if (c.walk) c.walk(fn); }); }
  findAll(pred) { const out = []; this.walk(el => { if (pred(el)) out.push(el); }); return out; }
  matchesSimple(sel) {
    const parts = sel.split('.');
    const tag = parts[0];
    const classes = parts.slice(1);
    if (tag && tag.startsWith('#')) { if (this.attrs.id !== tag.slice(1)) return false; }
    else if (tag && this.tagName !== tag.toUpperCase()) return false;
    return classes.every(c => this.classList.contains(c));
  }
  querySelectorAll(sel) {
    if (sel.includes(',')) {
      const parts = sel.split(',').map(s => s.trim());
      const seen = new Set(), out = [];
      parts.forEach(p => this.querySelectorAll(p).forEach(el => { if (!seen.has(el)) { seen.add(el); out.push(el); } }));
      return out;
    }
    const chain = sel.trim().split(/\\s+/);
    let roots = [this];
    for (let i = 0; i < chain.length; i++) {
      const token = chain[i];
      const next = [];
      const seen = new Set();
      roots.forEach(r => r.findAll(el => el !== r && el.matchesSimple(token)).forEach(el => { if (!seen.has(el)) { seen.add(el); next.push(el); } }));
      if (i === 0 && this.matchesSimple(token) && !seen.has(this)) next.unshift(this);
      roots = next;
    }
    return roots;
  }
  querySelector(sel) { return this.querySelectorAll(sel)[0] || null; }
}

const docListeners = {};
const lsMap = new Map([['cart.agent', 'human:tester'], ['cart.theme', 'neutral']]);
globalThis.__downloadedUrls = [];
globalThis.Node = FakeNode;
globalThis.localStorage = {
  getItem: k => lsMap.has(k) ? lsMap.get(k) : null,
  setItem: (k, v) => lsMap.set(k, String(v)),
  removeItem: k => lsMap.delete(k)
};
const bodyEl = new FakeEl('body');
const docEl = new FakeEl('html');
docEl.appendChild(bodyEl);
globalThis.document = {
  documentElement: docEl,
  body: bodyEl,
  activeElement: bodyEl,
  createElement: tag => new FakeEl(tag),
  createElementNS: (_ns, tag) => new FakeEl(tag),
  createTextNode: s => new FakeText(s),
  getElementById: id => docEl.findAll(el => el.attrs && el.attrs.id === id)[0] || null,
  querySelector: sel => docEl.querySelector(sel),
  querySelectorAll: sel => docEl.querySelectorAll(sel),
  contains: node => docEl.contains(node),
  addEventListener: (ev, fn) => { (docListeners[ev] = docListeners[ev] || []).push(fn); },
  removeEventListener: (ev, fn) => { docListeners[ev] = (docListeners[ev] || []).filter(f => f !== fn); },
  fire: (ev, detail) => {
    const e = Object.assign({target: globalThis.document.activeElement || bodyEl, preventDefault: () => {}, stopPropagation: () => {}}, detail || {});
    (docListeners[ev] || []).slice().forEach(fn => fn(e));
    return e;
  }
};
globalThis.window = globalThis;
globalThis.innerWidth = 1280;
globalThis.innerHeight = 800;
globalThis.location = {hash: '', search: '', pathname: '/ui', origin: 'http://localhost'};
globalThis.history = {pushState: (_s, _t, h) => { globalThis.location.hash = h; }, replaceState: (_s, _t, h) => { globalThis.location.hash = h; }};
globalThis.addEventListener = () => {};
globalThis.removeEventListener = () => {};
globalThis.requestAnimationFrame = fn => setTimeout(() => fn(Date.now()), 0);
globalThis.cancelAnimationFrame = id => clearTimeout(id);

let fetchLog = [];
let mockVersion = 3;
let mockExportJsonl = '';
let mockQueryResponse = {bindings: [], total: 0, variables: []};
let mockRulesResponse = null;

globalThis.fetch = function (url, init) {
  const body = init && init.body ? JSON.parse(init.body) : null;
  fetchLog.push({url, method: (init && init.method) || 'GET', body});
  const ok = obj => Promise.resolve({ok: true, status: 200, text: () => Promise.resolve(typeof obj === 'string' ? obj : JSON.stringify(obj))});
  if (url.includes('/api/tools/list_clusters')) return ok({clusters: [{id: 'nh', layer_kind: 'general', gate_status: 'draft', version: mockVersion, imports: []}]});
  if (url.includes('/api/tools/get_gaps')) return ok({findings: [], counts: {}});
  if (url.includes('/export?format=jsonl')) return ok(mockExportJsonl);
  if (url.includes('/api/tools/mutate')) return ok({retracted: [], cascaded: [], fact_ids: ['f-new'], created_entities: [], updated_entities: [], cluster_version: mockVersion + 1, missing_expected_facets: [], frontier_stubs: [], active_contradictions: [], possible_duplicates: []});
  if (url.includes('/api/tools/query')) return ok(mockQueryResponse);
  if (url.includes('/api/tools/list_rules')) return ok({rules: mockRulesResponse || [], total: (mockRulesResponse || []).length});
  if (url.includes('/api/tools/define_rule')) return ok({rule: Object.assign({cluster: body.cluster, name: body.name, direction: body.direction, importance: body.importance, body: body.body, head: body.head, enabled: body.enabled, description: body.description || null}, {}), cluster_version: mockVersion + 1, derived_fact_count: 2});
  if (url.includes('/api/tools/undefine_rule')) return ok({deleted: body.name, cluster_version: mockVersion + 1});
  if (url.includes('/api/tools/explain')) return ok({fact: null, tree: {}, nogoods: []});
  return ok({});
};

for (const f of [
  'core/00-dom.js', 'core/10-api.js', 'core/20-store.js', 'core/30-present.js',
  'core/40-dialogs.js', 'core/42-cmd.js', 'core/45-edit-queue.js', 'core/50-shell.js', 'core/60-palettes.js',
  'lib/layout/attrs.js', 'lib/layout/common.js', 'lib/layout/force.js', 'lib/layout/layered.js',
  'lib/layout/panzoom.js', 'lib/layout/jtms-sim.js', 'lib/query/clauses.js',
  'views/jtms/00-nogoods.js', 'views/jtms/view.js',
  'views/rules/view.js',
  'views/query/00-engine.js', 'views/query/10-presets.js', 'views/query/20-codec-history.js', 'views/query/view.js'
]) {
  vm.runInThisContext(';(function(){' + fs.readFileSync(dir + f, 'utf8') + '\\n})();', {filename: f});
}

(async () => {
  const registeredViews = {};
  Cart.shell.views().forEach(v => { registeredViews[v.id] = v; });

  // =========================================================================
  // 1. Wave B JTMS: OUT-list non-monotonic re-activation, 3-valued UNKNOWN,
  //    OUT-antecedent ¬ badges, nogood culprit Retract, & Reverse arrows (Joshua)
  // =========================================================================
  const jtmsSnap = {
    cluster: {id: 'nh', version: 3, imports: []},
    records: {
      entity: [
        {qid: 'nh#tweety', slug: 'tweety', canonical_name: 'Tweety', meta_kind: 'concept', type: 'animal', is_stub: false},
        {qid: 'nh#paradox', slug: 'paradox', canonical_name: 'Paradox', meta_kind: 'concept', type: 'animal', is_stub: false}
      ],
      fact: [
        {id: 'f-bird', subject: 'nh#tweety', predicate: 'is-bird', status: 'active', source_ref: 'doc:birds', object: {literal: true}},
        {id: 'f-penguin', subject: 'nh#tweety', predicate: 'is-penguin', status: 'active', source_ref: 'doc:birds', object: {literal: true}},
        {id: 'f-flies', subject: 'nh#tweety', predicate: 'can-fly', status: 'active', source_ref: 'rule:default-fly', object: {literal: true}},
        {id: 'f-odd', subject: 'nh#paradox', predicate: 'self-neg', status: 'active', source_ref: 'rule:odd', object: {literal: true}},
        {id: 'f-color-red', subject: 'nh#tweety', predicate: 'color', status: 'disputed', source_ref: 'doc:a', object: {literal: 'red'}},
        {id: 'f-color-blue', subject: 'nh#tweety', predicate: 'color', status: 'disputed', source_ref: 'doc:b', object: {literal: 'blue'}}
      ],
      justification: [
        {id: 'j-bird', fact_id: 'f-bird', support: 'source', antecedents: [], out_antecedents: []},
        {id: 'j-penguin', fact_id: 'f-penguin', support: 'source', antecedents: [], out_antecedents: []},
        {id: 'j-flies', fact_id: 'f-flies', support: 'rule', rule_name: 'default-fly', antecedents: ['f-bird'], out_antecedents: ['f-penguin']},
        {id: 'j-odd', fact_id: 'f-odd', support: 'rule', rule_name: 'odd-cycle', antecedents: [], out_antecedents: ['f-odd']}
      ]
    }
  };
  const jtmsModel = new Cart.store.Model(jtmsSnap, {id: 'nh', layer_kind: 'general', version: 3});
  jtmsModel.setFindings([
    {
      kind: 'single-valued-contradiction',
      severity: 'blocking',
      subjects: ['nh#tweety'],
      detail: {
        predicate: 'color',
        fact_ids: ['f-color-red', 'f-color-blue'],
        culprit_fact_ids: ['f-color-red', 'f-color-blue'],
        nogood_summary: 'Nogood (single-valued:color): retract at least one culprit premise'
      }
    }
  ]);
  Cart.state.model = jtmsModel;

  const J = Cart.lib.layout.jtms;
  const net = J.build(jtmsModel);
  const baseLab = J.label(net);
  const simRetractPenguin = J.simulate(net, ['f-penguin'], baseLab);
  const jtmsSimResult = {
    hasOutAntecedents: net.hasOutAntecedents,
    baseBirdIn: baseLab.in.has('f-bird'),
    basePenguinIn: baseLab.in.has('f-penguin'),
    baseFliesIn: baseLab.in.has('f-flies'),
    baseFliesLabel: baseLab.labels.get('f-flies'),
    baseOddLabel: baseLab.labels.get('f-odd'),
    afterFliesIn: simRetractPenguin.after.in.has('f-flies'),
    reactivated: simRetractPenguin.reactivated,
    fliesStateAfter: simRetractPenguin.state('f-flies')
  };

  // Mount JTMS view on f-flies and inspect OUT-antecedent edge, ¬ badge, culprit retract, and Reverse arrows toggle
  const origUntell = Cart.cmd.untell;
  const untellSpy = [];
  Cart.cmd.untell = (c, fid, reason, opts) => { untellSpy.push({c, fid, reason, opts}); return Promise.resolve({retracted: fid, cascaded: []}); };

  const jtmsEl = new FakeEl('div');
  const jtmsMounted = registeredViews.jtms.mount(jtmsEl, {
    cluster: 'nh', model: jtmsModel, mode: 'general', focus: {obj: jtmsModel.facts.get('f-flies'), type: 'fact'},
    isEnabled: () => true, navigate: () => {}, setFocus: () => {}, refresh: () => {}, api: Cart.api
  });
  await new Promise(r => setTimeout(r, 30));
  const negEdges = jtmsEl.querySelectorAll('.je-neg');
  const negBadges = jtmsEl.querySelectorAll('.jneg-badge');
  const negBadgeText = negBadges.map(b => b.textContent);
  const forwardReverseAttr = jtmsEl.querySelector('.jtmsview').getAttribute('data-reverse');
  const culpritBtn = jtmsEl.querySelector('.jbtn-retract-culprit');
  const nogoodText = jtmsEl.querySelector('.jnogoods') ? jtmsEl.querySelector('.jnogoods').textContent : '';
  if (culpritBtn) culpritBtn.click();
  // Toggle Reverse arrows (Joshua)
  const revChk = jtmsEl.querySelector('.jreverse-chk');
  revChk.checked = true;
  revChk.fire('change');
  await new Promise(r => setTimeout(r, 30));
  const reversedAttr = jtmsEl.querySelector('.jtmsview').getAttribute('data-reverse');
  const reversedEdgeCount = jtmsEl.querySelectorAll('.je').length;
  jtmsMounted.unmount();
  Cart.cmd.untell = origUntell;

  // =========================================================================
  // 2. New Rules View (order: 68): listing, body->head, match counts, Define & Undefine
  // =========================================================================
  const rulesSnap = {
    cluster: {id: 'nh', version: 4, imports: []},
    records: {
      entity: [
        {qid: 'nh#silver-mail', slug: 'silver-mail', canonical_name: 'Silver Dragon Scale Mail', meta_kind: 'concept', type: 'armor', is_stub: false},
        {qid: 'nh#reflection', slug: 'reflection', canonical_name: 'Reflection', meta_kind: 'concept', type: 'intrinsic', is_stub: false},
        {qid: 'nh#breath-ray', slug: 'breath-ray', canonical_name: 'Breath Ray', meta_kind: 'concept', type: 'attack', is_stub: false}
      ],
      fact: [
        {id: 'f-g1', subject: 'nh#silver-mail', predicate: 'grants-intrinsic', status: 'active', object: {entity: 'nh#reflection'}},
        {id: 'f-b1', subject: 'nh#reflection', predicate: 'blocks-attack', status: 'active', object: {entity: 'nh#breath-ray'}},
        {id: 'f-p1', subject: 'nh#silver-mail', predicate: 'protects-against', status: 'active', object: {entity: 'nh#breath-ray'}}
      ],
      justification: [
        {id: 'j-p1', fact_id: 'f-p1', support: 'rule', rule_name: 'armor-protects', antecedents: ['f-g1', 'f-b1']}
      ],
      rule: [
        {
          cluster: 'nh', name: 'armor-protects', direction: 'forward', importance: 10, enabled: true,
          description: 'Armor protects against attacks blocked by its intrinsic',
          body: [{subject: '?armor', predicate: 'grants-intrinsic', object: '?i'}, {subject: '?i', predicate: 'blocks-attack', object: '?atk'}],
          head: {subject: '?armor', predicate: 'protects-against', object: '?atk'}
        },
        {
          cluster: 'nh', name: 'lazy-guard', direction: 'backward', importance: 5, enabled: false,
          body: {subject: '?x', predicate: 'grants-intrinsic', object: '?y'},
          head: {subject: '?x', predicate: 'has-trait', object: '?y'}
        }
      ]
    }
  };
  const rulesModel = new Cart.store.Model(rulesSnap, {id: 'nh', layer_kind: 'general', version: 4});
  mockRulesResponse = rulesSnap.records.rule.slice();
  fetchLog = [];
  const rulesEl = new FakeEl('div');
  const rulesMounted = registeredViews.rules.mount(rulesEl, {
    cluster: 'nh', model: rulesModel, mode: 'general', focus: null,
    isEnabled: () => true, navigate: () => {}, setFocus: () => {}, refresh: () => {}, api: Cart.api
  });
  await new Promise(r => setImmediate(r));
  const ruleCards = rulesEl.querySelectorAll('.rule-card');
  const armorCard = ruleCards.find(c => c.getAttribute('data-rule-name') === 'armor-protects');
  const rulesRenderChecks = {
    viewOrder: registeredViews.rules.order,
    cardCount: ruleCards.length,
    armorHasForwardDir: !!(armorCard && armorCard.querySelector('.dir-forward')),
    armorText: armorCard ? armorCard.textContent : '',
    armorMatchesText: armorCard && armorCard.querySelector('.rule-matches') ? armorCard.querySelector('.rule-matches').textContent : '',
    armorDerivedText: armorCard && armorCard.querySelector('.rule-derived') ? armorCard.querySelector('.rule-derived').textContent : ''
  };
  // Submit Define Rule form using concise bracket syntax
  rulesEl.querySelector('.rf-name').value = 'new-chain';
  rulesEl.querySelector('.rf-dir').value = 'backward';
  rulesEl.querySelector('.rf-imp').value = '7';
  rulesEl.querySelector('.rf-body').value = '[grants-intrinsic ?a ?i] & [blocks-attack ?i ?atk]';
  rulesEl.querySelector('.rf-head').value = '[shields-from ?a ?atk]';
  rulesEl.querySelector('.rules-form').fire('submit');
  await new Promise(r => setImmediate(r));
  const defineCall = fetchLog.find(c => c.url.includes('/api/tools/define_rule'));
  // Click Undefine on lazy-guard
  const undefBtn = rulesEl.querySelectorAll('.rule-undefine-btn').find(b => b.getAttribute('data-rule-name') === 'lazy-guard');
  if (undefBtn) undefBtn.click();
  await new Promise(r => setImmediate(r));
  const undefCall = fetchLog.find(c => c.url.includes('/api/tools/undefine_rule'));
  rulesMounted.unmount();

  // =========================================================================
  // 3. Query View: Queries history (15 cap), C-n/C-p & j/k stepper, Pattern (?var) mode
  // =========================================================================
  Cart.queryView.clearHistory('nh');
  const queryFocusLog = [];
  const queryNavLog = [];
  const qEl = new FakeEl('div');
  const qMounted = registeredViews.query.mount(qEl, {
    cluster: 'nh', model: rulesModel, mode: 'general', focus: null, hashQuery: '',
    isEnabled: () => true,
    navigate: (v, obj, type) => queryNavLog.push({v, obj, type}),
    setFocus: (obj, type) => queryFocusLog.push({obj, type}),
    setHashQuery: () => {},
    api: Cart.api
  });
  // Initial query recorded in history; run another filter (type = armor) so history has 2 chips
  const typeSel = qEl.querySelector('.q-type-sel');
  typeSel.value = 'armor';
  typeSel.fire('change');
  const histChipsAfterType = qEl.querySelectorAll('.q-hist-chip');
  // Click back to the older history chip (All entities) to restore 3 rows instantly
  const allChip = histChipsAfterType.find(c => c.textContent.includes('All entities'));
  if (allChip) allChip.click();
  const rowsAfterRestore = qEl.querySelectorAll('tbody tr').length;

  // Test Ctrl-N / Ctrl-P and j/k candidate stepping driving ctx.setFocus(qid, 'entity')
  const firstRowQid = qEl.querySelectorAll('tbody tr')[0].getAttribute('data-qid');
  const secondRowQid = qEl.querySelectorAll('tbody tr')[1].getAttribute('data-qid');
  document.fire('keydown', {key: 'n', ctrlKey: true});
  const afterCtrlN = qEl.querySelector('tbody tr.q-cursor').getAttribute('data-qid');
  document.fire('keydown', {key: 'p', ctrlKey: true});
  const afterCtrlP = qEl.querySelector('tbody tr.q-cursor').getAttribute('data-qid');
  const tableWrap = qEl.querySelector('.q-table-wrap');
  tableWrap.focus();
  tableWrap.fire('keydown', {key: 'j'});
  const afterJ = qEl.querySelector('tbody tr.q-cursor').getAttribute('data-qid');
  tableWrap.fire('keydown', {key: 'k'});
  const afterK = qEl.querySelector('tbody tr.q-cursor').getAttribute('data-qid');

  // Test history cap of 15 entries
  for (let i = 0; i < 20; i++) {
    Cart.queryView.recordHistory('nh', {mode: 'faceted', key: 'k' + i, label: 'q' + i, count: i, spec: {type: '', search: 'q' + i, clauses: []}});
  }
  const histCappedLen = Cart.queryView.getHistory('nh').length;

  // Test Pattern (?var) mode with bracket syntax + include_proofs=true + Explain jump to JTMS
  mockQueryResponse = {
    variables: ['?armor', '?i', '?atk'],
    total: 1,
    bindings: [
      {
        '?armor': 'nh#silver-mail',
        '?i': 'nh#reflection',
        '?atk': 'nh#breath-ray',
        _proof: {fact_ids: ['f-g1', 'f-b1'], steps: [{fact_id: 'f-g1'}, {fact_id: 'f-b1'}]}
      }
    ]
  };
  fetchLog = [];
  const patBtn = qEl.querySelectorAll('.q-mode-btn').find(b => b.getAttribute('data-mode') === 'pattern');
  patBtn.click();
  qEl.querySelector('.q-pat-input').value = '[grants-intrinsic ?armor ?i] & [blocks-attack ?i ?atk]';
  qEl.querySelector('.q-pat-run').click();
  await new Promise(r => setImmediate(r));
  const patQueryCall = fetchLog.find(c => c.url.includes('/api/tools/query'));
  const patPresCount = qEl.querySelectorAll('.q-pat-table .pres-entity').length;
  const explainBtn = qEl.querySelector('.q-explain-btn');
  if (explainBtn) explainBtn.click();
  qMounted.unmount();

  // =========================================================================
  // 4. Statice Browser 3-Way End Edits Conflict Resolution
  // =========================================================================
  const makeSnapJsonl = (ver, weightVal, colorVal, noteVal) => [
    JSON.stringify({record: 'cluster', id: 'nh', version: ver, imports: []}),
    JSON.stringify({record: 'entity', qid: 'nh#sword', slug: 'sword', canonical_name: 'Sword', meta_kind: 'concept', type: 'weapon', is_stub: false}),
    JSON.stringify({record: 'predicate-def', cluster: 'nh', slug: 'weight', cardinality: 'single', value_kind: 'literal', literal_datatype: 'integer'}),
    JSON.stringify({record: 'predicate-def', cluster: 'nh', slug: 'color', cardinality: 'single', value_kind: 'literal', literal_datatype: 'string'}),
    JSON.stringify({record: 'predicate-def', cluster: 'nh', slug: 'note', cardinality: 'single', value_kind: 'literal', literal_datatype: 'string'}),
    JSON.stringify({record: 'fact', id: 'fw-' + ver, subject: 'nh#sword', predicate: 'weight', status: 'active', object: {literal: weightVal, datatype: 'integer'}}),
    JSON.stringify({record: 'fact', id: 'fc-' + ver, subject: 'nh#sword', predicate: 'color', status: 'active', object: {literal: colorVal, datatype: 'string'}}),
    JSON.stringify({record: 'fact', id: 'fn-' + ver, subject: 'nh#sword', predicate: 'note', status: 'active', object: {literal: noteVal, datatype: 'string'}})
  ].join('\\n');

  // Load base v3
  mockVersion = 3;
  mockExportJsonl = makeSnapJsonl(3, 10, 'iron', 'base-note');
  Cart.store.invalidate('nh');
  const baseM = await Cart.store.cluster('nh');

  // Begin Edits and queue changes to weight (10 -> 20) and color (iron -> gold), leaving note untouched
  Cart.cmd.queue.begin();
  await Cart.cmd.untell('nh', 'fw-3', 'change weight');
  await Cart.cmd.tell('nh', [{subject: 'nh#sword', predicate: 'weight', object: {literal: 20, datatype: 'integer'}}]);
  await Cart.cmd.untell('nh', 'fc-3', 'change color');
  await Cart.cmd.tell('nh', [{subject: 'nh#sword', predicate: 'color', object: {literal: 'gold', datatype: 'string'}}]);

  // Simulate concurrent server update to v5: weight=15, color=silver, note=concurrent-note
  mockVersion = 5;
  mockExportJsonl = makeSnapJsonl(5, 15, 'silver', 'concurrent-note');
  const freshSnap = Cart.api.parseJsonl(mockExportJsonl);
  const freshM = new Cart.store.Model(freshSnap, {id: 'nh', layer_kind: 'general', version: 5});

  const cNone = Cart.cmd.conflictsFor('nh', baseM, freshM, 'none');
  const cChanged = Cart.cmd.conflictsFor('nh', baseM, freshM, 'changed');
  const cAll = Cart.cmd.conflictsFor('nh', baseM, freshM, 'all');

  // Test Difference Action = abort: preserves queue, sends 0 mutate calls
  fetchLog = [];
  Cart.cmd.queue.setComparePolicy('changed');
  Cart.cmd.queue.setDifferenceAction('abort');
  const abortRes = await Cart.cmd.queue.end();
  const abortMutateCalls = fetchLog.filter(c => c.url.includes('/api/tools/mutate')).length;
  const abortQueueKept = Cart.cmd.queue.isOpen() && Cart.cmd.queue.size() === 4;

  // Test Difference Action = query: render modal, pick Old for weight, Current for color, Proposed for note (with All), commit against v5!
  fetchLog = [];
  Cart.cmd.queue.setComparePolicy('all');
  Cart.cmd.queue.setDifferenceAction('query');
  const endPromise = Cart.cmd.queue.end();
  await new Promise(r => setTimeout(r, 15));
  const crDlg = document.querySelector('.cr-dialog');
  const crRows = crDlg ? crDlg.querySelectorAll('.cr-row') : [];
  // weight -> old, color -> current, note -> current (default for untouched)
  const weightRow = crRows.find(r => r.getAttribute('data-predicate') === 'weight');
  const colorRow = crRows.find(r => r.getAttribute('data-predicate') === 'color');
  const noteRow = crRows.find(r => r.getAttribute('data-predicate') === 'note');
  // Also let's test Proposed on color? Let's pick Old on weight, Current on color, Old on note? Even better:
  // pick Old on weight (restores 10), Current on note (keeps concurrent-note), Proposed on color (applies gold)!
  const wOld = weightRow.querySelector('.cr-radio-old'); wOld.checked = true; wOld.fire('change');
  const cProp = colorRow.querySelector('.cr-radio-proposed'); cProp.checked = true; cProp.fire('change');
  const nCur = noteRow.querySelector('.cr-radio-current'); nCur.checked = true; nCur.fire('change');
  crDlg.querySelector('.cr-commit').click();
  await endPromise;
  const resolvedMutate = fetchLog.find(c => c.url.includes('/api/tools/mutate'));
  Cart.cmd.queue.setComparePolicy('changed');
  Cart.cmd.queue.setDifferenceAction('query');

  // =========================================================================
  // 5. Middle-Click 'Describe Predicate' Transient Typeout (Space & Esc dismiss)
  // =========================================================================
  const richPredSnap = {
    cluster: {id: 'nh', version: 5, imports: []},
    records: {
      entity: [{qid: 'nh#sword', slug: 'sword', canonical_name: 'Sword', meta_kind: 'concept', type: 'weapon', is_stub: false}],
      'predicate-def': [{
        cluster: 'nh', slug: 'rarity', cardinality: 'single', value_kind: 'literal', literal_datatype: 'string',
        domain_types: ['weapon'], range_types: [], allowed_values: ['common', 'rare', 'legendary'],
        inverse: 'rarity-of', unique: false, read_only: true, description: 'Rarity tier of an item'
      }],
      fact: [{id: 'fr1', subject: 'nh#sword', predicate: 'rarity', status: 'active', object: {literal: 'rare'}}]
    }
  };
  Cart.state.model = new Cart.store.Model(richPredSnap, {id: 'nh', layer_kind: 'general', version: 5});
  const predEl = Cart.present('rarity', 'predicate');
  bodyEl.appendChild(predEl);
  Cart.presentation.gesture(predEl, 'middle');
  const typeoutOpen1 = Cart.presentation.isTypeoutOpen();
  const typeoutEl1 = document.querySelector('.typeout');
  const typeoutText = typeoutEl1 ? typeoutEl1.textContent : '';
  // Dismiss with Space
  document.fire('keydown', {key: ' ', code: 'Space'});
  const typeoutAfterSpace = Cart.presentation.isTypeoutOpen();
  // Re-open and dismiss with Escape
  Cart.presentation.gesture(predEl, 'middle');
  const typeoutOpen2 = Cart.presentation.isTypeoutOpen();
  document.fire('keydown', {key: 'Escape'});
  const typeoutAfterEsc = Cart.presentation.isTypeoutOpen();

  // =========================================================================
  // 6. Global ':' Command Palette
  // =========================================================================
  Cart.state.clusterId = 'nh';
  Cart.state.info = {id: 'nh', layer_kind: 'general', version: 5, gate_status: 'draft'};
  const allCmdNames = Cart.shell.buildCommands().map(c => c.name);
  const cpEl = Cart.shell.openCommandPalette();
  const cpInput = cpEl.querySelector('.cp-input');
  cpInput.value = 'Export Statice';
  cpInput.fire('input');
  const staticeFiltered = cpEl.querySelectorAll('.cp-item').map(x => x.getAttribute('data-cmd-id'));
  cpInput.fire('keydown', {key: 'Enter'});
  const cpClosedAfterRun = !document.querySelector('.cp-backdrop');

  // Invoke Export Joshua & Toggle Theme & Begin Edits via command palette
  Cart.shell.openCommandPalette();
  const cpIn2 = document.querySelector('.cp-input');
  cpIn2.value = 'Export Joshua'; cpIn2.fire('input'); cpIn2.fire('keydown', {key: 'Enter'});

  const themeBefore = localStorage.getItem('cart.theme');
  Cart.shell.openCommandPalette();
  const cpIn3 = document.querySelector('.cp-input');
  cpIn3.value = 'Toggle Theme'; cpIn3.fire('input'); cpIn3.fire('keydown', {key: 'Enter'});
  const themeAfter = localStorage.getItem('cart.theme');

  Cart.shell.openCommandPalette();
  const cpIn4 = document.querySelector('.cp-input');
  cpIn4.value = 'Begin Edits'; cpIn4.fire('input'); cpIn4.fire('keydown', {key: 'Enter'});
  const editingAfterCmd = Cart.cmd.queue.isOpen();
  Cart.cmd.queue.abort();

  console.log(JSON.stringify({
    jtmsSimResult,
    jtmsView: {
      negEdgeCount: negEdges.length,
      negBadgeCount: negBadges.length,
      negBadgeText,
      forwardReverseAttr,
      reversedAttr,
      reversedEdgeCount,
      nogoodHasSummary: nogoodText.includes('Nogood (single-valued:color)'),
      culpritRetractCalls: untellSpy
    },
    rulesRenderChecks,
    defineCall: defineCall ? {url: defineCall.url, body: defineCall.body} : null,
    undefCall: undefCall ? {url: undefCall.url, body: undefCall.body} : null,
    queryChecks: {
      histCountBeforeCap: histChipsAfterType.length,
      rowsAfterRestore,
      firstRowQid,
      secondRowQid,
      afterCtrlN,
      afterCtrlP,
      afterJ,
      afterK,
      focusLogLen: queryFocusLog.length,
      lastFocusQids: queryFocusLog.slice(-4).map(x => x.obj),
      histCappedLen,
      patQueryCall: patQueryCall ? {url: patQueryCall.url, body: patQueryCall.body} : null,
      patPresCount,
      queryNavLog
    },
    conflictChecks: {
      cNoneLen: cNone.length,
      cChangedPreds: cChanged.map(r => r.predicate).sort(),
      cAllPreds: cAll.map(r => r.predicate).sort(),
      abortAborted: !!(abortRes && abortRes.aborted),
      abortMutateCalls,
      abortQueueKept,
      crRowCount: crRows.length,
      resolvedMutate: resolvedMutate ? {url: resolvedMutate.url, body: resolvedMutate.body} : null
    },
    typeoutChecks: {
      typeoutOpen1,
      typeoutAfterSpace,
      typeoutOpen2,
      typeoutAfterEsc,
      hasCardinality: typeoutText.includes('single'),
      hasValueKind: typeoutText.includes('literal'),
      hasDatatype: typeoutText.includes('string'),
      hasDomain: typeoutText.includes('weapon'),
      hasAllowed: typeoutText.includes('legendary'),
      hasInverse: typeoutText.includes('rarity-of'),
      hasReadOnly: typeoutText.includes('read_only') && typeoutText.includes('true'),
      hasDescription: typeoutText.includes('Rarity tier of an item')
    },
    paletteChecks: {
      hasBeginEdits: allCmdNames.includes('Begin Edits'),
      hasEndEdits: allCmdNames.includes('End Edits'),
      hasAbortEdits: allCmdNames.includes('Abort Edits'),
      hasRefresh: allCmdNames.includes('Refresh'),
      hasExportJsonl: allCmdNames.includes('Export JSONL'),
      hasExportStatice: allCmdNames.includes('Export Statice'),
      hasExportJoshua: allCmdNames.includes('Export Joshua'),
      hasToggleTheme: allCmdNames.includes('Toggle Theme'),
      hasSwitchRules: allCmdNames.includes('Switch View: Rules'),
      hasSwitchQuery: allCmdNames.includes('Switch View: Query'),
      staticeFiltered,
      cpClosedAfterRun,
      downloadedUrls: globalThis.__downloadedUrls,
      themeBefore,
      themeAfter,
      editingAfterCmd
    }
  }));
  process.exit(0);
})().catch(e => { console.error(e); process.exit(1); });
")

(fiveam:test ui-waveb-and-wavec1-statice-ergonomics
  (if (not (ui-node))
      (fiveam:skip "node is not installed; Wave B & Wave C1 UI not checked")
      (let* ((root (namestring (ui-source-root)))
             (res (parse-json (uiop:run-program (list "node" "-e" *ui-waveb-wavec1-harness* root)
                                                :output :string :error-output :string)))
             (js (gethash "jtmsSimResult" res))
             (jv (gethash "jtmsView" res))
             (rc (gethash "rulesRenderChecks" res))
             (qc (gethash "queryChecks" res))
             (cc (gethash "conflictChecks" res))
             (tc (gethash "typeoutChecks" res))
             (pc (gethash "paletteChecks" res)))
        ;; 1. Wave B JTMS sim + view
        (fiveam:is-true (gethash "hasOutAntecedents" js))
        (fiveam:is-true (gethash "baseBirdIn" js))
        (fiveam:is-true (gethash "basePenguinIn" js))
        (fiveam:is (null (gethash "baseFliesIn" js)) "flies is OUT while exception penguin is IN")
        (fiveam:is (equal "out" (gethash "baseFliesLabel" js)))
        (fiveam:is (equal "unknown" (gethash "baseOddLabel" js)) "odd negative cycle labels as unknown")
        (fiveam:is-true (gethash "afterFliesIn" js) "retracting exception penguin re-activates flies IN")
        (fiveam:is (equal '("f-flies") (coerce (gethash "reactivated" js) 'list)))
        (fiveam:is (equal "reactivated" (gethash "fliesStateAfter" js)))
        (fiveam:is (>= (gethash "negEdgeCount" jv) 1))
        (fiveam:is (>= (gethash "negBadgeCount" jv) 1))
        (fiveam:is (equal '("¬") (coerce (gethash "negBadgeText" jv) 'list)))
        (fiveam:is (equal "false" (gethash "forwardReverseAttr" jv)))
        (fiveam:is (equal "true" (gethash "reversedAttr" jv)))
        (fiveam:is (>= (gethash "reversedEdgeCount" jv) 2))
        (fiveam:is-true (gethash "nogoodHasSummary" jv))
        (let ((rcalls (coerce (gethash "culpritRetractCalls" jv) 'list)))
          (fiveam:is (= 1 (length rcalls)))
          (fiveam:is (equal "f-color-red" (gethash "fid" (first rcalls)))))

        ;; 2. Rules view
        (fiveam:is (= 68 (gethash "viewOrder" rc)))
        (fiveam:is (= 2 (gethash "cardCount" rc)))
        (fiveam:is-true (gethash "armorHasForwardDir" rc))
        (fiveam:is (search "grants-intrinsic" (gethash "armorText" rc)))
        (fiveam:is (search "→" (gethash "armorText" rc)))
        (fiveam:is (equal "1 match" (gethash "armorMatchesText" rc)))
        (fiveam:is (equal "1 derived" (gethash "armorDerivedText" rc)))
        (let ((dc (gethash "defineCall" res))
              (uc (gethash "undefCall" res)))
          (fiveam:is-true dc)
          (fiveam:is (search "/api/tools/define_rule?mode=general" (gethash "url" dc)))
          (fiveam:is (equal "new-chain" (gethash "name" (gethash "body" dc))))
          (fiveam:is (equal "backward" (gethash "direction" (gethash "body" dc))))
          (fiveam:is (= 7 (gethash "importance" (gethash "body" dc))))
          (fiveam:is (= 2 (length (gethash "body" (gethash "body" dc)))))
          (fiveam:is (equal "shields-from" (gethash "predicate" (gethash "head" (gethash "body" dc)))))
          (fiveam:is-true uc)
          (fiveam:is (search "/api/tools/undefine_rule?mode=general" (gethash "url" uc)))
          (fiveam:is (equal "lazy-guard" (gethash "name" (gethash "body" uc)))))

        ;; 3. Query history, C-n/C-p & j/k stepper, Pattern (?var) mode
        (fiveam:is (= 2 (gethash "histCountBeforeCap" qc)))
        (fiveam:is (= 3 (gethash "rowsAfterRestore" qc)))
        (fiveam:is (equal (gethash "secondRowQid" qc) (gethash "afterCtrlN" qc)))
        (fiveam:is (equal (gethash "firstRowQid" qc) (gethash "afterCtrlP" qc)))
        (fiveam:is (equal (gethash "secondRowQid" qc) (gethash "afterJ" qc)))
        (fiveam:is (equal (gethash "firstRowQid" qc) (gethash "afterK" qc)))
        (fiveam:is (= 4 (gethash "focusLogLen" qc)))
        (fiveam:is (= 15 (gethash "histCappedLen" qc)))
        (let ((pq (gethash "patQueryCall" qc)))
          (fiveam:is-true pq)
          (fiveam:is (search "/api/tools/query?mode=general" (gethash "url" pq)))
          (fiveam:is-true (gethash "include_proofs" (gethash "body" pq)))
          (fiveam:is (= 2 (length (gethash "clauses" (gethash "body" pq))))))
        (fiveam:is (= 3 (gethash "patPresCount" qc)))
        (let ((navs (coerce (gethash "queryNavLog" qc) 'list)))
          (fiveam:is (= 1 (length navs)))
          (fiveam:is (equal "jtms" (gethash "v" (first navs))))
          (fiveam:is (equal "fact" (gethash "type" (first navs)))))

        ;; 4. Statice 3-way End Edits conflict resolution
        (fiveam:is (= 0 (gethash "cNoneLen" cc)))
        (fiveam:is (equal '("color" "weight") (coerce (gethash "cChangedPreds" cc) 'list)))
        (fiveam:is (equal '("color" "note" "weight") (coerce (gethash "cAllPreds" cc) 'list)))
        (fiveam:is-true (gethash "abortAborted" cc))
        (fiveam:is (= 0 (gethash "abortMutateCalls" cc)))
        (fiveam:is-true (gethash "abortQueueKept" cc))
        (fiveam:is (= 3 (gethash "crRowCount" cc)))
        (let* ((rm (gethash "resolvedMutate" cc))
               (mb (and rm (gethash "body" rm))))
          (fiveam:is-true rm)
          (fiveam:is (= 5 (gethash "expected_version" mb)) "commits cleanly against fresh expected_version=5")
          ;; weight restored to Old (10), color applied Proposed ('gold'), note kept Current (untouched)
          (let ((facts (coerce (gethash "facts" mb) 'list))
                (untells (coerce (gethash "untells" mb) 'list)))
            (fiveam:is (= 2 (length facts)))
            (fiveam:is (= 2 (length untells)))
            (fiveam:is-true (find-if (lambda (f) (and (equal "weight" (gethash "predicate" f))
                                                      (= 10 (gethash "literal" (gethash "object" f))))) facts))
            (fiveam:is-true (find-if (lambda (f) (and (equal "color" (gethash "predicate" f))
                                                      (equal "gold" (gethash "literal" (gethash "object" f))))) facts))
            (fiveam:is (null (find-if (lambda (f) (equal "note" (gethash "predicate" f))) facts)))
            (fiveam:is-true (find-if (lambda (u) (equal "fw-5" (gethash "fact_id" u))) untells))
            (fiveam:is-true (find-if (lambda (u) (equal "fc-5" (gethash "fact_id" u))) untells))))

        ;; 5. Middle-click Describe Predicate transient typeout
        (fiveam:is-true (gethash "typeoutOpen1" tc))
        (fiveam:is (null (gethash "typeoutAfterSpace" tc)) "Space dismisses transient typeout")
        (fiveam:is-true (gethash "typeoutOpen2" tc))
        (fiveam:is (null (gethash "typeoutAfterEsc" tc)) "Escape dismisses transient typeout")
        (fiveam:is-true (gethash "hasCardinality" tc))
        (fiveam:is-true (gethash "hasValueKind" tc))
        (fiveam:is-true (gethash "hasDatatype" tc))
        (fiveam:is-true (gethash "hasDomain" tc))
        (fiveam:is-true (gethash "hasAllowed" tc))
        (fiveam:is-true (gethash "hasInverse" tc))
        (fiveam:is-true (gethash "hasReadOnly" tc))
        (fiveam:is-true (gethash "hasDescription" tc))

        ;; 6. Global ':' Command Palette
        (fiveam:is-true (gethash "hasBeginEdits" pc))
        (fiveam:is-true (gethash "hasEndEdits" pc))
        (fiveam:is-true (gethash "hasAbortEdits" pc))
        (fiveam:is-true (gethash "hasRefresh" pc))
        (fiveam:is-true (gethash "hasExportJsonl" pc))
        (fiveam:is-true (gethash "hasExportStatice" pc))
        (fiveam:is-true (gethash "hasExportJoshua" pc))
        (fiveam:is-true (gethash "hasToggleTheme" pc))
        (fiveam:is-true (gethash "hasSwitchRules" pc))
        (fiveam:is-true (gethash "hasSwitchQuery" pc))
        (fiveam:is (equal '("export-statice") (coerce (gethash "staticeFiltered" pc) 'list)))
        (fiveam:is-true (gethash "cpClosedAfterRun" pc))
        (let ((dls (coerce (gethash "downloadedUrls" pc) 'list)))
          (fiveam:is (member "/api/clusters/nh/export?format=statice" dls :test #'string=))
          (fiveam:is (member "/api/clusters/nh/export?format=joshua" dls :test #'string=)))
        (fiveam:is (equal "neutral" (gethash "themeBefore" pc)))
        (fiveam:is (equal "genera" (gethash "themeAfter" pc)))
        (fiveam:is-true (gethash "editingAfterCmd" pc)))))

;;; Phase 1D UI Bug Fixes & Listener/CSS Hygiene Regressions

(fiveam:test ui-phase1d-css-meta-badges
  (let* ((base (fourth (find "ui/core/base.css" gw::*ui-assets* :key #'first :test #'string=)))
         (genera (fourth (find "ui/core/theme-genera.css" gw::*ui-assets* :key #'first :test #'string=)))
         (dark-pos (search "@media (prefers-color-scheme:dark)" base))
         (dark-end (and dark-pos (search "}}" base :start2 dark-pos)))
         (dark-block (and dark-pos dark-end (subseq base dark-pos (+ dark-end 2)))))
    (fiveam:is-true dark-block "base.css has dark media query")
    (dolist (var '("--meta-lifecycle-state:" "--meta-scenario:" "--meta-component:"))
      (fiveam:is (search var dark-block) "dark Neutral defines ~A" var))
    (fiveam:is (not (search "html[data-theme^=genera] .pill,html[data-theme^=genera] .meta{border-radius:0;color:var(--g-fg)" genera))
               "theme-genera.css does not flatten .meta to monochrome")
    (dolist (cls '("meta-concept" "meta-relation" "meta-invariant" "meta-operation"
                   "meta-lifecycle-state" "meta-scenario" "meta-component" "meta-stub" "meta-general"))
      (fiveam:is (search (format nil "html[data-theme^=genera] .~A{" cls) genera)
                 "theme-genera.css preserves semantic accent for .~A" cls))))

(defparameter *ui-phase1d-harness* "
const fs = require('fs'), vm = require('vm');
const [dir] = process.argv.slice(1);

class FakeNode {
  constructor() { this.childNodes = []; this.parentNode = null; }
  get firstChild() { return this.childNodes[0] || null; }
  appendChild(c) {
    if (c.parentNode) c.parentNode.removeChild(c);
    c.parentNode = this;
    this.childNodes.push(c);
    return c;
  }
  insertBefore(c, ref) {
    if (c.parentNode) c.parentNode.removeChild(c);
    c.parentNode = this;
    const i = ref ? this.childNodes.indexOf(ref) : -1;
    if (i >= 0) this.childNodes.splice(i, 0, c);
    else this.childNodes.push(c);
    return c;
  }
  removeChild(c) {
    const i = this.childNodes.indexOf(c);
    if (i >= 0) { this.childNodes.splice(i, 1); c.parentNode = null; }
    return c;
  }
  contains(node) {
    let cur = node;
    while (cur) { if (cur === this) return true; cur = cur.parentNode; }
    return false;
  }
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
    this.type = '';
    this.name = '';
    this._listeners = {};
    this.offsetWidth = 320;
    this.offsetHeight = 180;
    this.classList = {
      add: (...cs) => { const set = new Set((this.attrs['class'] || '').split(/\\s+/).filter(Boolean)); cs.forEach(c => set.add(c)); this.attrs['class'] = Array.from(set).join(' '); },
      remove: (...cs) => { const set = new Set((this.attrs['class'] || '').split(/\\s+/).filter(Boolean)); cs.forEach(c => set.delete(c)); this.attrs['class'] = Array.from(set).join(' '); },
      toggle: (c, on) => { const has = this.classList.contains(c); const next = on === undefined ? !has : !!on; if (next) this.classList.add(c); else this.classList.remove(c); return next; },
      contains: c => (this.attrs['class'] || '').split(/\\s+/).includes(c)
    };
  }
  setAttribute(k, v) {
    this.attrs[k] = String(v);
    if (k === 'type') this.type = String(v);
    if (k === 'name') this.name = String(v);
    if (k === 'value') this.value = String(v);
  }
  getAttribute(k) { return k in this.attrs ? this.attrs[k] : null; }
  removeAttribute(k) { delete this.attrs[k]; }
  addEventListener(ev, fn) { (this._listeners[ev] = this._listeners[ev] || []).push(fn); }
  removeEventListener(ev, fn) { this._listeners[ev] = (this._listeners[ev] || []).filter(f => f !== fn); }
  fire(ev, detail) {
    const e = Object.assign({
      target: this,
      currentTarget: this,
      defaultPrevented: false,
      _stopped: false,
      preventDefault() { this.defaultPrevented = true; },
      stopPropagation() { this._stopped = true; }
    }, detail || {});
    let cur = this;
    while (cur && !e._stopped) {
      e.currentTarget = cur;
      if (cur._listeners && cur._listeners[ev]) {
        cur._listeners[ev].slice().forEach(fn => fn(e));
      }
      cur = detail && detail.bubbles === false ? null : cur.parentNode;
    }
    if (!e._stopped && !(detail && detail.bubbles === false)) {
      e.currentTarget = globalThis.document;
      (docListeners[ev] || []).slice().forEach(fn => fn(e));
    }
    return e;
  }
  click(detail) {
    if (this.tagName === 'A' && this.attrs.href) globalThis.__downloadedUrls.push(this.attrs.href);
    this.fire('click', Object.assign({bubbles: false}, detail || {}));
  }
  focus() { globalThis.document.activeElement = this; }
  select() {}
  scrollIntoView() {}
  getBoundingClientRect() { return {width: 800, height: 600, left: 40, top: 80, right: 840, bottom: 100}; }
  closest(sel) {
    let cur = this;
    while (cur && cur.tagName) {
      if (sel.startsWith('.') && cur.classList.contains(sel.slice(1))) return cur;
      if (sel.startsWith('[') && sel.endsWith(']')) {
        const attr = sel.slice(1, -1);
        if (cur.getAttribute && cur.getAttribute(attr) !== null) return cur;
      }
      cur = cur.parentNode;
    }
    return null;
  }
  get className() { return this.attrs['class'] || ''; }
  set className(v) { this.attrs['class'] = String(v); }
  walk(fn) { fn(this); this.childNodes.forEach(c => { if (c.walk) c.walk(fn); }); }
  findAll(pred) { const out = []; this.walk(el => { if (pred(el)) out.push(el); }); return out; }
  matchesSimple(sel) {
    const attrMatch = sel.match(/^([^\\[]*)\\[([^=\\]]+)(?:=\"([^\"]*)\")?\\]$/);
    if (attrMatch) {
      if (attrMatch[1] && !this.matchesSimple(attrMatch[1])) return false;
      const v = this.getAttribute(attrMatch[2]);
      return attrMatch[3] === undefined ? v !== null : v === attrMatch[3];
    }
    const parts = sel.split('.');
    const tag = parts[0];
    const classes = parts.slice(1);
    if (tag && tag.startsWith('#')) { if (this.attrs.id !== tag.slice(1)) return false; }
    else if (tag && this.tagName !== tag.toUpperCase()) return false;
    return classes.every(c => this.classList.contains(c));
  }
  querySelectorAll(sel) {
    if (sel.includes(',')) {
      const parts = sel.split(',').map(s => s.trim());
      const seen = new Set(), out = [];
      parts.forEach(p => this.querySelectorAll(p).forEach(el => { if (!seen.has(el)) { seen.add(el); out.push(el); } }));
      return out;
    }
    const chain = sel.trim().split(/\\s+/);
    let roots = [this];
    for (let i = 0; i < chain.length; i++) {
      const token = chain[i];
      const next = [];
      const seen = new Set();
      roots.forEach(r => r.findAll(el => el !== r && el.matchesSimple(token)).forEach(el => { if (!seen.has(el)) { seen.add(el); next.push(el); } }));
      if (i === 0 && this.matchesSimple(token) && !seen.has(this)) next.unshift(this);
      roots = next;
    }
    return roots;
  }
  querySelector(sel) { return this.querySelectorAll(sel)[0] || null; }
}

const docListeners = {};
const lsMap = new Map([['cart.agent', 'human:tester'], ['cart.theme', 'neutral']]);
globalThis.__downloadedUrls = [];
globalThis.Node = FakeNode;
globalThis.localStorage = {
  getItem: k => lsMap.has(k) ? lsMap.get(k) : null,
  setItem: (k, v) => lsMap.set(k, String(v)),
  removeItem: k => lsMap.delete(k)
};
const bodyEl = new FakeEl('body');
const docEl = new FakeEl('html');
docEl.appendChild(bodyEl);
globalThis.document = {
  documentElement: docEl,
  body: bodyEl,
  activeElement: bodyEl,
  createElement: tag => new FakeEl(tag),
  createElementNS: (_ns, tag) => new FakeEl(tag),
  createTextNode: s => new FakeText(s),
  getElementById: id => docEl.findAll(el => el.attrs && el.attrs.id === id)[0] || null,
  querySelector: sel => docEl.querySelector(sel),
  querySelectorAll: sel => docEl.querySelectorAll(sel),
  contains: node => docEl.contains(node),
  addEventListener: (ev, fn) => { (docListeners[ev] = docListeners[ev] || []).push(fn); },
  removeEventListener: (ev, fn) => { docListeners[ev] = (docListeners[ev] || []).filter(f => f !== fn); },
  fire: (ev, detail) => {
    const e = Object.assign({target: globalThis.document.activeElement || bodyEl, preventDefault() {}, stopPropagation() {}}, detail || {});
    (docListeners[ev] || []).slice().forEach(fn => fn(e));
    return e;
  }
};
globalThis.window = globalThis;
globalThis.innerWidth = 1280;
globalThis.innerHeight = 800;
globalThis.location = {hash: '#split/jtms/inspector/c1', search: '', pathname: '/ui', origin: 'http://localhost'};
globalThis.history = {pushState: (_s, _t, h) => { globalThis.location.hash = h; }, replaceState: (_s, _t, h) => { globalThis.location.hash = h; }};
globalThis.addEventListener = () => {};
globalThis.removeEventListener = () => {};

let rafSeq = 0;
const rafCallbacks = new Map();
const cancelledRafs = [];
globalThis.requestAnimationFrame = fn => { const id = ++rafSeq; rafCallbacks.set(id, fn); return id; };
globalThis.cancelAnimationFrame = id => { cancelledRafs.push(id); rafCallbacks.delete(id); };

let mockFindings = [];
let mockJsonlLines = [
  JSON.stringify({record: 'cluster', id: 'c1', layer_kind: 'general', gate_status: 'draft', version: 1, imports: []}),
  JSON.stringify({record: 'entity', qid: 'c1#a', slug: 'a', canonical_name: 'Alpha', meta_kind: 'concept', type: 'item', is_stub: false}),
  JSON.stringify({record: 'entity', qid: 'c1#b', slug: 'b', canonical_name: 'Beta', meta_kind: 'concept', type: 'item', is_stub: false}),
  JSON.stringify({record: 'fact', id: 'f1', subject: 'c1#a', predicate: 'rel', status: 'active', object: {entity: 'c1#b'}})
];
let pendingGapsResolve = null;

globalThis.fetch = function (url) {
  const ok = obj => Promise.resolve({ok: true, status: 200, text: () => Promise.resolve(typeof obj === 'string' ? obj : JSON.stringify(obj))});
  if (url.includes('/api/tools/list_clusters')) return ok({clusters: [{id: 'c1', layer_kind: 'general', gate_status: 'draft', version: 1, imports: []}]});
  if (url.includes('/export?format=jsonl')) return ok(mockJsonlLines.join('\\n'));
  if (url.includes('/api/tools/get_gaps')) {
    return new Promise(resolve => {
      pendingGapsResolve = () => resolve({ok: true, status: 200, text: () => Promise.resolve(JSON.stringify({findings: mockFindings, counts: {}}))});
    });
  }
  return ok({});
};

const load = rel => vm.runInThisContext(';(function(){' + fs.readFileSync(dir + rel, 'utf8') + '\\n})();', {filename: rel});
for (const f of [
  'core/00-dom.js', 'core/10-api.js', 'core/20-store.js', 'core/30-present.js',
  'core/40-dialogs.js', 'core/42-cmd.js', 'core/45-edit-queue.js', 'core/50-shell.js', 'core/60-palettes.js',
  'lib/forms/schema-slots.js', 'lib/forms/widgets.js',
  'lib/layout/common.js', 'lib/layout/export.js', 'lib/layout/force.js', 'lib/layout/panzoom.js',
  'lib/layout/attrs.js', 'lib/layout/relations.js', 'lib/layout/relprose.js',
  'lib/layout/layered.js', 'lib/layout/jtms-sim.js', 'lib/query/clauses.js',
  'views/cards/view.js', 'views/miller/view.js',
  'views/query/00-engine.js', 'views/query/10-presets.js', 'views/query/20-codec-history.js', 'views/query/view.js',
  'views/clusters/view.js', 'views/compass/view.js', 'views/wiki/view.js'
]) load(f);

const tick = () => new Promise(r => setTimeout(r, 15));

(async () => {
  // Register stub jtms & no-refresh test views for shell lifecycle checks
  let jtmsRefreshCount = 0;
  let jtmsLastFindingsLen = -1;
  Cart.registerView({
    id: 'jtms', label: 'JTMS', order: 84, needs: ['jsonl'],
    mount: function (_el, ctx) {
      jtmsLastFindingsLen = (ctx.model && ctx.model.findings) ? ctx.model.findings.length : 0;
      return {
        refresh: function (nm) {
          jtmsRefreshCount++;
          jtmsLastFindingsLen = (nm && nm.findings) ? nm.findings.length : 0;
        }
      };
    }
  });
  let noRefUnmounts = 0;
  let noRefMounts = 0;
  Cart.registerView({
    id: 'inspector', label: 'Inspector', order: 60, needs: ['jsonl'],
    mount: function () {
      noRefMounts++;
      return { unmount: function () { noRefUnmounts++; } };
    }
  });

  // Start shell on #split/jtms+inspector/c1 (installs document keydown listener & store subscription)
  Cart.shell.start();
  await tick();

  // 1 & 2a. FINDINGS_VIEWS includes jtms, and findings remount calls unmount() for views without refresh
  const mountsBeforeFindings = noRefMounts;
  const unmountsBeforeFindings = noRefUnmounts;
  mockFindings = [{kind: 'single-valued-contradiction', severity: 'blocking', subjects: ['c1#a'], detail: {predicate: 'color', fact_ids: ['f1']}}];
  if (pendingGapsResolve) { pendingGapsResolve(); pendingGapsResolve = null; }
  await tick();
  const jtmsFindingsRefreshed = jtmsRefreshCount >= 1 && jtmsLastFindingsLen === 1;
  const findingsRemountUnmounted = (noRefUnmounts > unmountsBeforeFindings) && (noRefMounts > mountsBeforeFindings);

  // 2b. refreshAll() remount calls unmount() for views without refresh in a split with a refreshable view
  const unmountsBeforeRefreshAll = noRefUnmounts;
  const mountsBeforeRefreshAll = noRefMounts;
  Cart.shell.refresh();
  await new Promise(r => setTimeout(r, 90));
  if (pendingGapsResolve) { pendingGapsResolve(); pendingGapsResolve = null; }
  await tick();
  const refreshAllRemountUnmounted = (noRefUnmounts > unmountsBeforeRefreshAll) && (noRefMounts > mountsBeforeRefreshAll);

  // 3. enabledViews filtering in buildCommands + Export TriG
  localStorage.setItem('cart.views', JSON.stringify({off: ['cards']}));
  const cmdsWithCardsOff = Cart.shell.buildCommands();
  const cardsExcluded = !cmdsWithCardsOff.some(c => c.id === 'view:cards');
  const queryIncluded = cmdsWithCardsOff.some(c => c.id === 'view:query');
  const trigCmd = cmdsWithCardsOff.find(c => c.id === 'export-trig');
  globalThis.__downloadedUrls = [];
  if (trigCmd) trigCmd.run();
  const trigDownloaded = globalThis.__downloadedUrls.includes('/api/clusters/c1/export?format=trig');
  localStorage.removeItem('cart.views');

  // 4. openQuickJump closes Command Palette (no stacked backdrops)
  Cart.shell.openCommandPalette();
  const cpOpenBeforeQj = !!document.querySelector('.cp-backdrop');
  Cart.shell.openQuickJump();
  const cpClosedByQj = !document.querySelector('.cp-backdrop');
  const qjOpenAfterQj = !!document.querySelector('.qj-backdrop');
  Cart.shell.closeQuickJump(false);

  // 5. Command Palette Ctrl-N / Ctrl-P does NOT leak into Query candidate stepper
  const qModel = new Cart.store.Model({
    cluster: {id: 'c1', version: 1, imports: []},
    records: {
      entity: [
        {qid: 'c1#a', slug: 'a', canonical_name: 'Alpha', meta_kind: 'concept', type: 'item', is_stub: false},
        {qid: 'c1#b', slug: 'b', canonical_name: 'Beta', meta_kind: 'concept', type: 'item', is_stub: false},
        {qid: 'c1#c', slug: 'c', canonical_name: 'Gamma', meta_kind: 'concept', type: 'item', is_stub: false}
      ],
      fact: []
    }
  }, {id: 'c1', layer_kind: 'general', version: 1});
  const qEl = document.createElement('div');
  bodyEl.appendChild(qEl);
  let queryFocusCount = 0;
  const qMounted = Cart.shell.views().find(v => v.id === 'query').mount(qEl, {
    view: 'query', cluster: 'c1', info: {id: 'c1', layer_kind: 'general', version: 1},
    model: qModel, mode: 'general', hashQuery: '', selection: new Set(),
    store: Cart.store, api: Cart.api, present: Cart.present, dom: Cart.dom, cmd: Cart.cmd,
    navigate() {}, setFocus() { queryFocusCount++; }, setHashQuery() {}, select() {}, onSelection() {}, isEnabled: () => true
  });
  const cpEl = Cart.shell.openCommandPalette();
  const cpInput = cpEl.querySelector('.cp-input');
  const activeBefore = cpEl.querySelector('.cp-item.active').getAttribute('data-cmd-id');
  const evDown = cpInput.fire('keydown', {key: 'n', ctrlKey: true});
  const activeAfterDown = cpEl.querySelector('.cp-item.active').getAttribute('data-cmd-id');
  const evUp = cpInput.fire('keydown', {key: 'p', ctrlKey: true});
  const activeAfterUp = cpEl.querySelector('.cp-item.active').getAttribute('data-cmd-id');
  const cpCtrlNStopped = evDown._stopped && evUp._stopped;
  const cpCtrlNChangedItem = activeAfterDown !== activeBefore && activeAfterUp === activeBefore;
  const queryUnaffectedByCp = queryFocusCount === 0;
  Cart.shell.closeCommandPalette(false);
  qMounted.unmount();

  // 6. Miller '/' shortcut focuses Miller filter without opening Quick-Jump
  const mEl = document.createElement('div');
  bodyEl.appendChild(mEl);
  const mMounted = Cart.shell.views().find(v => v.id === 'miller').mount(mEl, {
    view: 'miller', cluster: 'c1', info: {id: 'c1', layer_kind: 'general', version: 1},
    model: qModel, mode: 'general', hashQuery: '', selection: new Set(),
    store: {clusters: () => Promise.resolve([{id: 'c1', layer_kind: 'general', version: 1}])},
    api: Cart.api, present: Cart.present, dom: Cart.dom, cmd: Cart.cmd,
    navigate() {}, setFocus() {}, setHashQuery() {}, select() {}, onSelection() {}, isEnabled: () => true
  });
  const mColBody = mEl.querySelector('.mcol-body');
  const mFilter = mEl.querySelector('input[type=\"search\"]');
  mColBody.focus();
  const slashEv = mColBody.fire('keydown', {key: '/'});
  const millerSlashStopped = slashEv._stopped;
  const millerFilterFocused = document.activeElement === mFilter;
  const qjNotOpenedByMiller = !document.querySelector('.qj-backdrop');
  mMounted.unmount();

  // 7. Cards deduped incoming count (no negative '-N more') + quickAssertBar accept cleanup
  const cardFacts = [];
  for (let i = 1; i <= 4; i++) cardFacts.push({id: 'f1-' + i, subject: 'c1#src1', predicate: 'p' + i, status: 'active', object: {entity: 'c1#target'}});
  for (let i = 1; i <= 3; i++) cardFacts.push({id: 'f2-' + i, subject: 'c1#src2', predicate: 'q' + i, status: 'active', object: {entity: 'c1#target'}});
  const cardEntities = [
    {qid: 'c1#target', slug: 'target', canonical_name: 'TargetTwo', meta_kind: 'concept', type: 'item', is_stub: false},
    {qid: 'c1#src1', slug: 'src1', canonical_name: 'Src1', meta_kind: 'concept', type: 'item', is_stub: false},
    {qid: 'c1#src2', slug: 'src2', canonical_name: 'Src2', meta_kind: 'concept', type: 'item', is_stub: false},
    {qid: 'c1#many', slug: 'many', canonical_name: 'TargetMany', meta_kind: 'concept', type: 'item', is_stub: false}
  ];
  for (let i = 1; i <= 8; i++) {
    cardEntities.push({qid: 'c1#m' + i, slug: 'm' + i, canonical_name: 'M' + i, meta_kind: 'concept', type: 'item', is_stub: false});
    cardFacts.push({id: 'fm-' + i, subject: 'c1#m' + i, predicate: 'refs', status: 'active', object: {entity: 'c1#many'}});
  }
  const cModel = new Cart.store.Model({cluster: {id: 'c1', version: 1, imports: []}, records: {entity: cardEntities, fact: cardFacts}}, {id: 'c1', layer_kind: 'general', version: 1});
  const cEl = document.createElement('div');
  bodyEl.appendChild(cEl);
  const cMounted = Cart.shell.views().find(v => v.id === 'cards').mount(cEl, {
    view: 'cards', cluster: 'c1', info: {id: 'c1', layer_kind: 'general', version: 1},
    model: cModel, mode: 'general', hashQuery: '', selection: new Set(),
    store: Cart.store, api: Cart.api, present: Cart.present, dom: Cart.dom, cmd: Cart.cmd,
    navigate() {}, setFocus() {}, setHashQuery() {}, select() {}, onSelection() {}, isEnabled: () => true
  });
  const targetCard = cEl.querySelector('.ecard[data-qid=\"c1#target\"]');
  const manyCard = cEl.querySelector('.ecard[data-qid=\"c1#many\"]');
  const targetLinksText = targetCard ? (targetCard.querySelector('.links') || {}).textContent || '' : '';
  const manyLinksText = manyCard ? (manyCard.querySelector('.links') || {}).textContent || '' : '';
  // Accept cleanup on re-render and unmount
  const pickBtn = targetCard.querySelectorAll('.qa button').find(b => b.textContent === 'pick');
  pickBtn.click();
  const acceptActiveAfterPick = !!Cart.context.top();
  cMounted.refresh(cModel);
  const acceptClearedOnRefresh = !Cart.context.top();
  const pickBtn2 = cEl.querySelector('.ecard[data-qid=\"c1#target\"]').querySelectorAll('.qa button').find(b => b.textContent === 'pick');
  pickBtn2.click();
  const acceptActiveBeforeUnmount = !!Cart.context.top();
  cMounted.unmount();
  const acceptClearedOnUnmount = !Cart.context.top();

  // 8. Clusters view: async unmount guard + TriG/JSONL/Statice/Joshua export links
  const clEl = document.createElement('div');
  let resolveClustersDeferred;
  const clMounted1 = Cart.shell.views().find(v => v.id === 'clusters').mount(clEl, {
    view: 'clusters', cluster: 'c1', info: null, model: null, mode: 'general', selection: new Set(),
    store: {clusters: () => new Promise(r => { resolveClustersDeferred = r; })},
    api: Cart.api, present: Cart.present, dom: Cart.dom, cmd: Cart.cmd,
    navigate() {}, setFocus() {}, select() {}, onSelection() {}, isEnabled: () => true
  });
  clMounted1.unmount();
  resolveClustersDeferred([{id: 'stale', layer_kind: 'general', gate_status: 'draft', version: 1, imports: []}]);
  await tick();
  const clustersIgnoredAfterUnmount = !clEl.textContent.includes('stale');

  const clEl2 = document.createElement('div');
  const clMounted2 = Cart.shell.views().find(v => v.id === 'clusters').mount(clEl2, {
    view: 'clusters', cluster: 'c1', info: null, model: null, mode: 'general', selection: new Set(),
    store: {clusters: () => Promise.resolve([{id: 'c1', layer_kind: 'general', gate_status: 'draft', version: 1, imports: []}])},
    api: Cart.api, present: Cart.present, dom: Cart.dom, cmd: Cart.cmd,
    navigate() {}, setFocus() {}, select() {}, onSelection() {}, isEnabled: () => true
  });
  await tick();
  const clusterExportHrefs = clEl2.querySelectorAll('a').map(a => a.getAttribute('href'));
  clMounted2.unmount();

  // 9. Compass datalist refresh + RAF cancellation on unmount
  const cmpEl = document.createElement('div');
  bodyEl.appendChild(cmpEl);
  const cmpModel1 = new Cart.store.Model({
    cluster: {id: 'c1', version: 1, imports: []},
    records: {entity: [{qid: 'c1#a', slug: 'a', canonical_name: 'Alpha', meta_kind: 'concept', type: 'item', is_stub: false}], fact: []}
  }, {id: 'c1', layer_kind: 'general', version: 1});
  const cmpModel2 = new Cart.store.Model({
    cluster: {id: 'c1', version: 2, imports: []},
    records: {entity: [
      {qid: 'c1#a', slug: 'a', canonical_name: 'Alpha', meta_kind: 'concept', type: 'item', is_stub: false},
      {qid: 'c1#z', slug: 'z', canonical_name: 'Zeta', meta_kind: 'concept', type: 'item', is_stub: false}
    ], fact: []}
  }, {id: 'c1', layer_kind: 'general', version: 2});
  const cancelledBeforeCompass = cancelledRafs.length;
  const cmpMounted = Cart.shell.views().find(v => v.id === 'compass').mount(cmpEl, {
    view: 'compass', cluster: 'c1', info: {id: 'c1', layer_kind: 'general', version: 1},
    model: cmpModel1, mode: 'general', hashQuery: '', selection: new Set(),
    store: Cart.store, api: Cart.api, present: Cart.present, dom: Cart.dom, cmd: Cart.cmd,
    navigate() {}, setFocus() {}, setHashQuery() {}, select() {}, onSelection() {}, isEnabled: () => true
  });
  const dlOptsBefore = cmpEl.querySelectorAll('datalist')[0].querySelectorAll('option').map(o => o.value);
  cmpMounted.refresh(cmpModel2);
  const dlOptsAfter = cmpEl.querySelectorAll('datalist')[0].querySelectorAll('option').map(o => o.value);
  cmpMounted.unmount();
  const compassCancelledRaf = cancelledRafs.length > cancelledBeforeCompass;

  // 10. Wiki unmount cancels deferred focus timer
  const wEl = document.createElement('div');
  bodyEl.appendChild(wEl);
  let wikiJumpedAfterUnmount = false;
  const origScroll = FakeEl.prototype.scrollIntoView;
  FakeEl.prototype.scrollIntoView = function () { wikiJumpedAfterUnmount = true; };
  const wMounted = Cart.shell.views().find(v => v.id === 'wiki').mount(wEl, {
    view: 'wiki', cluster: 'c1', info: {id: 'c1', layer_kind: 'general', version: 1},
    model: cmpModel1, mode: 'general', focus: {obj: 'c1#a', type: 'entity'}, hashQuery: '', selection: new Set(),
    store: Cart.store, api: Cart.api, present: Cart.present, dom: Cart.dom, cmd: Cart.cmd,
    navigate() {}, setFocus() {}, setHashQuery() {}, select() {}, onSelection() {}, isEnabled: () => true
  });
  wMounted.unmount();
  await tick();
  FakeEl.prototype.scrollIntoView = origScroll;
  const wikiFocusTimerCancelled = !wikiJumpedAfterUnmount;

  console.log(JSON.stringify({
    jtmsFindingsRefreshed,
    findingsRemountUnmounted,
    refreshAllRemountUnmounted,
    cardsExcluded,
    queryIncluded,
    trigDownloaded,
    cpOpenBeforeQj,
    cpClosedByQj,
    qjOpenAfterQj,
    cpCtrlNStopped,
    cpCtrlNChangedItem,
    queryUnaffectedByCp,
    millerSlashStopped,
    millerFilterFocused,
    qjNotOpenedByMiller,
    targetLinksNoNegativeMore: !targetLinksText.includes('more') && !targetLinksText.includes('-'),
    manyLinksExactMore: manyLinksText.includes('2 more'),
    acceptActiveAfterPick,
    acceptClearedOnRefresh,
    acceptActiveBeforeUnmount,
    acceptClearedOnUnmount,
    clustersIgnoredAfterUnmount,
    clusterExportHrefs,
    dlOptsBefore,
    dlOptsAfter,
    compassCancelledRaf,
    wikiFocusTimerCancelled
  }));
  process.exit(0);
})().catch(e => { console.error(e); process.exit(1); });
")

(fiveam:test ui-phase1d-fixes-and-hygiene
  (if (not (ui-node))
      (fiveam:skip "node is not installed; Phase 1D UI fixes not checked")
      (let* ((root (namestring (ui-source-root)))
             (res (parse-json (uiop:run-program (list "node" "-e" *ui-phase1d-harness* root)
                                                :output :string :error-output :string))))
        (fiveam:is-true (gethash "jtmsFindingsRefreshed" res) "FINDINGS_VIEWS refreshes jtms on async findings")
        (fiveam:is-true (gethash "findingsRemountUnmounted" res) "onInvalidate findings remount calls unmount()")
        (fiveam:is-true (gethash "refreshAllRemountUnmounted" res) "refreshAll remount calls unmount()")
        (fiveam:is-true (gethash "cardsExcluded" res) "buildCommands excludes disabled views")
        (fiveam:is-true (gethash "queryIncluded" res) "buildCommands includes enabled views")
        (fiveam:is-true (gethash "trigDownloaded" res) "buildCommands includes Export TriG")
        (fiveam:is-true (gethash "cpOpenBeforeQj" res))
        (fiveam:is-true (gethash "cpClosedByQj" res) "openQuickJump closes Command Palette")
        (fiveam:is-true (gethash "qjOpenAfterQj" res))
        (fiveam:is-true (gethash "cpCtrlNStopped" res) "Command Palette C-n/C-p calls stopPropagation")
        (fiveam:is-true (gethash "cpCtrlNChangedItem" res) "Command Palette C-n/C-p navigates commands")
        (fiveam:is-true (gethash "queryUnaffectedByCp" res) "Command Palette C-n/C-p does not leak into Query stepper")
        (fiveam:is-true (gethash "millerSlashStopped" res) "Miller '/' calls stopPropagation")
        (fiveam:is-true (gethash "millerFilterFocused" res) "Miller '/' focuses Miller filter")
        (fiveam:is-true (gethash "qjNotOpenedByMiller" res) "Miller '/' does not open Quick-Jump")
        (fiveam:is-true (gethash "targetLinksNoNegativeMore" res) "Cards incoming count dedupes before checking > 6")
        (fiveam:is-true (gethash "manyLinksExactMore" res) "Cards incoming count shows exact '+N more' for > 6 unique subjects")
        (fiveam:is-true (gethash "acceptActiveAfterPick" res))
        (fiveam:is-true (gethash "acceptClearedOnRefresh" res) "Cards quickAssertBar cleans up accept session on re-render")
        (fiveam:is-true (gethash "acceptActiveBeforeUnmount" res))
        (fiveam:is-true (gethash "acceptClearedOnUnmount" res) "Cards quickAssertBar cleans up accept session on unmount")
        (fiveam:is-true (gethash "clustersIgnoredAfterUnmount" res) "Clusters view ignores async resolution after unmount")
        (let ((hrefs (coerce (gethash "clusterExportHrefs" res) 'list)))
          (dolist (fmt '("trig" "jsonl" "statice" "joshua"))
            (fiveam:is (member (format nil "/api/clusters/c1/export?format=~A" fmt) hrefs :test #'string=)
                       "Clusters export has ~A link" fmt)))
        (fiveam:is (equal '("c1#a") (coerce (gethash "dlOptsBefore" res) 'list)))
        (fiveam:is (equal '("c1#a" "c1#z") (coerce (gethash "dlOptsAfter" res) 'list))
                   "Compass refresh updates datalist options")
        (fiveam:is-true (gethash "compassCancelledRaf" res) "Compass unmount cancels pending RAF")
        (fiveam:is-true (gethash "wikiFocusTimerCancelled" res) "Wiki unmount cancels deferred focus timer"))))

;;; Phase 3 UI Deduplication, Multi-File Views, Monolith Splits & CSS Tokens

(defparameter *ui-phase3-harness* "
const fs = require('fs'), vm = require('vm');
const [dir] = process.argv.slice(1);

class FakeNode {
  constructor() { this.childNodes = []; this.parentNode = null; }
  get firstChild() { return this.childNodes[0] || null; }
  appendChild(c) {
    if (c.parentNode) c.parentNode.removeChild(c);
    c.parentNode = this;
    this.childNodes.push(c);
    return c;
  }
  removeChild(c) {
    const i = this.childNodes.indexOf(c);
    if (i >= 0) this.childNodes.splice(i, 1);
    c.parentNode = null;
    return c;
  }
  remove() { if (this.parentNode) this.parentNode.removeChild(this); }
  get textContent() { return this.childNodes.map(c => c.textContent || '').join(''); }
  set textContent(v) { this.childNodes = [new FakeText(String(v))]; }
}
class FakeText extends FakeNode {
  constructor(s) { super(); this._t = String(s); }
  get textContent() { return this._t; }
  set textContent(v) { this._t = String(v); }
}
class FakeEl extends FakeNode {
  constructor(tag) {
    super();
    this.tagName = String(tag).toUpperCase();
    this.attrs = {}; this.dataset = {}; this.style = {}; this.listeners = {};
    this.className = ''; this.value = ''; this.hidden = false; this.disabled = false;
    this.classList = {
      add: (...cs) => { const s = new Set(this.className.split(/\\s+/).filter(Boolean)); cs.forEach(c => s.add(c)); this.className = [...s].join(' '); },
      remove: (...cs) => { const s = new Set(this.className.split(/\\s+/).filter(Boolean)); cs.forEach(c => s.delete(c)); this.className = [...s].join(' '); },
      toggle: (c, f) => { const has = this.classList.contains(c); const on = f === undefined ? !has : !!f; if (on) this.classList.add(c); else this.classList.remove(c); return on; },
      contains: (c) => this.className.split(/\\s+/).includes(c)
    };
  }
  setAttribute(k, v) { this.attrs[k] = String(v); if (k === 'class') this.className = String(v); }
  getAttribute(k) { return k in this.attrs ? this.attrs[k] : null; }
  addEventListener(ev, fn) { (this.listeners[ev] = this.listeners[ev] || []).push(fn); }
  removeEventListener(ev, fn) { const a = this.listeners[ev]; if (a) { const i = a.indexOf(fn); if (i >= 0) a.splice(i, 1); } }
  focus() { globalThis.document.activeElement = this; }
  select() {}
  scrollIntoView() {}
  querySelectorAll() { return []; }
  querySelector() { return null; }
  closest() { return null; }
  getBoundingClientRect() { return {left: 0, top: 0, width: 600, height: 400, right: 600, bottom: 400}; }
}
const docEl = new FakeEl('html');
const bodyEl = new FakeEl('body');
globalThis.Node = FakeNode;
globalThis.document = {
  documentElement: docEl, body: bodyEl, activeElement: null,
  createElement: t => new FakeEl(t),
  createElementNS: (_ns, t) => new FakeEl(t),
  createTextNode: s => new FakeText(s),
  addEventListener: () => {}, removeEventListener: () => {},
  querySelector: () => null, querySelectorAll: () => []
};
globalThis.window = globalThis;
globalThis.localStorage = {getItem: () => null, setItem: () => {}};
globalThis.location = {hash: '', origin: 'http://localhost:7070', pathname: '/ui', search: ''};
globalThis.history = {pushState: () => {}, replaceState: () => {}};
globalThis.requestAnimationFrame = () => 1;
globalThis.cancelAnimationFrame = () => {};
globalThis.addEventListener = () => {};
globalThis.removeEventListener = () => {};
globalThis.fetch = async () => ({ok: true, status: 200, text: async () => '{}', json: async () => ({})});

const load = rel => vm.runInThisContext(';(function(){' + fs.readFileSync(dir + rel, 'utf8') + '\\n})();', {filename: rel});

// 1. Load core + lib + inspector/wiki/matrix/gaps WITHOUT cards/view.js!
for (const f of [
  'core/00-dom.js', 'core/10-api.js', 'core/20-store.js', 'core/30-present.js',
  'core/40-dialogs.js', 'core/42-cmd.js', 'core/45-edit-queue.js', 'core/50-shell.js', 'core/60-palettes.js',
  'lib/forms/schema-slots.js', 'lib/forms/widgets.js',
  'lib/layout/common.js', 'lib/layout/export.js', 'lib/layout/force.js', 'lib/layout/panzoom.js',
  'lib/layout/attrs.js', 'lib/layout/relations.js', 'lib/layout/relprose.js',
  'lib/layout/layered.js', 'lib/layout/jtms-sim.js', 'lib/query/clauses.js',
  'views/inspector/view.js', 'views/wiki/view.js', 'views/matrix/view.js', 'views/gaps/view.js',
  'views/rules/view.js',
  'views/query/00-engine.js', 'views/query/10-presets.js', 'views/query/20-codec-history.js', 'views/query/view.js',
  'views/graph/00-model.js', 'views/graph/view.js',
  'views/jtms/00-nogoods.js', 'views/jtms/view.js',
  'views/clusters/view.js', 'views/feed/view.js', 'views/compass/view.js', 'views/containment/view.js',
  'views/synthesis-legacy/view.js', 'views/diff/view.js', 'views/miller/view.js', 'views/hierarchy/view.js',
  'views/frame/view.js', 'views/alignment/view.js'
]) load(f);

const relproseWithoutCards = !!(Cart.relprose && typeof Cart.relprose.prose === 'function');
const deadViewsShimRemoved = !Cart.views;

// Now load cards/view.js as well to check all 19 view orders
load('views/cards/view.js');

const views = Cart.shell.views().slice();
const viewIds = views.map(v => v.id);
const viewOrders = views.map(v => v.order);
const uniqueOrders = new Set(viewOrders).size === viewOrders.length;

// 2. Shared clauses parser
const CParse = Cart.lib.query.clauses;
const parsedBracket = CParse.parseClauseInput('[?x is-a concept]\\n[?x contains ?y]');
const parsedPattern = CParse.parsePatternInput('[?e material iron] [?e ac ?a]');
const parsedJson = CParse.parseClauseInput('[[\"?a\", \"uses\", \"?b\"]]');

// 3. Shared Model.prototype helpers
const snap = {
  cluster: {id: 'c1', version: 1, imports: []},
  records: {
    'source-anchor': [
      {id: 'a1', anchor_key: 'src/a.c:10', kind: 'symbol', locator: 'src/a.c:10'}
    ],
    entity: [
      {qid: 'c1#alpha', slug: 'alpha', canonical_name: 'Alpha Widget', meta_kind: 'concept', type: 'widget'},
      {qid: 'c1#beta', slug: 'beta', canonical_name: 'Beta Gadget', meta_kind: 'concept', type: 'gadget'},
      {qid: 'c1#gamma', slug: 'gamma', canonical_name: 'Gamma Widget', meta_kind: 'concept', type: 'widget'},
      {qid: 'c1#rel-owns', slug: 'alpha-owns-beta', canonical_name: 'owns', meta_kind: 'relation', type: 'relation'}
    ],
    fact: [
      {id: 'f1', subject: 'c1#rel-owns', predicate: 'domain', status: 'active', object: {entity: 'c1#alpha'}},
      {id: 'f1b', subject: 'c1#rel-owns', predicate: 'range', status: 'active', object: {entity: 'c1#beta'}},
      {id: 'f1c', subject: 'c1#rel-owns', predicate: 'relation-kind', status: 'active', object: {literal: 'owns'}},
      {id: 'f2', subject: 'c1#alpha', predicate: 'anchored-in', status: 'active', object: {literal: 'src/a.c:10'}}
    ]
  }
};
const m = new Cart.store.Model(snap, {id: 'c1', layer_kind: 'general'});
const tc = m.typeCounts({sort: 'desc'});
const ak = m.anchorKeysFor(['c1#alpha']);
const resolvedSlug = m.resolveRef('alpha');
const resolvedName = m.resolveRef('Beta Gadget');
const resolvedQid = m.resolveRef('c1#gamma');

// 4. gaps/view.js consumes store findings without duplicate get_gaps call
let getGapsCalls = 0;
(async () => {
  const gapsView = views.find(v => v.id === 'gaps');
  const findings = [{kind: 'stub-entity', entity: 'c1#alpha', severity: 'advisory', detail: 'stub'}];
  m.findings = findings;
  m.findingsPromise = Promise.resolve(findings);
  const host = new FakeEl('div');
  const ctx = {
    cluster: {id: 'c1', layer_kind: 'general'},
    model: m,
    store: {
      peek: () => m,
      findings: async () => findings
    },
    api: {
      tool: async (name) => {
        if (name === 'get_gaps') getGapsCalls++;
        return {findings: [], counts: {}};
      }
    },
    present: Cart.present,
    dom: Cart.dom,
    shell: Cart.shell,
    state: {}
  };
  gapsView.mount(host, ctx);
  await new Promise(r => setTimeout(r, 15));

  // 5. queue.subscribe returns unsubscribe function
  let qCalls = 0;
  const unsub = Cart.cmd.queue.subscribe(() => { qCalls++; });
  Cart.cmd.queue.begin();
  const callsBeforeUnsub = qCalls;
  unsub();
  Cart.cmd.queue.abort();
  const callsAfterUnsub = qCalls;

  // 6. Cart.relprose renders cleanly
  const rp = Cart.relprose.prose(m, 'c1#alpha');

  console.log(JSON.stringify({
    relproseWithoutCards,
    deadViewsShimRemoved,
    viewIds,
    uniqueOrders,
    parsedBracketLen: Array.isArray(parsedBracket) ? parsedBracket.length : 0,
    parsedPatternLen: parsedPattern.clauses && parsedPattern.clauses.length,
    parsedJsonLen: Array.isArray(parsedJson) ? parsedJson.length : 0,
    typeCountsTop: tc.types && tc.types[0] && [tc.types[0].type, tc.types[0].count],
    anchorKeys: ak,
    resolvedSlug,
    resolvedName,
    resolvedQid,
    getGapsCalls,
    unsubWorks: typeof unsub === 'function' && callsAfterUnsub === callsBeforeUnsub,
    relproseRendered: !!(rp && rp.lines && rp.lines.length === 1 && rp.node && rp.node.textContent.includes('Owns') && rp.node.textContent.includes('c1#beta'))
  }));
  process.exit(0);
})().catch(e => { console.error(e); process.exit(1); });
")

(fiveam:test ui-phase3-refactors-and-isolation
  (let ((base (fourth (find "ui/core/base.css" gw::*ui-assets* :key #'first :test #'string=)))
        (genera (fourth (find "ui/core/theme-genera.css" gw::*ui-assets* :key #'first :test #'string=))))
    (dolist (tok '("--radius-pill:" "--radius-chip:" "--shadow-pop:" "--border-strong:"))
      (fiveam:is (search tok base) "base.css defines ~A" tok)
      (fiveam:is (search tok genera) "theme-genera.css defines ~A" tok))
    (fiveam:is (not (search ".ragged" genera)) "dead .ragged rule removed from theme-genera.css")
    (fiveam:is (not (search ".av-end .primary::after" genera)) "dead .av-end .primary::after removed"))
  (if (not (ui-node))
      (fiveam:skip "node is not installed; Phase 3 UI refactors not checked")
      (let* ((root (namestring (ui-source-root)))
             (res (parse-json (uiop:run-program (list "node" "-e" *ui-phase3-harness* root)
                                                :output :string :error-output :string))))
        (fiveam:is-true (gethash "relproseWithoutCards" res) "Cart.relprose available when cards/view.js excluded")
        (fiveam:is-true (gethash "deadViewsShimRemoved" res) "dead Cart.views shim removed from lib/layout/common.js")
        (fiveam:is-true (gethash "uniqueOrders" res) "all 19 views have distinct non-colliding order values")
        (fiveam:is (equal '("clusters" "feed" "query" "compass" "gaps" "containment"
                            "synthesis-legacy" "diff" "inspector" "rules" "cards"
                            "graph" "miller" "wiki" "hierarchy" "matrix" "frame"
                            "jtms" "alignment")
                          (coerce (gethash "viewIds" res) 'list))
                   "distinct view orders preserve exact existing tab order")
        (fiveam:is (= 2 (gethash "parsedBracketLen" res)) "shared clauses.js parses multi-line bracket clauses")
        (fiveam:is (= 2 (gethash "parsedPatternLen" res)) "shared clauses.js parses query pattern clauses")
        (fiveam:is (= 1 (gethash "parsedJsonLen" res)) "shared clauses.js parses JSON clauses")
        (fiveam:is (equal '("widget" 2) (coerce (gethash "typeCountsTop" res) 'list))
                   "Model.prototype.typeCounts counts & sorts entity types")
        (fiveam:is (equal '("src/a.c:10") (coerce (gethash "anchorKeys" res) 'list))
                   "Model.prototype.anchorKeysFor extracts source anchors")
        (fiveam:is (equal "c1#alpha" (gethash "resolvedSlug" res)))
        (fiveam:is (equal "c1#beta" (gethash "resolvedName" res)))
        (fiveam:is (equal "c1#gamma" (gethash "resolvedQid" res)))
        (fiveam:is (= 0 (gethash "getGapsCalls" res))
                   "gaps/view.js consumes store findings without duplicate get_gaps fetch")
        (fiveam:is-true (gethash "unsubWorks" res) "edit-queue subscribe returns working unsubscribe function")
        (fiveam:is-true (gethash "relproseRendered" res) "Cart.relprose renders relation prose cleanly"))))
