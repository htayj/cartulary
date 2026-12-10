'use strict';
var d = Cart.dom, h = d.h, A = Cart.api, S = Cart.store;

var VIEW = 'rules';

function formatObjRef(o) {
  if (o === null || o === undefined) return '_';
  if (typeof o === 'string') return o;
  if (typeof o === 'number' || typeof o === 'boolean') return String(o);
  if (typeof o === 'object') {
    if (typeof o.entity === 'string') return o.entity;
    if (o.absent === true) return 'ABSENT';
    if ('literal' in o) return typeof o.literal === 'string' ? JSON.stringify(o.literal) : String(o.literal);
  }
  return JSON.stringify(o);
}

function formatTriple(t) {
  var p = t.predicate || '_';
  var s = t.subject || '_';
  var o = 'object' in t ? formatObjRef(t.object) : '_';
  var extra = t.subject_type ? ' :' + t.subject_type : '';
  return '[' + p + ' ' + s + ' ' + o + extra + ']';
}

function formatClause(c) {
  if (c === null || c === undefined) return '∅';
  if (Array.isArray(c)) return c.map(formatClause).join(' ∧ ');
  if (typeof c !== 'object') return String(c);
  if (c.and) return (Array.isArray(c.and) ? c.and : [c.and]).map(formatClause).join(' ∧ ');
  if (c.or) return '(' + (Array.isArray(c.or) ? c.or : [c.or]).map(formatClause).join(' ∨ ') + ')';
  if (c.not) return '¬(' + formatClause(c.not) + ')';
  if (c.optional) return 'OPTIONAL(' + formatClause(c.optional) + ')';
  if (c.filter || (c.var && c.op)) {
    var f = c.filter || c;
    var val = 'value' in f ? ' ' + formatObjRef(f.value) : '';
    var pred = f.predicate ? '.' + f.predicate : '';
    return 'FILTER(' + f.var + pred + ' ' + f.op + val + ')';
  }
  if (c.type && typeof c.type === 'object') return 'type(' + c.type.var + ', ' + c.type.type + ')';
  if (c.meta_kind && typeof c.meta_kind === 'object') return 'meta_kind(' + c.meta_kind.var + ', ' + c.meta_kind.meta_kind + ')';
  if (c.absent && typeof c.absent === 'object') return 'ABSENT(' + (c.absent.subject || '_') + ' ' + (c.absent.predicate || '_') + ')';
  if ('subject' in c || 'predicate' in c || 'object' in c || 'subject_type' in c) return formatTriple(c);
  return JSON.stringify(c);
}

function formatHead(head) {
  if (!head) return '∅';
  if (Array.isArray(head)) return head.map(formatTriple).join(', ');
  return formatTriple(head);
}

function formatRule(rule) {
  if (!rule) return '';
  return formatClause(rule.body) + ' → ' + formatHead(rule.head);
}

function tokenizeBracket(inner) {
  var toks = [], i = 0, n = inner.length;
  while (i < n) {
    while (i < n && /\s/.test(inner.charAt(i))) i++;
    if (i >= n) break;
    var ch = inner.charAt(i);
    if (ch === '"' || ch === '\'') {
      var q = ch, s = '';
      i++;
      while (i < n && inner.charAt(i) !== q) {
        if (inner.charAt(i) === '\\' && i + 1 < n) { i++; s += inner.charAt(i++); }
        else s += inner.charAt(i++);
      }
      if (i >= n) throw new Error('Unterminated string literal in bracket clause.');
      i++;
      toks.push({quoted: true, value: s});
    } else {
      var start = i;
      while (i < n && !/\s/.test(inner.charAt(i))) i++;
      toks.push({quoted: false, value: inner.slice(start, i)});
    }
  }
  return toks;
}

function parseAtomObject(tok) {
  if (!tok) return '_';
  if (tok.quoted) return {literal: tok.value};
  var v = tok.value;
  if (v === '_' || v.charAt(0) === '?') return v;
  if (v === 'true') return {literal: true};
  if (v === 'false') return {literal: false};
  if (v === 'absent' || v === 'ABSENT') return {absent: true};
  if (/^-?\d+$/.test(v)) return {literal: parseInt(v, 10)};
  if (/^-?\d+\.\d+$/.test(v)) return {literal: parseFloat(v)};
  return v;
}

function parseSingleBracket(inner) {
  var toks = tokenizeBracket(inner);
  if (toks.length < 2) throw new Error('Bracket clause [' + inner + '] needs at least 2 terms.');
  var head = toks[0].value;
  var headLow = head.toLowerCase();
  if (headLow === 'type' && toks.length === 3 && toks[1].value.charAt(0) === '?') {
    return {type: {var: toks[1].value, type: toks[2].value}};
  }
  if ((headLow === 'meta_kind' || headLow === 'meta-kind') && toks.length === 3 && toks[1].value.charAt(0) === '?') {
    return {meta_kind: {var: toks[1].value, meta_kind: toks[2].value}};
  }
  if (headLow === 'absent' && toks.length === 3) {
    return {absent: {subject: toks[1].value, predicate: toks[2].value}};
  }
  if (headLow === 'filter' && toks.length >= 3) {
    var f = {var: toks[1].value, op: toks[2].value};
    if (toks.length >= 4) {
      var fv = parseAtomObject(toks[3]);
      f.value = fv && typeof fv === 'object' && 'literal' in fv ? fv.literal : fv;
    }
    return {filter: f};
  }
  if (head.charAt(0) === '?' && toks.length >= 2 && /^(?:=|!=|<=|>=|<|>|contains|contains-exact|prefix|prefix-exact|present|absent|missing)$/i.test(toks[1].value)) {
    var ff = {var: head, op: toks[1].value};
    if (toks.length >= 3) {
      var v2 = parseAtomObject(toks[2]);
      ff.value = v2 && typeof v2 === 'object' && 'literal' in v2 ? v2.literal : v2;
    }
    return {filter: ff};
  }
  if (toks.length !== 3) throw new Error('Triple clause [' + inner + '] expects [predicate subject object].');
  return {predicate: toks[0].value, subject: toks[1].value, object: parseAtomObject(toks[2])};
}

function parseClauseInput(raw) {
  var text = String(raw || '').trim();
  if (!text) throw new Error('Clause expression cannot be empty.');
  if (text.charAt(0) === '{' || (text.charAt(0) === '[' && /^\[\s*[\{\[]/.test(text))) {
    try { return JSON.parse(text); } catch (e) { throw new Error('Invalid JSON clause: ' + e.message); }
  }
  var clauses = [];
  var orGroups = [];
  var curGroup = [];
  var i = 0, n = text.length;
  var pendingMod = null;
  while (i < n) {
    while (i < n && /[\s,&;]/.test(text.charAt(i))) i++;
    if (i >= n) break;
    var rest = text.slice(i);
    if (/^(?:\||OR\b)/i.test(rest)) {
      if (!curGroup.length) throw new Error('Unexpected OR/| without preceding clause.');
      orGroups.push(curGroup.length === 1 ? curGroup[0] : {and: curGroup});
      curGroup = [];
      i += rest.charAt(0) === '|' ? 1 : 2;
      continue;
    }
    if (/^AND\b/i.test(rest)) { i += 3; continue; }
    if (/^(?:NOT\b|!|¬)/i.test(rest)) {
      pendingMod = 'not';
      i += /^NOT\b/i.test(rest) ? 3 : 1;
      continue;
    }
    if (/^OPTIONAL\b/i.test(rest)) {
      pendingMod = 'optional';
      i += 8;
      continue;
    }
    if (text.charAt(i) !== '[') {
      throw new Error('Expected "[" near "' + rest.slice(0, 24) + '" (use JSON or [predicate subject object]).');
    }
    var end = -1, inStr = null;
    for (var j = i + 1; j < n; j++) {
      var c = text.charAt(j);
      if (inStr) {
        if (c === '\\') { j++; continue; }
        if (c === inStr) inStr = null;
      } else if (c === '"' || c === '\'') {
        inStr = c;
      } else if (c === ']') {
        end = j;
        break;
      }
    }
    if (end < 0) throw new Error('Unclosed "[" in clause expression.');
    var cl = parseSingleBracket(text.slice(i + 1, end));
    if (pendingMod === 'not') cl = {not: [cl]};
    else if (pendingMod === 'optional') cl = {optional: [cl]};
    pendingMod = null;
    curGroup.push(cl);
    clauses.push(cl);
    i = end + 1;
  }
  if (!curGroup.length) throw new Error('No clauses found.');
  if (orGroups.length) {
    orGroups.push(curGroup.length === 1 ? curGroup[0] : {and: curGroup});
    return {or: orGroups};
  }
  return curGroup.length === 1 ? curGroup[0] : curGroup;
}

function isVarTerm(v) { return typeof v === 'string' && v.length >= 2 && v.charAt(0) === '?'; }

function resolveObjVal(fact) {
  if (!fact || !fact.object) return undefined;
  if (S.isAbsentFact(fact)) return {absent: true};
  var q = S.objectQid(fact);
  return q !== null ? q : fact.object.literal;
}

function matchTerm(pat, concrete, env, clusterId) {
  if (pat === undefined || pat === null || pat === '_') return env;
  if (isVarTerm(pat)) {
    var k = pat.toLowerCase();
    if (k in env) return env[k] === concrete ? env : null;
    var next = Object.assign({}, env);
    next[k] = concrete;
    return next;
  }
  if (typeof pat === 'object') {
    if (typeof pat.entity === 'string') {
      var target = pat.entity.indexOf('#') >= 0 ? pat.entity : (clusterId + '#' + pat.entity);
      return concrete === target ? env : null;
    }
    if (pat.absent === true) return concrete && concrete.absent === true ? env : null;
    if ('literal' in pat) return concrete === pat.literal ? env : null;
  }
  if (typeof pat === 'string' && typeof concrete === 'string') {
    if (concrete === pat) return env;
    if (pat.indexOf('#') < 0 && concrete === clusterId + '#' + pat) return env;
  }
  return concrete === pat ? env : null;
}

function evalBodyEnvs(model, clause, envs, cap) {
  cap = cap || 1000;
  if (!clause || !envs.length) return envs;
  if (Array.isArray(clause)) {
    return clause.reduce(function (acc, c) { return evalBodyEnvs(model, c, acc, cap); }, envs);
  }
  if (clause.and) {
    var parts = Array.isArray(clause.and) ? clause.and : [clause.and];
    return parts.reduce(function (acc, c) { return evalBodyEnvs(model, c, acc, cap); }, envs);
  }
  if (clause.or) {
    var outOr = [];
    (Array.isArray(clause.or) ? clause.or : [clause.or]).forEach(function (br) {
      evalBodyEnvs(model, br, envs, cap).forEach(function (e) { if (outOr.length < cap) outOr.push(e); });
    });
    return outOr;
  }
  if (clause.not) {
    return envs.filter(function (env) {
      return evalBodyEnvs(model, clause.not, [env], 1).length === 0;
    });
  }
  if (clause.optional) {
    var outOpt = [];
    envs.forEach(function (env) {
      var sub = evalBodyEnvs(model, clause.optional, [env], cap);
      if (sub.length) sub.forEach(function (e) { if (outOpt.length < cap) outOpt.push(e); });
      else if (outOpt.length < cap) outOpt.push(env);
    });
    return outOpt;
  }
  if (clause.type && typeof clause.type === 'object') {
    var tv = String(clause.type.var || '').toLowerCase();
    var tt = clause.type.type;
    var outT = [];
    envs.forEach(function (env) {
      if (tv in env) {
        var ent = model.entity(env[tv]);
        if (ent && ent.type && (ent.type === tt || model.typeAncestors(ent.type).indexOf(tt) >= 0)) outT.push(env);
      } else {
        model.entities.forEach(function (ent) {
          if (outT.length >= cap) return;
          if (ent.type && (ent.type === tt || model.typeAncestors(ent.type).indexOf(tt) >= 0)) {
            var n = Object.assign({}, env); n[tv] = ent.qid; outT.push(n);
          }
        });
      }
    });
    return outT;
  }
  if (clause.meta_kind && typeof clause.meta_kind === 'object') {
    var mv = String(clause.meta_kind.var || '').toLowerCase();
    var mk = clause.meta_kind.meta_kind;
    var outM = [];
    envs.forEach(function (env) {
      if (mv in env) {
        var ent = model.entity(env[mv]);
        if (ent && ent.meta_kind === mk) outM.push(env);
      } else {
        model.entities.forEach(function (ent) {
          if (outM.length >= cap) return;
          if (ent.meta_kind === mk) { var n = Object.assign({}, env); n[mv] = ent.qid; outM.push(n); }
        });
      }
    });
    return outM;
  }
  if (clause.filter || (clause.var && clause.op)) {
    var fl = clause.filter || clause;
    var fk = String(fl.var || '').toLowerCase();
    var op = String(fl.op || '').toLowerCase();
    return envs.filter(function (env) {
      if (!(fk in env)) return false;
      var val = env[fk];
      var target = isVarTerm(fl.value) ? env[fl.value.toLowerCase()] : fl.value;
      if (op === '=' || op === 'eq') return val === target;
      if (op === '!=' || op === 'neq') return val !== target;
      if (op === '<') return val < target;
      if (op === '<=') return val <= target;
      if (op === '>') return val > target;
      if (op === '>=') return val >= target;
      if (op === 'contains') return String(val).toLowerCase().indexOf(String(target).toLowerCase()) >= 0;
      if (op === 'prefix') return String(val).toLowerCase().indexOf(String(target).toLowerCase()) === 0;
      return true;
    });
  }
  // Triple pattern
  var pred = clause.predicate;
  var out = [];
  var predFixed = pred && !isVarTerm(pred) && pred !== '_';
  var allFacts = predFixed ? (model.byPredicate.get(pred) || []) : null;
  envs.forEach(function (env) {
    if (out.length >= cap) return;
    var candidates = allFacts;
    if (!candidates) {
      var sPat = clause.subject;
      if (sPat && isVarTerm(sPat) && (sPat.toLowerCase() in env)) {
        candidates = model.bySubject.get(env[sPat.toLowerCase()]) || [];
      } else if (sPat && !isVarTerm(sPat) && sPat !== '_') {
        var sq = sPat.indexOf('#') >= 0 ? sPat : (model.id + '#' + sPat);
        candidates = model.bySubject.get(sq) || [];
      } else {
        candidates = [];
        model.bySubject.forEach(function (fs) { fs.forEach(function (f) { candidates.push(f); }); });
      }
    }
    for (var i = 0; i < candidates.length && out.length < cap; i++) {
      var f = candidates[i];
      if (!S.isLive(f)) continue;
      if (clause.subject_type) {
        var se = model.entity(f.subject);
        if (!se || !se.type || model.typeAncestors(se.type).indexOf(clause.subject_type) < 0) continue;
      }
      var e1 = matchTerm(clause.subject, f.subject, env, model.id);
      if (!e1) continue;
      var e2 = matchTerm(clause.predicate, f.predicate, e1, model.id);
      if (!e2) continue;
      var e3 = matchTerm(clause.object, resolveObjVal(f), e2, model.id);
      if (!e3) continue;
      out.push(e3);
    }
  });
  return out;
}

function estimateRuleMatches(model, rule) {
  var derivedCount = 0;
  var derivedFactIds = new Set();
  if (model && model.justsByFact && rule && rule.name) {
    model.justsByFact.forEach(function (js, fid) {
      var f = model.facts.get(fid);
      if (!f || !S.isLive(f)) return;
      if (js.some(function (j) { return j.rule_name === rule.name && !(j.detail && j.detail.disabled === true); })) {
        derivedFactIds.add(fid);
      }
    });
    derivedCount = derivedFactIds.size;
  }
  var bodyMatches = 0;
  var capped = false;
  if (model && rule && rule.body) {
    try {
      var envs = evalBodyEnvs(model, rule.body, [{}], 1001);
      capped = envs.length > 1000;
      bodyMatches = Math.min(1000, envs.length);
    } catch (e) {
      bodyMatches = 0;
    }
  }
  return {bodyMatches: bodyMatches, capped: capped, derivedCount: derivedCount};
}

Cart.rulesView = {
  formatClause: formatClause,
  formatHead: formatHead,
  formatRule: formatRule,
  parseClauseInput: parseClauseInput,
  estimateRuleMatches: estimateRuleMatches
};

Cart.registerView({
  id: VIEW, label: 'Rules', group: 'explore', order: 68, needs: ['jsonl'],
  mount: function (el, ctx) {
    var m = ctx.model;
    var rules = (m.rules || []).slice();
    var dirFilter = 'all';
    var enabledOnly = false;
    var unmounted = false;

    var searchInput = h('input', {type: 'search', size: 24, placeholder: 'filter rules by name or clause…', 'aria-label': 'Filter rules'});
    var dirSel = d.select([['all', 'All directions'], ['backward', 'Backward'], ['forward', 'Forward']], 'all', {'aria-label': 'Direction filter'});
    var enabledChk = h('input', {type: 'checkbox', checked: false, 'aria-label': 'Enabled only'});
    var countEl = h('span', {'class': 'rules-count mut'});
    var listEl = h('div', {'class': 'rules-list'});
    var formErr = h('div', {'class': 'err-inline', role: 'alert'});

    var nameIn = h('input', {type: 'text', size: 24, placeholder: 'rule-slug', 'aria-label': 'Rule name', 'class': 'rf-name'});
    var dirIn = d.select([['backward', 'backward (lazy query)'], ['forward', 'forward (materialized JTMS)']], 'backward', {'aria-label': 'Rule direction', 'class': 'rf-dir'});
    var impIn = h('input', {type: 'number', value: '0', size: 8, 'aria-label': 'Importance', 'class': 'rf-imp'});
    var enIn = h('input', {type: 'checkbox', checked: true, 'aria-label': 'Enabled', 'class': 'rf-enabled'});
    var descIn = h('input', {type: 'text', size: 42, placeholder: 'Optional description…', 'aria-label': 'Description', 'class': 'rf-desc'});
    var bodyIn = h('textarea', {rows: 3, cols: 60, 'aria-label': 'Rule body', 'class': 'rf-body',
      placeholder: '[grants-intrinsic ?armor ?i] & [blocks-attack ?i ?atk]   (or JSON clause AST)'});
    var headIn = h('textarea', {rows: 2, cols: 60, 'aria-label': 'Rule head', 'class': 'rf-head',
      placeholder: '[protects-against ?armor ?atk]   (or JSON triple pattern)'});
    var defineDetails = h('details', {'class': 'card rules-define-card', open: !rules.length});

    function apiObj() { return ctx.api || A; }

    function ensureAgentP() {
      return Cart.ui && Cart.ui.ensureAgent ? Cart.ui.ensureAgent() : Promise.resolve();
    }

    function loadServerRules() {
      var api = apiObj();
      if (!api || typeof api.tool !== 'function') return;
      Promise.resolve(api.tool('list_rules', 'general', {cluster: m.id})).then(function (r) {
        if (unmounted) return;
        if (r && Array.isArray(r.rules)) {
          rules = r.rules.slice();
          renderList();
        }
      }, function () {
        // Keep snapshot rules if list_rules is unavailable in standalone harnesses
      });
    }

    function resetForm() {
      nameIn.value = '';
      dirIn.value = 'backward';
      impIn.value = '0';
      enIn.checked = true;
      descIn.value = '';
      bodyIn.value = '';
      headIn.value = '';
      d.clear(formErr);
    }

    function prefillForm(r) {
      nameIn.value = r.name || '';
      dirIn.value = r.direction || 'backward';
      impIn.value = String(r.importance !== undefined ? r.importance : 0);
      enIn.checked = r.enabled !== false;
      descIn.value = r.description || '';
      bodyIn.value = JSON.stringify(r.body, null, 2);
      headIn.value = JSON.stringify(r.head, null, 2);
      d.clear(formErr);
      defineDetails.open = true;
      if (nameIn.focus) nameIn.focus();
    }

    function submitDefine(ev) {
      if (ev) ev.preventDefault();
      d.clear(formErr);
      var name = nameIn.value.trim();
      if (!name) { d.replace(formErr, 'Rule name (slug) is required.'); return; }
      var bodyAst, headAst;
      try { bodyAst = parseClauseInput(bodyIn.value); } catch (e) { d.replace(formErr, 'Body: ' + e.message); return; }
      try { headAst = parseClauseInput(headIn.value); } catch (e) { d.replace(formErr, 'Head: ' + e.message); return; }
      var imp = Number(impIn.value);
      if (!isFinite(imp)) { d.replace(formErr, 'Importance must be a number.'); return; }
      var payload = {
        cluster: m.id,
        name: name,
        direction: dirIn.value,
        importance: imp,
        body: bodyAst,
        head: headAst,
        enabled: !!enIn.checked
      };
      if (descIn.value.trim()) payload.description = descIn.value.trim();
      if (typeof m.version === 'number') payload.expected_version = m.version;

      ensureAgentP().then(function () {
        return apiObj().tool('define_rule', 'general', payload);
      }).then(function (r) {
        if (Cart.toast) {
          var derivedMsg = r && typeof r.derived_fact_count === 'number' ? ' · derived ' + r.derived_fact_count + ' fact(s)' : '';
          Cart.toast('Rule defined', name + ' (' + payload.direction + ')' + derivedMsg, 'ok');
        }
        if (r && r.rule) {
          rules = rules.filter(function (x) { return x.name !== r.rule.name; });
          rules.push(r.rule);
        }
        resetForm();
        renderList();
        if (S && S.invalidate) S.invalidate(m.id);
      }, function (e) {
        d.replace(formErr, e && e.message ? e.message : String(e));
        if (Cart.toast) Cart.toast('define_rule failed', d.fail(e), 'bad');
      });
    }

    function undefineOne(r) {
      var payload = {cluster: m.id, name: r.name};
      if (typeof m.version === 'number') payload.expected_version = m.version;
      return ensureAgentP().then(function () {
        return apiObj().tool('undefine_rule', 'general', payload);
      }).then(function () {
        rules = rules.filter(function (x) { return x.name !== r.name; });
        if (Cart.toast) Cart.toast('Rule undefined', r.name, 'ok');
        renderList();
        if (S && S.invalidate) S.invalidate(m.id);
      }, function (e) {
        if (Cart.toast) Cart.toast('undefine_rule failed', d.fail(e), 'bad');
      });
    }

    function openInQuery(r) {
      if (Cart.queryView && Cart.queryView.openPatternForCluster) {
        Cart.queryView.openPatternForCluster(m.id, JSON.stringify(r.body, null, 2));
      }
      ctx.navigate('query', null, null, {clearFocus: true});
    }

    function filteredRules() {
      var q = searchInput.value.trim().toLowerCase();
      return rules.filter(function (r) {
        if (dirFilter !== 'all' && r.direction !== dirFilter) return false;
        if (enabledOnly && r.enabled === false) return false;
        if (!q) return true;
        var hay = [r.name || '', r.direction || '', r.description || '', formatRule(r)].join(' ').toLowerCase();
        return hay.indexOf(q) >= 0;
      }).sort(function (a, b) {
        var ia = Number(a.importance) || 0, ib = Number(b.importance) || 0;
        if (ib !== ia) return ib - ia;
        return String(a.name) < String(b.name) ? -1 : String(a.name) > String(b.name) ? 1 : 0;
      });
    }

    function renderList() {
      var list = filteredRules();
      d.replace(countEl, list.length + ' of ' + rules.length + ' rule' + (rules.length === 1 ? '' : 's'));
      d.clear(listEl);
      if (!list.length) {
        d.add(listEl, h('p', {'class': 'mut rules-empty'}, rules.length ? 'No rules match the current filter.' : 'No declarative rules defined on this cluster yet. Use "Define Rule" above to add a forward or backward rule.'));
        return;
      }
      list.forEach(function (r) {
        var stats = estimateRuleMatches(m, r);
        var dir = r.direction || 'backward';
        var isEn = r.enabled !== false;
        var matchLabel = stats.bodyMatches + (stats.capped ? '+' : '') + ' match' + (stats.bodyMatches === 1 && !stats.capped ? '' : 'es');
        var card = h('div', {'class': 'card rule-card' + (isEn ? '' : ' is-disabled'), 'data-rule-name': r.name},
          h('div', {'class': 'rule-head'},
            h('strong', {'class': 'rule-name'}, r.name),
            h('span', {'class': 'pill rule-dir dir-' + dir}, dir),
            h('span', {'class': 'pill rule-imp'}, 'importance ' + (r.importance !== undefined ? r.importance : 0)),
            h('span', {'class': 'pill rule-status ' + (isEn ? 'ok is-enabled' : 'draft is-disabled')}, isEn ? 'enabled' : 'disabled'),
            h('span', {'class': 'pill rule-matches', title: 'Client-evaluated body pattern/join matches on current cluster'}, matchLabel),
            (dir === 'forward' || stats.derivedCount > 0)
              ? h('span', {'class': 'pill rule-derived ok', title: 'Live facts currently justified by this rule'}, stats.derivedCount + ' derived')
              : null,
            h('span', {'class': 'rule-spacer'}),
            ctx.isEnabled && ctx.isEnabled('query') ? d.button('Query body', function () { openInQuery(r); }, {'class': 'act rule-query-btn'}) : null,
            d.button('Edit', function () { prefillForm(r); }, {'class': 'act rule-edit-btn'}),
            d.button('Undefine', function () { undefineOne(r); }, {'class': 'act rule-undefine-btn', 'data-rule-name': r.name})),
          r.description ? h('div', {'class': 'rule-desc mut'}, r.description) : null,
          h('div', {'class': 'rule-expr'},
            h('code', {'class': 'rule-body-txt'}, formatClause(r.body)),
            h('span', {'class': 'rule-arrow'}, ' → '),
            h('code', {'class': 'rule-head-txt'}, formatHead(r.head))),
          d.raw('Rule AST', {body: r.body, head: r.head}));
        d.add(listEl, card);
      });
    }

    var defineForm = h('form', {'class': 'rules-form', onsubmit: submitDefine},
      h('div', {'class': 'rules-form-grid'},
        d.field('Name', nameIn),
        d.field('Direction', dirIn),
        d.field('Importance', impIn),
        d.field('Enabled', enIn),
        d.field('Description', descIn)),
      h('div', {'class': 'rules-form-clauses'},
        h('label', {'class': 'rules-ta-field'}, h('span', {'class': 'mut'}, 'Body (bracket syntax or JSON AST)'), bodyIn),
        h('label', {'class': 'rules-ta-field'}, h('span', {'class': 'mut'}, 'Head (bracket syntax or JSON triple)'), headIn)),
      formErr,
      h('div', {'class': 'bar rules-form-actions'},
        h('button', {type: 'submit', 'class': 'act primary rf-submit'}, 'Define Rule'),
        d.button('Reset', resetForm)));

    d.add(defineDetails, h('summary', {'class': 'rules-define-sum'}, 'Define Rule'), defineForm);

    searchInput.addEventListener('input', d.debounce(renderList, 120));
    dirSel.addEventListener('change', function () { dirFilter = dirSel.value; renderList(); });
    enabledChk.addEventListener('change', function () { enabledOnly = enabledChk.checked; renderList(); });

    var toolbar = h('div', {'class': 'bar rules-toolbar'},
      searchInput,
      dirSel,
      d.field('Enabled only', enabledChk),
      d.button('Reload', loadServerRules),
      h('span', {'class': 'rule-spacer'}),
      countEl);

    d.replace(el, h('div', {'class': 'rules-view'}, toolbar, defineDetails, listEl));
    renderList();
    loadServerRules();

    return {
      refresh: function (nm) {
        m = nm;
        rules = (m.rules || []).slice();
        renderList();
        loadServerRules();
      },
      unmount: function () { unmounted = true; }
    };
  }
});
