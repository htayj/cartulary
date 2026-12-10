'use strict';
var S = Cart.store, QV = Cart.queryView;

function concreteTypeStats(m) {
  var directNonStub = new Map();
  var directAll = new Map();
  if (m && m.entities) {
    m.entities.forEach(function (e) {
      if (!e || !e.type) return;
      directAll.set(e.type, (directAll.get(e.type) || 0) + 1);
      if (!e.is_stub) directNonStub.set(e.type, (directNonStub.get(e.type) || 0) + 1);
    });
  }
  var counts = directNonStub.size ? directNonStub : directAll;
  var hasConcreteSubtype = {};
  counts.forEach(function (_c, t) {
    var anc = m.typeAncestors ? m.typeAncestors(t) : [t];
    for (var i = 1; i < anc.length; i++) {
      if (counts.has(anc[i])) hasConcreteSubtype[anc[i]] = 1;
    }
  });
  var list = [];
  counts.forEach(function (count, type) {
    list.push({type: type, count: count, isLeaf: !hasConcreteSubtype[type]});
  });
  list.sort(function (a, b) {
    if (a.isLeaf !== b.isLeaf) return a.isLeaf ? -1 : 1;
    if ((a.count >= 2) !== (b.count >= 2)) return a.count >= 2 ? -1 : 1;
    if (b.count !== a.count) return b.count - a.count;
    return a.type < b.type ? -1 : a.type > b.type ? 1 : 0;
  });
  return list;
}

function collectTypeCandidates(m, ti, inv) {
  var t = ti.type;
  var boolStats = new Map(), numStats = new Map(), entStats = new Map(), absStats = new Map(), litStats = new Map();
  m.entities.forEach(function (e) {
    if (e.type !== t) return;
    (m.factsAbout(e.qid) || []).forEach(function (f) {
      if (f.predicate === 'anchored-in') return;
      if (S.isAbsentFact(f)) {
        absStats.set(f.predicate, (absStats.get(f.predicate) || 0) + 1);
        return;
      }
      var q = S.objectQid(f);
      if (q) {
        var te = m.entity(q);
        var slug = te ? te.slug : QV.slugFromQid(q);
        var k = f.predicate + '|' + slug;
        var cur = entStats.get(k);
        if (!cur) entStats.set(k, cur = {pred: f.predicate, slug: slug, count: 0, viaInverse: false});
        cur.count++;
        return;
      }
      var lit = f.object ? f.object.literal : undefined;
      var bv = QV.boolVal(lit);
      if (bv !== null) {
        var bk = f.predicate + '|' + (bv ? 'true' : 'false');
        var bcur = boolStats.get(bk);
        if (!bcur) boolStats.set(bk, bcur = {pred: f.predicate, val: bv ? 'true' : 'false', count: 0});
        bcur.count++;
        return;
      }
      var n = QV.toNumber(lit);
      if (n !== null) {
        var list = numStats.get(f.predicate);
        if (!list) numStats.set(f.predicate, list = []);
        list.push(n);
        return;
      }
      var sv = QV.formatScalar(lit).trim();
      if (sv && sv.length <= 40) {
        var lk = f.predicate + '|' + sv.toLowerCase();
        var lcur = litStats.get(lk);
        if (!lcur) litStats.set(lk, lcur = {pred: f.predicate, val: sv, count: 0});
        lcur.count++;
      }
    });
    (m.byObject.get(e.qid) || []).forEach(function (f) {
      if (S.isAbsentFact(f)) return;
      var invs = inv.get(f.predicate);
      if (!invs || !invs.length) return;
      var se = m.entity(f.subject);
      var slug = se ? se.slug : QV.slugFromQid(f.subject);
      var k = invs[0] + '|' + slug;
      var cur = entStats.get(k);
      if (!cur) entStats.set(k, cur = {pred: invs[0], slug: slug, count: 0, viaInverse: true});
      cur.count++;
    });
  });

  var out = {};
  var boolCand = null;
  boolStats.forEach(function (st) {
    if (st.count >= 1 && st.count < ti.count) {
      if (!boolCand || (st.val === 'false' && boolCand.val !== 'false') || (st.val === boolCand.val && st.count > boolCand.count)) {
        boolCand = {
          kind: 'bool', type: t, pred: st.pred,
          label: t + ': ' + st.pred + ' = ' + st.val,
          spec: {type: t, search: '', clauses: [{predicate: st.pred, op: 'eq', value: st.val}], sort: 'name:asc'}
        };
      }
    }
  });
  if (boolCand) out.bool = boolCand;

  var numCand = null;
  numStats.forEach(function (nums, pred) {
    if (nums.length < 3) return;
    nums.sort(function (a, b) { return a - b; });
    if (nums[0] === nums[nums.length - 1]) return;
    var thresh = nums[Math.floor(nums.length * 0.7)];
    if (!numCand || nums.length > numCand.n) {
      numCand = {
        kind: 'num', type: t, pred: pred, n: nums.length,
        label: t + ': ' + pred + ' >= ' + thresh,
        spec: {type: t, search: '', clauses: [{predicate: pred, op: 'gte', value: String(thresh)}], sort: 'pred:' + pred + ':desc'}
      };
    }
  });
  if (numCand) out.num = numCand;

  var entCand = null;
  var minEntCount = ti.count >= 3 ? 2 : 1;
  entStats.forEach(function (st) {
    if (st.count >= minEntCount && st.count < ti.count) {
      var stNonSup = st.pred !== 'supertype';
      var curNonSup = entCand ? entCand.pred !== 'supertype' : false;
      var better = !entCand
        || (st.viaInverse && !entCand.viaInverse)
        || (!!st.viaInverse === !!entCand.viaInverse && stNonSup && !curNonSup)
        || (!!st.viaInverse === !!entCand.viaInverse && stNonSup === curNonSup && st.count > entCand.count);
      if (better) {
        entCand = {
          kind: 'ent', type: t, pred: st.pred, count: st.count, viaInverse: st.viaInverse,
          label: t + ': ' + st.pred + ' = ' + st.slug,
          spec: {type: t, search: '', clauses: [{predicate: st.pred, op: 'eq', value: st.slug}], sort: 'name:asc'}
        };
      }
    }
  });
  if (entCand) out.ent = entCand;

  var absCand = null;
  absStats.forEach(function (count, pred) {
    if (count >= 1 && (!absCand || count > absCand.count)) {
      absCand = {
        kind: 'abs', type: t, pred: pred, count: count,
        label: t + ': ' + pred + ' absent',
        spec: {type: t, search: '', clauses: [{predicate: pred, op: 'absent', value: ''}], sort: 'name:asc'}
      };
    }
  });
  if (absCand) out.abs = absCand;

  var litCand = null;
  litStats.forEach(function (st) {
    if (st.count >= 2 && st.count < ti.count && (!litCand || st.count > litCand.count)) {
      litCand = {
        kind: 'lit', type: t, pred: st.pred, count: st.count,
        label: t + ': ' + st.pred + ' = ' + st.val,
        spec: {type: t, search: '', clauses: [{predicate: st.pred, op: 'eq', value: st.val}], sort: 'name:asc'}
      };
    }
  });
  if (litCand) out.lit = litCand;

  return out;
}

function suggestPresets(m, invMap) {
  var inv = invMap || QV.buildInverseMap(m);
  var concrete = concreteTypeStats(m);
  if (!concrete.length) return [];
  var multiTypes = concrete.filter(function (ti) { return ti.count >= 2; });
  var pool = multiTypes.length ? multiTypes : concrete;
  var perType = pool.map(function (ti) {
    var cands = collectTypeCandidates(m, ti, inv);
    var primaryCount = ['bool', 'num', 'ent', 'abs'].filter(function (k) { return !!cands[k]; }).length;
    return {info: ti, cands: cands, primaryCount: primaryCount};
  }).filter(function (entry) { return Object.keys(entry.cands).length > 0; });

  var presets = [];
  var usedKeys = {};
  var usedTypes = {};
  var usedKinds = {};

  function addPreset(cand) {
    if (!cand || presets.length >= 4) return false;
    var key = cand.kind + ':' + cand.type + ':' + cand.pred;
    if (usedKeys[key]) return false;
    var check = QV.evaluateQuery(m, Object.assign({limit: 1}, cand.spec));
    if (check.totalMatches > 0) {
      usedKeys[key] = 1;
      usedTypes[cand.type] = 1;
      usedKinds[cand.kind] = 1;
      presets.push({label: cand.label + ' (' + check.totalMatches + ')', spec: cand.spec, type: cand.type, kind: cand.kind});
      return true;
    }
    return false;
  }

  // Pass 1: diversify across DISTINCT concrete types AND distinct primary kinds (rarest kind first)
  var primaryKinds = ['bool', 'num', 'ent', 'abs'].slice().sort(function (ka, kb) {
    var ca = perType.filter(function (e) { return !!e.cands[ka]; }).length;
    var cb = perType.filter(function (e) { return !!e.cands[kb]; }).length;
    return ca - cb;
  });
  primaryKinds.forEach(function (k) {
    if (presets.length >= 4) return;
    var eligible = perType.filter(function (e) { return !usedTypes[e.info.type] && e.cands[k]; });
    eligible.sort(function (a, b) {
      if (a.info.isLeaf !== b.info.isLeaf) return a.info.isLeaf ? -1 : 1;
      if (a.primaryCount !== b.primaryCount) return a.primaryCount - b.primaryCount;
      return b.info.count - a.info.count;
    });
    for (var i = 0; i < eligible.length; i++) {
      if (addPreset(eligible[i].cands[k])) break;
    }
  });

  // Pass 2: fill up to 4 with remaining unused concrete types (preferring bool/num/ent/abs/lit)
  if (presets.length < 4) {
    var order = ['bool', 'num', 'ent', 'abs', 'lit'];
    perType.forEach(function (e) {
      if (presets.length >= 4 || usedTypes[e.info.type]) return;
      for (var i = 0; i < order.length; i++) {
        if (e.cands[order[i]] && addPreset(e.cands[order[i]])) break;
      }
    });
  }

  // Pass 3: only if fewer than 4 distinct concrete types have candidates, allow additional predicates
  if (presets.length < 4) {
    ['bool', 'num', 'ent', 'abs', 'lit'].forEach(function (k) {
      if (presets.length >= 4 || usedKinds[k]) return;
      for (var i = 0; i < perType.length && presets.length < 4; i++) {
        if (perType[i].cands[k]) addPreset(perType[i].cands[k]);
      }
    });
  }
  if (presets.length < 4) {
    ['bool', 'num', 'ent', 'abs', 'lit'].forEach(function (k) {
      for (var i = 0; i < perType.length && presets.length < 4; i++) {
        if (perType[i].cands[k]) addPreset(perType[i].cands[k]);
      }
    });
  }

  return presets;
}

QV.concreteTypeStats = concreteTypeStats;
QV.suggestPresets = suggestPresets;
QV.buildExamples = suggestPresets;
