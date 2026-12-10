'use strict';
var Cart = window.Cart = window.Cart || {};

var SVG_NS = ['http:', '', 'www.w3.org', '2000', 'svg'].join('/');
var PROPS = {value: 1, checked: 1, selected: 1, disabled: 1, indeterminate: 1, multiple: 1};

function setAttrs(el, attrs) {
  if (!attrs) return;
  Object.keys(attrs).forEach(function (k) {
    var v = attrs[k];
    if (v === null || v === undefined) return;
    if (k.slice(0, 2) === 'on') {
      if (typeof v === 'function') el.addEventListener(k.slice(2), v);
      return;
    }
    if (k === 'style' && typeof v === 'object') {
      Object.keys(v).forEach(function (p) { el.style[p] = v[p]; });
    } else if (k === 'dataset') {
      Object.keys(v).forEach(function (d) { if (v[d] !== null && v[d] !== undefined) el.dataset[d] = String(v[d]); });
    } else if (PROPS[k] && k in el) {
      el[k] = v;
    } else if (v === false) {
      return;
    } else {
      el.setAttribute(k, v === true ? '' : String(v));
    }
  });
}

function addOne(el, c) {
  if (c === null || c === undefined || c === false) return;
  if (Array.isArray(c)) { c.forEach(function (x) { addOne(el, x); }); return; }
  el.appendChild(c instanceof Node ? c : document.createTextNode(String(c)));
}

function add(el) {
  for (var i = 1; i < arguments.length; i++) addOne(el, arguments[i]);
  return el;
}

function h(tag, attrs) {
  var el = document.createElement(tag);
  setAttrs(el, attrs);
  for (var i = 2; i < arguments.length; i++) addOne(el, arguments[i]);
  return el;
}

function svg(tag, attrs) {
  var el = document.createElementNS(SVG_NS, tag);
  setAttrs(el, attrs);
  for (var i = 2; i < arguments.length; i++) addOne(el, arguments[i]);
  return el;
}

function clear(el) { while (el.firstChild) el.removeChild(el.firstChild); return el; }
function text(s) { return document.createTextNode(s === null || s === undefined ? '' : String(s)); }
function replace(el) {
  clear(el);
  for (var i = 1; i < arguments.length; i++) addOne(el, arguments[i]);
  return el;
}
function pill(label, cls, attrs) {
  var a = Object.assign({}, attrs || {});
  a['class'] = 'pill ' + (cls || '');
  return h('span', a, label);
}
function pretty(v) { return JSON.stringify(v, null, 2); }
function raw(title, v) { return h('details', {'class': 'raw'}, h('summary', null, title), h('pre', null, pretty(v))); }
function fmtDate(s) {
  if (!s) return '';
  var d = new Date(s);
  if (isNaN(d.getTime())) return String(s);
  function p(n) { return n < 10 ? '0' + n : String(n); }
  return d.getFullYear() + '-' + p(d.getMonth() + 1) + '-' + p(d.getDate()) + ' ' + p(d.getHours()) + ':' + p(d.getMinutes());
}
function fail(e) {
  return h('div', {'class': 'err', role: 'alert'}, e && e.message ? e.message : String(e));
}
function loading(msg) { return h('p', {'class': 'mut loading'}, msg || 'Loading…'); }
function field(label, control) { return h('label', {'class': 'field'}, h('span', {'class': 'mut'}, label), ' ', control); }
function button(label, onclick, attrs) {
  var a = Object.assign({'class': 'act', type: 'button'}, attrs || {});
  a.onclick = onclick;
  return h('button', a, label);
}
function select(options, value, attrs) {
  var sel = h('select', attrs || null);
  options.forEach(function (o) {
    var opt = Array.isArray(o) ? {value: o[0], label: o[1]} : (typeof o === 'object' ? o : {value: o, label: o});
    add(sel, h('option', {value: opt.value, selected: opt.value === value}, opt.label));
  });
  return sel;
}
function shortId(id) { return id ? String(id).slice(0, 8) : ''; }
function literalText(v) {
  if (v === null || v === undefined) return '∅';
  if (typeof v === 'string') return '"' + v + '"';
  return JSON.stringify(v);
}
function debounce(fn, ms) {
  var t = null;
  return function () {
    var args = arguments, self = this;
    clearTimeout(t);
    t = setTimeout(function () { fn.apply(self, args); }, ms);
  };
}
function store(key, value) {
  try {
    if (arguments.length === 1) return window.localStorage.getItem(key);
    if (value === null) window.localStorage.removeItem(key);
    else window.localStorage.setItem(key, value);
  } catch (e) { return null; }
  return value;
}
function storeJson(key, value) {
  if (arguments.length === 1) {
    var s = store(key);
    try { return s ? JSON.parse(s) : null; } catch (e) { return null; }
  }
  return store(key, value === null ? null : JSON.stringify(value));
}
function more(items, limit, render, container) {
  var shown = 0;
  var holder = container || h('div', {'class': 'more-holder'});
  function step() {
    var next = items.slice(shown, shown + limit);
    shown += next.length;
    next.forEach(function (x) { add(holder, render(x)); });
    if (shown < items.length) {
      var b = h('button', {'class': 'more', type: 'button',
        onclick: function () { holder.removeChild(b); step(); }}, '**MORE** (' + (items.length - shown) + ')');
      add(holder, b);
    }
  }
  step();
  return holder;
}
function isTextInput(el) {
  if (!el) return false;
  var tag = String(el.tagName || '').toUpperCase();
  return tag === 'INPUT' || tag === 'TEXTAREA' || tag === 'SELECT' || !!el.isContentEditable;
}
function metaBadge(kind, label) {
  var k = kind || 'general';
  return h('span', {'class': 'meta meta-' + k}, label !== undefined && label !== null ? label : k);
}
function copyText(text, opts) {
  opts = typeof opts === 'string' ? {title: opts} : (opts || {});
  var title = opts.title || opts.label || 'Copied';
  var body = opts.body !== undefined ? opts.body : (opts.message || null);
  var fallbackTitle = opts.fallbackTitle || opts.label || 'Copy';
  function onOk() {
    if (opts.onSuccess) opts.onSuccess();
    else if (!opts.silent && Cart.toast) Cart.toast(title, body || 'Copied to clipboard.', 'ok');
    return true;
  }
  function fallback() {
    try {
      if (document.execCommand && document.body && document.body.appendChild) {
        var tmp = h('textarea', {style: {position: 'fixed', left: '-9999px', top: '0'}, value: text});
        document.body.appendChild(tmp);
        if (tmp.select) tmp.select();
        var copied = document.execCommand('copy');
        document.body.removeChild(tmp);
        if (copied) return onOk();
      }
    } catch (e) { /* fall through */ }
    if (opts.onFallback) { opts.onFallback(); return false; }
    if (Cart.toast) {
      var ta = h('textarea', {rows: opts.rows || 8, cols: 60, readonly: true, value: text, 'aria-label': opts.ariaLabel || fallbackTitle});
      Cart.toast(fallbackTitle, [h('p', {'class': 'mut'}, 'Clipboard unavailable; select and copy:'), ta], 'warn', true);
      setTimeout(function () { if (ta.focus) ta.focus(); if (ta.select) ta.select(); }, 0);
    }
    return false;
  }
  if (typeof navigator !== 'undefined' && navigator.clipboard && navigator.clipboard.writeText) {
    return Promise.resolve(navigator.clipboard.writeText(text)).then(onOk, fallback);
  }
  return Promise.resolve(fallback());
}
function guardBanner(opts) {
  opts = opts || {};
  var tag = opts.tag || 'div';
  var cls = opts['class'] || 'guard-banner';
  var msgEl = opts.pillClass ? h('span', {'class': opts.pillClass}, opts.message) : h('span', null, opts.message);
  var btnEl = opts.actionLabel && opts.onAction
    ? button(opts.actionLabel, opts.onAction, {'class': 'act' + (opts.buttonClass ? ' ' + opts.buttonClass : '')})
    : null;
  if (opts.container) {
    opts.container.hidden = false;
    return replace(opts.container, msgEl, btnEl ? ' ' : null, btnEl);
  }
  return h(tag, {'class': cls, role: 'status', 'aria-live': 'polite'}, msgEl, btnEl ? ' ' : null, btnEl);
}

Cart.dom = {
  h: h, svg: svg, add: add, clear: clear, text: text, replace: replace, pill: pill, raw: raw,
  pretty: pretty, fmtDate: fmtDate, fail: fail, loading: loading, field: field, button: button,
  select: select, shortId: shortId, literalText: literalText, debounce: debounce, store: store,
  storeJson: storeJson, more: more, isTextInput: isTextInput, metaBadge: metaBadge, copyText: copyText,
  guardBanner: guardBanner, SVG_NS: SVG_NS
};
