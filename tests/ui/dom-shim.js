'use strict';

const fs = require('fs');
const path = require('path');
const vm = require('vm');

class FakeNode {
  constructor() {
    this.childNodes = [];
    this.parentNode = null;
  }
  get firstChild() {
    return this.childNodes[0] || null;
  }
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
    if (i >= 0) {
      this.childNodes.splice(i, 1);
      c.parentNode = null;
    }
    return c;
  }
  remove() {
    if (this.parentNode) this.parentNode.removeChild(this);
  }
  contains(node) {
    let cur = node;
    while (cur) {
      if (cur === this) return true;
      cur = cur.parentNode;
    }
    return false;
  }
  get textContent() {
    return this.childNodes.map(c => c.textContent || '').join('');
  }
  set textContent(v) {
    const s = v === null || v === undefined ? '' : String(v);
    this.childNodes = s ? [new FakeText(s)] : [];
  }
}

class FakeText extends FakeNode {
  constructor(s) {
    super();
    this._t = String(s);
  }
  get textContent() {
    return this._t;
  }
  set textContent(v) {
    this._t = String(v);
  }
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
    this.type = '';
    this.name = '';
    this.isConnected = true;
    this._listeners = {};
    this.offsetWidth = 320;
    this.offsetHeight = 180;
    this.classList = {
      add: (...cs) => {
        const set = new Set((this.attrs['class'] || '').split(/\s+/).filter(Boolean));
        cs.forEach(c => set.add(c));
        this.attrs['class'] = Array.from(set).join(' ');
      },
      remove: (...cs) => {
        const set = new Set((this.attrs['class'] || '').split(/\s+/).filter(Boolean));
        cs.forEach(c => set.delete(c));
        this.attrs['class'] = Array.from(set).join(' ');
      },
      toggle: (c, on) => {
        const has = this.classList.contains(c);
        const next = on === undefined ? !has : !!on;
        if (next) this.classList.add(c);
        else this.classList.remove(c);
        return next;
      },
      contains: c => (this.attrs['class'] || '').split(/\s+/).includes(c)
    };
  }
  setAttribute(k, v) {
    this.attrs[k] = String(v);
    if (k === 'open') this.open = true;
    if (k === 'type') this.type = String(v);
    if (k === 'name') this.name = String(v);
    if (k === 'value') this.value = String(v);
  }
  getAttribute(k) {
    return k in this.attrs ? this.attrs[k] : null;
  }
  removeAttribute(k) {
    delete this.attrs[k];
    if (k === 'open') this.open = false;
  }
  addEventListener(ev, fn) {
    (this._listeners[ev] = this._listeners[ev] || []).push(fn);
  }
  removeEventListener(ev, fn) {
    this._listeners[ev] = (this._listeners[ev] || []).filter(f => f !== fn);
  }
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
    const docListeners = globalThis.document && globalThis.document._listeners;
    if (docListeners && !e._stopped && !(detail && detail.bubbles === false)) {
      e.currentTarget = globalThis.document;
      (docListeners[ev] || []).slice().forEach(fn => fn(e));
    }
    return e;
  }
  click(detail) {
    if (this.tagName === 'A' && this.attrs.href && Array.isArray(globalThis.__downloadedUrls)) {
      globalThis.__downloadedUrls.push(this.attrs.href);
    }
    this.fire('click', Object.assign({bubbles: false}, detail || {}));
    if (this.type === 'submit' && this.parentNode) {
      let cur = this.parentNode;
      while (cur && cur.tagName !== 'FORM') cur = cur.parentNode;
      if (cur) cur.fire('submit', {bubbles: false});
    }
  }
  focus() {
    if (globalThis.document) globalThis.document.activeElement = this;
  }
  select() {}
  scrollIntoView() {}
  getBoundingClientRect() {
    return {width: 800, height: 600, left: 40, top: 80, right: 840, bottom: 100};
  }
  closest(sel) {
    let cur = this;
    while (cur && cur.tagName) {
      if (cur.matchesSimple(sel)) return cur;
      cur = cur.parentNode;
    }
    return null;
  }
  get className() {
    return this.attrs['class'] || '';
  }
  set className(v) {
    this.attrs['class'] = String(v);
  }
  walk(fn) {
    fn(this);
    this.childNodes.forEach(c => { if (c.walk) c.walk(fn); });
  }
  findAll(pred) {
    const out = [];
    this.walk(el => { if (pred(el)) out.push(el); });
    return out;
  }
  matchesSimple(sel) {
    const attrMatch = sel.match(/^([^\[]*)\[([^=\]]+)(?:="([^"]*)")?\]$/);
    if (attrMatch) {
      if (attrMatch[1] && !this.matchesSimple(attrMatch[1])) return false;
      const v = this.getAttribute(attrMatch[2]);
      return attrMatch[3] === undefined ? v !== null : v === attrMatch[3];
    }
    const parts = sel.split('.');
    const tag = parts[0];
    const classes = parts.slice(1);
    if (tag && tag.startsWith('#')) {
      if (this.attrs.id !== tag.slice(1)) return false;
    } else if (tag && this.tagName !== tag.toUpperCase()) {
      return false;
    }
    return classes.every(c => this.classList.contains(c));
  }
  querySelectorAll(sel) {
    if (sel.includes(',')) {
      const parts = sel.split(',').map(s => s.trim());
      const seen = new Set();
      const out = [];
      parts.forEach(p => this.querySelectorAll(p).forEach(el => {
        if (!seen.has(el)) { seen.add(el); out.push(el); }
      }));
      return out;
    }
    const chain = sel.trim().split(/\s+/);
    let roots = [this];
    for (let i = 0; i < chain.length; i++) {
      const token = chain[i];
      const next = [];
      const seen = new Set();
      roots.forEach(r => r.findAll(el => el !== r && el.matchesSimple(token)).forEach(el => {
        if (!seen.has(el)) { seen.add(el); next.push(el); }
      }));
      if (i === 0 && this.matchesSimple(token) && !seen.has(this)) next.unshift(this);
      roots = next;
    }
    return roots;
  }
  querySelector(sel) {
    return this.querySelectorAll(sel)[0] || null;
  }
}

function installDom(opts) {
  const o = opts || {};
  const docListeners = {};
  const lsEntries = o.localStorage !== undefined
    ? Object.entries(o.localStorage)
    : [['cart.agent', 'human:tester'], ['cart.theme', 'neutral']];
  const lsMap = new Map(lsEntries);
  const bodyEl = new FakeEl('body');
  const docEl = new FakeEl('html');
  docEl.appendChild(bodyEl);

  globalThis.__downloadedUrls = [];
  globalThis.Node = FakeNode;
  globalThis.localStorage = {
    getItem: k => (lsMap.has(k) ? lsMap.get(k) : null),
    setItem: (k, v) => { lsMap.set(k, String(v)); },
    removeItem: k => { lsMap.delete(k); }
  };
  globalThis.document = {
    _listeners: docListeners,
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
      const e = Object.assign({
        target: globalThis.document.activeElement || bodyEl,
        currentTarget: globalThis.document,
        defaultPrevented: false,
        _stopped: false,
        preventDefault() { this.defaultPrevented = true; },
        stopPropagation() { this._stopped = true; }
      }, detail || {});
      (docListeners[ev] || []).slice().forEach(fn => fn(e));
      return e;
    }
  };
  globalThis.window = globalThis;
  globalThis.innerWidth = 1280;
  globalThis.innerHeight = 800;
  globalThis.location = Object.assign(
    {hash: '', search: '', pathname: '/ui', origin: 'http://localhost:7070'},
    o.location || {}
  );
  globalThis.history = {
    pushState: (_s, _t, h) => { globalThis.location.hash = h; },
    replaceState: (_s, _t, h) => { globalThis.location.hash = h; }
  };
  globalThis.addEventListener = () => {};
  globalThis.removeEventListener = () => {};
  if (o.raf === 'timer') {
    globalThis.requestAnimationFrame = fn => setTimeout(() => fn(Date.now()), 0);
    globalThis.cancelAnimationFrame = id => clearTimeout(id);
  } else if (typeof o.raf === 'function') {
    globalThis.requestAnimationFrame = o.raf;
    globalThis.cancelAnimationFrame = o.cancelRaf || (() => {});
  } else {
    globalThis.requestAnimationFrame = () => 1;
    globalThis.cancelAnimationFrame = () => {};
  }

  return {FakeNode, FakeText, FakeEl, docEl, bodyEl, docListeners, lsMap};
}

function loadUiFiles(uiRoot, files) {
  for (const rel of files) {
    const full = path.join(uiRoot, rel);
    const src = fs.readFileSync(full, 'utf8');
    vm.runInThisContext(';(function(){' + src + '\n})();', {filename: rel});
  }
}

module.exports = {FakeNode, FakeText, FakeEl, installDom, loadUiFiles};
