'use strict';
Cart.lib = Cart.lib || {};
var L = Cart.lib.layout = Cart.lib.layout || {};

function panZoom(svg, opts) {
  opts = opts || {};
  var vb = {x: -400, y: -250, w: 800, h: 500};
  var minW = opts.minW || 10, maxW = opts.maxW || 2e6;
  var drag = null, listeners = [], moved = false;

  function size() {
    var r = svg.getBoundingClientRect();
    return {left: r.left, top: r.top, w: r.width || 800, h: r.height || 500};
  }
  function apply(user) {
    if (user) moved = true;
    svg.setAttribute('viewBox', [vb.x, vb.y, vb.w, vb.h].map(function (v) { return Math.round(v * 100) / 100; }).join(' '));
    if (opts.onChange) opts.onChange(vb, user);
  }
  function matchAspect() {
    var s = size(), aspect = s.w / s.h;
    var cx = vb.x + vb.w / 2, cy = vb.y + vb.h / 2;
    if (vb.w / vb.h < aspect) vb.w = vb.h * aspect; else vb.h = vb.w / aspect;
    vb.x = cx - vb.w / 2; vb.y = cy - vb.h / 2;
  }
  function toWorld(clientX, clientY) {
    var s = size();
    return {x: vb.x + (clientX - s.left) * vb.w / s.w, y: vb.y + (clientY - s.top) * vb.h / s.h};
  }
  function zoom(factor, cx, cy, user) {
    var w = Math.max(minW, Math.min(maxW, vb.w * factor));
    factor = w / vb.w;
    if (cx === undefined) { cx = vb.x + vb.w / 2; cy = vb.y + vb.h / 2; }
    vb.x = cx - (cx - vb.x) * factor;
    vb.y = cy - (cy - vb.y) * factor;
    vb.w *= factor; vb.h *= factor;
    apply(user !== false);
  }
  function on(target, type, fn, o) { target.addEventListener(type, fn, o); listeners.push([target, type, fn, o]); }
  function isBackground(t) {
    if (t === svg) return true;
    if (!t || !t.closest) return false;
    if (opts.isBackground) return opts.isBackground(t);
    return !!t.closest('[data-bg]');
  }

  on(svg, 'wheel', function (ev) {
    ev.preventDefault();
    var p = toWorld(ev.clientX, ev.clientY);
    var delta = ev.deltaMode === 1 ? ev.deltaY * 16 : ev.deltaY;
    zoom(Math.exp(Math.max(-60, Math.min(60, delta)) * 0.0025), p.x, p.y, true);
  }, {passive: false});
  on(svg, 'pointerdown', function (ev) {
    if (ev.button !== 0 || !isBackground(ev.target)) return;
    var s = size();
    drag = {id: ev.pointerId, x: ev.clientX, y: ev.clientY, vx: vb.x, vy: vb.y, k: vb.w / s.w, moved: false};
    if (svg.setPointerCapture) svg.setPointerCapture(ev.pointerId);
    svg.classList.add('panning');
  });
  on(svg, 'pointermove', function (ev) {
    if (!drag || ev.pointerId !== drag.id) return;
    var dx = ev.clientX - drag.x, dy = ev.clientY - drag.y;
    if (!drag.moved && Math.abs(dx) + Math.abs(dy) < 3) return;
    drag.moved = true;
    vb.x = drag.vx - dx * drag.k;
    vb.y = drag.vy - dy * drag.k;
    apply(true);
  });
  function endDrag(ev) {
    if (!drag || ev.pointerId !== drag.id) return;
    var wasMoved = drag.moved;
    drag = null;
    svg.classList.remove('panning');
    if (!wasMoved && opts.onBackgroundClick) opts.onBackgroundClick(ev);
  }
  on(svg, 'pointerup', endDrag);
  on(svg, 'pointercancel', endDrag);
  var ro = null;
  if (typeof ResizeObserver === 'function') {
    ro = new ResizeObserver(function () { matchAspect(); apply(false); });
    ro.observe(svg);
  }

  var api = {
    get: function () { return {x: vb.x, y: vb.y, w: vb.w, h: vb.h}; },
    set: function (v, user) { vb = {x: v.x, y: v.y, w: v.w, h: v.h}; matchAspect(); apply(!!user); return api; },
    fit: function (box, pad, user) {
      var s = size();
      vb = L.fit(box, s.w, s.h, pad === undefined ? 20 : pad);
      if (opts.maxFitScale) {
        var minWidth = s.w / opts.maxFitScale;
        if (vb.w < minWidth) api.centerOn(box.x + box.w / 2, box.y + box.h / 2, minWidth, user);
      }
      apply(!!user);
      return api;
    },
    centerOn: function (x, y, w, user) {
      if (w) { var r = vb.h / vb.w; vb.w = w; vb.h = w * r; }
      vb.x = x - vb.w / 2; vb.y = y - vb.h / 2;
      apply(!!user);
      return api;
    },
    zoom: function (factor) { zoom(factor, undefined, undefined, true); return api; },
    scale: function () { return size().w / vb.w; },
    toWorld: toWorld,
    userMoved: function () { return moved; },
    resetUserMoved: function () { moved = false; },
    destroy: function () {
      listeners.forEach(function (l) { l[0].removeEventListener(l[1], l[2], l[3]); });
      listeners = [];
      if (ro) ro.disconnect();
    }
  };
  matchAspect();
  apply(false);
  return api;
}

function suppressNextClick() {
  function kill(ev) { ev.stopPropagation(); ev.preventDefault(); window.removeEventListener('click', kill, true); }
  window.addEventListener('click', kill, true);
  setTimeout(function () { window.removeEventListener('click', kill, true); }, 400);
}

L.panZoom = panZoom;
L.suppressNextClick = suppressNextClick;
