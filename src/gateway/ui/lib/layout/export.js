'use strict';
Cart.lib = Cart.lib || {};
var L = Cart.lib.layout = Cart.lib.layout || {};

var STYLE_PROPS = ['fill', 'fill-opacity', 'stroke', 'stroke-width', 'stroke-dasharray', 'stroke-opacity', 'opacity',
  'font-family', 'font-size', 'font-weight', 'font-style', 'display', 'visibility', 'paint-order', 'text-decoration'];
var MAX_PX = 8192;

function serialize(svg, scale) {
  var clone = svg.cloneNode(true);
  var src = [svg].concat(Array.prototype.slice.call(svg.querySelectorAll('*')));
  var dst = [clone].concat(Array.prototype.slice.call(clone.querySelectorAll('*')));
  src.forEach(function (el, i) {
    var cs = window.getComputedStyle(el);
    var target = dst[i];
    STYLE_PROPS.forEach(function (p) {
      var v = cs.getPropertyValue(p);
      if (v) target.style.setProperty(p, v);
    });
    target.removeAttribute('tabindex');
  });
  var vb = (svg.getAttribute('viewBox') || '0 0 800 500').split(/\s+/).map(Number);
  var k = scale || 1;
  var w = Math.min(MAX_PX, Math.max(1, Math.round(vb[2] * k))), h = Math.min(MAX_PX, Math.max(1, Math.round(vb[3] * k)));
  clone.setAttribute('width', String(w));
  clone.setAttribute('height', String(h));
  var bg = window.getComputedStyle(document.body).backgroundColor || '#fff';
  var rect = Cart.dom.svg('rect', {x: vb[0], y: vb[1], width: vb[2], height: vb[3], fill: bg});
  clone.insertBefore(rect, clone.firstChild);
  return {xml: new XMLSerializer().serializeToString(clone), width: w, height: h};
}

function download(blob, name) {
  var url = URL.createObjectURL(blob);
  var a = Cart.dom.h('a', {href: url, download: name});
  document.body.appendChild(a);
  a.click();
  document.body.removeChild(a);
  setTimeout(function () { URL.revokeObjectURL(url); }, 2000);
}

function exportSvg(svg, name) {
  var out = serialize(svg, 1);
  download(new Blob([out.xml], {type: 'image/svg+xml'}), name || 'graph.svg');
  return Promise.resolve(name);
}

function exportPng(svg, name, scale) {
  return new Promise(function (resolve, reject) {
    var vb = (svg.getAttribute('viewBox') || '0 0 800 500').split(/\s+/).map(Number);
    var pixels = svg.getBoundingClientRect().width || 800;
    var k = (scale || 2) * pixels / Math.max(1, vb[2]);
    var out = serialize(svg, k);
    var img = new Image();
    img.onload = function () {
      var canvas = Cart.dom.h('canvas', {width: out.width, height: out.height});
      var g = canvas.getContext('2d');
      g.drawImage(img, 0, 0, out.width, out.height);
      canvas.toBlob(function (blob) {
        if (!blob) { reject(new Error('PNG encoding failed')); return; }
        download(blob, name || 'graph.png');
        resolve(name);
      }, 'image/png');
    };
    img.onerror = function () { reject(new Error('Could not rasterize the SVG')); };
    img.src = 'data:image/svg+xml;charset=utf-8,' + encodeURIComponent(out.xml);
  });
}

L.exportSvg = exportSvg;
L.exportPng = exportPng;
L.serializeSvg = serialize;
