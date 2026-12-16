/**
 * Zero-dependency 3D STL Canvas Viewer (binary + ASCII STL).
 * Drag to orbit, scroll to zoom. Renders Claude-generated 3D models immediately.
 */
(function (root) {
  'use strict';

  function parseSTL(buffer) {
    var view = new DataView(buffer);
    var isBinary = false;
    if (buffer.byteLength >= 84) {
      var n = view.getUint32(80, true);
      if (84 + n * 50 === buffer.byteLength) {
        isBinary = true;
      } else {
        var hdr = new TextDecoder().decode(new Uint8Array(buffer, 0, Math.min(80, buffer.byteLength)));
        isBinary = !hdr.trim().startsWith('solid');
      }
    }

    var tris = [];
    var minX = Infinity, minY = Infinity, minZ = Infinity;
    var maxX = -Infinity, maxY = -Infinity, maxZ = -Infinity;

    function track(x, y, z) {
      if (x < minX) minX = x; if (x > maxX) maxX = x;
      if (y < minY) minY = y; if (y > maxY) maxY = y;
      if (z < minZ) minZ = z; if (z > maxZ) maxZ = z;
    }

    if (isBinary) {
      var count = Math.min(view.getUint32(80, true), Math.floor((buffer.byteLength - 84) / 50));
      // Subsample very dense meshes (>18k tris) for smooth 60fps canvas interaction
      var step = count > 18000 ? Math.ceil(count / 18000) : 1;
      for (var i = 0; i < count; i += step) {
        var off = 84 + i * 50;
        var v0 = [view.getFloat32(off + 12, true), view.getFloat32(off + 16, true), view.getFloat32(off + 20, true)];
        var v1 = [view.getFloat32(off + 24, true), view.getFloat32(off + 28, true), view.getFloat32(off + 32, true)];
        var v2 = [view.getFloat32(off + 36, true), view.getFloat32(off + 40, true), view.getFloat32(off + 44, true)];
        track(v0[0], v0[1], v0[2]); track(v1[0], v1[1], v1[2]); track(v2[0], v2[1], v2[2]);
        tris.push([v0, v1, v2]);
      }
    } else {
      var text = new TextDecoder().decode(new Uint8Array(buffer));
      var re = /vertex\s+([-+0-9.eE]+)\s+([-+0-9.eE]+)\s+([-+0-9.eE]+)/g;
      var m, cur = [];
      while ((m = re.exec(text)) !== null) {
        var v = [parseFloat(m[1]), parseFloat(m[2]), parseFloat(m[3])];
        track(v[0], v[1], v[2]);
        cur.push(v);
        if (cur.length === 3) {
          tris.push(cur);
          cur = [];
        }
      }
    }

    var cx = (minX + maxX) / 2;
    var cy = (minY + maxY) / 2;
    var cz = (minZ + maxZ) / 2;
    var radius = Math.max(maxX - minX, maxY - minY, maxZ - minZ, 1) * 0.55;

    var normalized = tris.map(function (t) {
      return t.map(function (v) {
        return [(v[0] - cx) / radius, (v[1] - cy) / radius, (v[2] - cz) / radius];
      });
    });

    return { tris: normalized };
  }

  function STLViewer(canvas) {
    this.canvas = canvas;
    this.ctx = canvas.getContext('2d');
    this.mesh = null;
    this.rotX = -0.55;
    this.rotZ = 0.65;
    this.zoom = 1.0;
    this.dragging = false;
    this.lastX = 0;
    this.lastY = 0;

    var self = this;
    canvas.addEventListener('pointerdown', function (e) {
      self.dragging = true;
      self.lastX = e.clientX;
      self.lastY = e.clientY;
      canvas.setPointerCapture(e.pointerId);
    });
    canvas.addEventListener('pointermove', function (e) {
      if (!self.dragging) return;
      self.rotZ += (e.clientX - self.lastX) * 0.01;
      self.rotX += (e.clientY - self.lastY) * 0.01;
      self.lastX = e.clientX;
      self.lastY = e.clientY;
      self.render();
    });
    canvas.addEventListener('pointerup', function () { self.dragging = false; });
    canvas.addEventListener('wheel', function (e) {
      e.preventDefault();
      self.zoom = Math.max(0.45, Math.min(2.4, self.zoom * (e.deltaY > 0 ? 0.92 : 1.08)));
      self.render();
    }, { passive: false });
  }

  STLViewer.prototype.loadBuffer = function (buffer) {
    this.mesh = parseSTL(buffer);
    this.rotX = -0.55;
    this.rotZ = 0.65;
    this.zoom = 1.0;
    this.render();
  };

  STLViewer.prototype.render = function () {
    var canvas = this.canvas;
    var ctx = this.ctx;
    var dpr = window.devicePixelRatio || 1;
    var rect = canvas.getBoundingClientRect();
    var w = Math.max(260, Math.floor(rect.width || 420));
    var h = Math.max(220, Math.floor(rect.height || 300));
    if (canvas.width !== w * dpr || canvas.height !== h * dpr) {
      canvas.width = w * dpr;
      canvas.height = h * dpr;
    }
    ctx.setTransform(dpr, 0, 0, dpr, 0, 0);

    // Background gradient + subtle build plate grid
    var grad = ctx.createLinearGradient(0, 0, 0, h);
    grad.addColorStop(0, '#0f172a');
    grad.addColorStop(1, '#090d16');
    ctx.fillStyle = grad;
    ctx.fillRect(0, 0, w, h);

    if (!this.mesh || !this.mesh.tris.length) {
      ctx.fillStyle = '#64748b';
      ctx.font = '13px ui-monospace, monospace';
      ctx.textAlign = 'center';
      ctx.fillText('Select or drop a .stl model to preview', w / 2, h / 2);
      return;
    }

    var cz = Math.cos(this.rotZ), sz = Math.sin(this.rotZ);
    var cx = Math.cos(this.rotX), sx = Math.sin(this.rotX);
    var scale = Math.min(w, h) * 0.36 * this.zoom;
    var ox = w / 2, oy = h / 2;
    var camDist = 3.8;

    function transform(v) {
      var x1 = v[0] * cz - v[1] * sz;
      var y1 = v[0] * sz + v[1] * cz;
      var z1 = v[2];
      var y2 = y1 * cx - z1 * sx;
      var z2 = y1 * sx + z1 * cx;
      return [x1, y2, z2];
    }

    var projected = [];
    var tris = this.mesh.tris;
    for (var i = 0; i < tris.length; i++) {
      var a = transform(tris[i][0]);
      var b = transform(tris[i][1]);
      var c = transform(tris[i][2]);
      var ux = b[0] - a[0], uy = b[1] - a[1], uz = b[2] - a[2];
      var wx = c[0] - a[0], wy = c[1] - a[1], wz = c[2] - a[2];
      var nx = uy * wz - uz * wy;
      var ny = uz * wx - ux * wz;
      var nz = ux * wy - uy * wx;
      var nl = Math.sqrt(nx * nx + ny * ny + nz * nz) || 1;
      nx /= nl; ny /= nl; nz /= nl;

      var depth = (a[2] + b[2] + c[2]) / 3;
      // Key light from top-front-right
      var light = Math.max(0.18, Math.abs(nx * 0.45 - ny * 0.35 + nz * 0.82));
      var pa = [ox + (a[0] * scale * camDist) / (camDist - a[2]), oy - (a[1] * scale * camDist) / (camDist - a[2])];
      var pb = [ox + (b[0] * scale * camDist) / (camDist - b[2]), oy - (b[1] * scale * camDist) / (camDist - b[2])];
      var pc = [ox + (c[0] * scale * camDist) / (camDist - c[2]), oy - (c[1] * scale * camDist) / (camDist - c[2])];
      projected.push({ depth: depth, light: light, pa: pa, pb: pb, pc: pc });
    }

    projected.sort(function (p, q) { return p.depth - q.depth; });

    for (var j = 0; j < projected.length; j++) {
      var f = projected[j];
      var r = Math.round(32 + f.light * 70);
      var g = Math.round(118 + f.light * 120);
      var bl = Math.round(190 + f.light * 60);
      ctx.beginPath();
      ctx.moveTo(f.pa[0], f.pa[1]);
      ctx.lineTo(f.pb[0], f.pb[1]);
      ctx.lineTo(f.pc[0], f.pc[1]);
      ctx.closePath();
      ctx.fillStyle = 'rgb(' + r + ',' + g + ',' + bl + ')';
      ctx.fill();
      ctx.strokeStyle = 'rgba(15, 23, 42, 0.16)';
      ctx.lineWidth = 0.5;
      ctx.stroke();
    }
  };

  root.AdosiaSTLViewer = STLViewer;
}(window));
