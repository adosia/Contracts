/**
 * Adosia Space Fab — Studio 3D Print-Bed STL Viewer (zero dependencies).
 * Features perspective Bambu-style build plate, live filament color shading,
 * smooth turntable orbit, wireframe toggle, and drag/scroll camera controls.
 */
(function (root) {
  'use strict';

  function hexToRgb(hex) {
    var clean = String(hex || '#f97316').replace('#', '');
    if (clean.length === 3) {
      clean = clean[0] + clean[0] + clean[1] + clean[1] + clean[2] + clean[2];
    }
    var n = parseInt(clean, 16);
    if (isNaN(n)) return [249, 115, 22];
    return [(n >> 16) & 255, (n >> 8) & 255, n & 255];
  }

  function parseRawSTL(buffer) {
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
      var step = count > 14000 ? Math.ceil(count / 14000) : 1;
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

    return { tris: tris, minX: minX, maxX: maxX, minY: minY, maxY: maxY, minZ: minZ, maxZ: maxZ };
  }

  function parseSTL(buffer) {
    var raw = parseRawSTL(buffer);
    var cx = (raw.minX + raw.maxX) / 2;
    var cy = (raw.minY + raw.maxY) / 2;
    var radius = Math.max(raw.maxX - raw.minX, raw.maxY - raw.minY, raw.maxZ - raw.minZ, 1) * 0.52;

    var normalized = raw.tris.map(function (t) {
      return t.map(function (v) {
        return [(v[0] - cx) / radius, (v[1] - cy) / radius, (v[2] - raw.minZ) / radius];
      });
    });

    return { tris: normalized, heightNorm: (raw.maxZ - raw.minZ) / radius };
  }

  function layoutMultiSTL(buffers) {
    var parts = buffers.map(parseRawSTL).filter(function (p) { return p.tris.length > 0; });
    if (!parts.length) return { tris: [], heightNorm: 0.4 };

    // Arrange parts cleanly in a 2-column grid on the build plate (Z = 0)
    var cols = Math.ceil(Math.sqrt(parts.length));
    var cellW = 0, cellD = 0;
    parts.forEach(function (p) {
      cellW = Math.max(cellW, (p.maxX - p.minX) + 14);
      cellD = Math.max(cellD, (p.maxY - p.minY) + 14);
    });
    var rows = Math.ceil(parts.length / cols);

    var combined = [];
    var minX = Infinity, minY = Infinity, maxX = -Infinity, maxY = -Infinity, maxZ = 0;

    parts.forEach(function (p, idx) {
      var col = idx % cols;
      var row = Math.floor(idx / cols);
      var targetX = (col - (cols - 1) / 2) * cellW;
      var targetY = (row - (rows - 1) / 2) * cellD;
      var pcx = (p.minX + p.maxX) / 2;
      var pcy = (p.minY + p.maxY) / 2;
      var step = p.tris.length > 4500 ? Math.ceil(p.tris.length / 4500) : 1;

      for (var i = 0; i < p.tris.length; i += step) {
        var tri = p.tris[i].map(function (v) {
          var x = (v[0] - pcx) + targetX;
          var y = (v[1] - pcy) + targetY;
          var z = v[2] - p.minZ;
          if (x < minX) minX = x; if (x > maxX) maxX = x;
          if (y < minY) minY = y; if (y > maxY) maxY = y;
          if (z > maxZ) maxZ = z;
          return [x, y, z];
        });
        combined.push(tri);
      }
    });

    var cx = (minX + maxX) / 2;
    var cy = (minY + maxY) / 2;
    var radius = Math.max(maxX - minX, maxY - minY, maxZ, 1) * 0.48;
    var normalized = combined.map(function (t) {
      return t.map(function (v) {
        return [(v[0] - cx) / radius, (v[1] - cy) / radius, v[2] / radius];
      });
    });
    return { tris: normalized, heightNorm: maxZ / radius };
  }

  function STLViewer(canvas) {
    this.canvas = canvas;
    this.ctx = canvas.getContext('2d');
    this.mesh = null;
    this.colorRgb = hexToRgb('#27272a');
    this.wireframe = false;
    this.spinning = true;
    this.rotX = -0.52;
    this.rotZ = 0.65;
    this.zoom = 1.0;
    this.dragging = false;
    this.lastX = 0;
    this.lastY = 0;
    this._raf = null;

    var self = this;
    canvas.addEventListener('pointerdown', function (e) {
      self.dragging = true;
      self.spinning = false;
      self.lastX = e.clientX;
      self.lastY = e.clientY;
      canvas.setPointerCapture(e.pointerId);
      if (self.onSpinChange) self.onSpinChange(false);
    });
    canvas.addEventListener('pointermove', function (e) {
      if (!self.dragging) return;
      self.rotZ += (e.clientX - self.lastX) * 0.009;
      self.rotX = Math.max(-1.45, Math.min(-0.12, self.rotX + (e.clientY - self.lastY) * 0.009));
      self.lastX = e.clientX;
      self.lastY = e.clientY;
      self.render();
    });
    canvas.addEventListener('pointerup', function () { self.dragging = false; });
    canvas.addEventListener('wheel', function (e) {
      e.preventDefault();
      self.zoom = Math.max(0.55, Math.min(2.2, self.zoom * (e.deltaY > 0 ? 0.93 : 1.07)));
      self.render();
    }, { passive: false });

    window.addEventListener('resize', function () { self.render(); });
    this._loop();
  }

  STLViewer.prototype._loop = function () {
    var self = this;
    function frame() {
      if (self.spinning && self.mesh && !self.dragging) {
        self.rotZ += 0.0045;
        self.render();
      }
      self._raf = requestAnimationFrame(frame);
    }
    this._raf = requestAnimationFrame(frame);
  };

  STLViewer.prototype.setColor = function (hex) {
    this.colorRgb = hexToRgb(hex);
    this.render();
  };

  STLViewer.prototype.setWireframe = function (flag) {
    this.wireframe = !!flag;
    this.render();
  };

  STLViewer.prototype.setSpinning = function (flag) {
    this.spinning = !!flag;
    if (this.onSpinChange) this.onSpinChange(this.spinning);
  };

  STLViewer.prototype.resetCamera = function () {
    this.rotX = -0.52;
    this.rotZ = 0.65;
    this.zoom = 1.0;
    this.render();
  };

  STLViewer.prototype.loadBuffer = function (buffer) {
    this.mesh = parseSTL(buffer);
    this.resetCamera();
    this.render();
  };

  STLViewer.prototype.loadMultipleBuffers = function (buffers) {
    this.mesh = layoutMultiSTL(buffers);
    this.resetCamera();
    this.render();
  };

  STLViewer.prototype.render = function () {
    var canvas = this.canvas;
    var ctx = this.ctx;
    var dpr = window.devicePixelRatio || 1;
    var rect = canvas.getBoundingClientRect();
    var w = Math.max(280, Math.floor(rect.width || 620));
    var h = Math.max(260, Math.floor(rect.height || 460));
    if (canvas.width !== w * dpr || canvas.height !== h * dpr) {
      canvas.width = w * dpr;
      canvas.height = h * dpr;
    }
    ctx.setTransform(dpr, 0, 0, dpr, 0, 0);

    // Warm obsidian studio backdrop with subtle radial spotlight
    var rad = ctx.createRadialGradient(w * 0.5, h * 0.44, 30, w * 0.5, h * 0.52, Math.max(w, h) * 0.72);
    rad.addColorStop(0, '#18181f');
    rad.addColorStop(0.6, '#0e0e13');
    rad.addColorStop(1, '#08080b');
    ctx.fillStyle = rad;
    ctx.fillRect(0, 0, w, h);

    var cz = Math.cos(this.rotZ), sz = Math.sin(this.rotZ);
    var cx = Math.cos(this.rotX), sx = Math.sin(this.rotX);
    var scale = Math.min(w, h) * 0.34 * this.zoom;
    var ox = w * 0.5;
    var zLift = this.mesh ? Math.min(0.85, this.mesh.heightNorm * 0.45) : 0.4;
    var oy = h * 0.56;
    var camDist = 4.6;

    function project(v) {
      var x0 = v[0];
      var y0 = v[1];
      var z0 = v[2] - zLift;
      var x1 = x0 * cz - y0 * sz;
      var y1 = x0 * sz + y0 * cz;
      var y2 = y1 * cx - z0 * sx;
      var z2 = y1 * sx + z0 * cx;
      var persp = (scale * camDist) / Math.max(1.2, camDist - z2);
      return [ox + x1 * persp, oy - y2 * persp, z2];
    }

    // Draw Bambu-style heated PEI build plate at Z = 0
    var plateHalf = 1.45;
    var corners = [
      project([-plateHalf, -plateHalf, 0]),
      project([plateHalf, -plateHalf, 0]),
      project([plateHalf, plateHalf, 0]),
      project([-plateHalf, plateHalf, 0]),
    ];
    ctx.beginPath();
    ctx.moveTo(corners[0][0], corners[0][1]);
    ctx.lineTo(corners[1][0], corners[1][1]);
    ctx.lineTo(corners[2][0], corners[2][1]);
    ctx.lineTo(corners[3][0], corners[3][1]);
    ctx.closePath();
    ctx.fillStyle = 'rgba(24, 24, 29, 0.92)';
    ctx.fill();
    ctx.strokeStyle = 'rgba(255, 255, 255, 0.14)';
    ctx.lineWidth = 1.2;
    ctx.stroke();

    // Precision grid lines on build plate
    var steps = 8;
    ctx.lineWidth = 0.75;
    for (var g = 1; g < steps; g++) {
      var t = -plateHalf + (2 * plateHalf * g) / steps;
      var isMid = g === steps / 2;
      ctx.strokeStyle = isMid ? 'rgba(249, 115, 22, 0.22)' : 'rgba(255, 255, 255, 0.055)';
      var a1 = project([t, -plateHalf, 0]), a2 = project([t, plateHalf, 0]);
      ctx.beginPath(); ctx.moveTo(a1[0], a1[1]); ctx.lineTo(a2[0], a2[1]); ctx.stroke();
      var b1 = project([-plateHalf, t, 0]), b2 = project([plateHalf, t, 0]);
      ctx.beginPath(); ctx.moveTo(b1[0], b1[1]); ctx.lineTo(b2[0], b2[1]); ctx.stroke();
    }

    if (!this.mesh || !this.mesh.tris.length) {
      ctx.fillStyle = '#71717a';
      ctx.font = '13px -apple-system, BlinkMacSystemFont, sans-serif';
      ctx.textAlign = 'center';
      ctx.fillText('Drop a Claude .STL file onto the build plate', w / 2, h / 2);
      return;
    }

    // Soft contact shadow under part
    var sh = project([0, 0, 0]);
    var shGrad = ctx.createRadialGradient(sh[0], sh[1], 4, sh[0], sh[1], scale * 0.95);
    shGrad.addColorStop(0, 'rgba(0, 0, 0, 0.55)');
    shGrad.addColorStop(1, 'rgba(0, 0, 0, 0)');
    ctx.fillStyle = shGrad;
    ctx.beginPath();
    ctx.ellipse(sh[0], sh[1], scale * 0.85, scale * 0.42, 0, 0, Math.PI * 2);
    ctx.fill();

    // Transform & shade triangles
    var baseR = this.colorRgb[0], baseG = this.colorRgb[1], baseB = this.colorRgb[2];
    var projected = [];
    var tris = this.mesh.tris;

    for (var i = 0; i < tris.length; i++) {
      var pa = project(tris[i][0]);
      var pb = project(tris[i][1]);
      var pc = project(tris[i][2]);

      // Compute world-rotated normal for crisp three-point studio lighting
      var v0 = tris[i][0], v1 = tris[i][1], v2 = tris[i][2];
      var r0 = [(v0[0] * cz - v0[1] * sz), (v0[0] * sz + v0[1] * cz) * cx - v0[2] * sx, (v0[0] * sz + v0[1] * cz) * sx + v0[2] * cx];
      var r1 = [(v1[0] * cz - v1[1] * sz), (v1[0] * sz + v1[1] * cz) * cx - v1[2] * sx, (v1[0] * sz + v1[1] * cz) * sx + v1[2] * cx];
      var r2 = [(v2[0] * cz - v2[1] * sz), (v2[0] * sz + v2[1] * cz) * cx - v2[2] * sx, (v2[0] * sz + v2[1] * cz) * sx + v2[2] * cx];

      var ux = r1[0] - r0[0], uy = r1[1] - r0[1], uz = r1[2] - r0[2];
      var wx = r2[0] - r0[0], wy = r2[1] - r0[1], wz = r2[2] - r0[2];
      var nx = uy * wz - uz * wy;
      var ny = uz * wx - ux * wz;
      var nz = ux * wy - uy * wx;
      var nl = Math.sqrt(nx * nx + ny * ny + nz * nz) || 1;
      nx /= nl; ny /= nl; nz /= nl;

      // Key light + subtle cool rim light + specular highlight
      var key = Math.max(0, nx * 0.42 + ny * 0.58 + nz * 0.70);
      var fill = Math.max(0, -nx * 0.55 + ny * 0.25 + nz * 0.35) * 0.32;
      var spec = Math.pow(Math.max(0, Math.abs(nx * 0.35 + ny * 0.45 + nz * 0.82)), 18) * 0.28;
      var shade = 0.26 + key * 0.72 + fill;
      var depth = (pa[2] + pb[2] + pc[2]) / 3;

      projected.push({ depth: depth, shade: shade, spec: spec, pa: pa, pb: pb, pc: pc });
    }

    projected.sort(function (p, q) { return p.depth - q.depth; });

    for (var j = 0; j < projected.length; j++) {
      var f = projected[j];
      ctx.beginPath();
      ctx.moveTo(f.pa[0], f.pa[1]);
      ctx.lineTo(f.pb[0], f.pb[1]);
      ctx.lineTo(f.pc[0], f.pc[1]);
      ctx.closePath();

      if (this.wireframe) {
        ctx.fillStyle = 'rgba(249, 115, 22, 0.08)';
        ctx.fill();
        ctx.strokeStyle = 'rgba(249, 115, 22, 0.55)';
        ctx.lineWidth = 0.7;
        ctx.stroke();
      } else {
        var r = Math.min(255, Math.round(baseR * f.shade + 255 * f.spec));
        var g = Math.min(255, Math.round(baseG * f.shade + 255 * f.spec));
        var b = Math.min(255, Math.round(baseB * f.shade + 255 * f.spec));
        ctx.fillStyle = 'rgb(' + r + ',' + g + ',' + b + ')';
        ctx.fill();
      }
    }
  };

  root.AdosiaSTLViewer = STLViewer;
}(window));
