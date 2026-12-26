/**
 * Adosia Space Fab - Hardware-Accelerated WebGL 3D Print-Bed STL Viewer (zero deps).
 *
 * Uses a real GPU depth buffer (gl.DEPTH_TEST), per-fragment studio lighting,
 * zero triangle skipping, zero 2D-canvas anti-alias seams, and Z-up 3D-printing
 * PEI build-plate rendering. Supports single STLs and multi-part Kit layouts.
 */
(function (root) {
  'use strict';

  function hexToRgb01(hex) {
    var clean = String(hex || '#f97316').replace('#', '');
    if (clean.length === 3) {
      clean = clean[0] + clean[0] + clean[1] + clean[1] + clean[2] + clean[2];
    }
    var n = parseInt(clean, 16);
    if (isNaN(n)) return [0.976, 0.451, 0.086];
    return [((n >> 16) & 255) / 255, ((n >> 8) & 255) / 255, (n & 255) / 255];
  }

  // ---------------------------------------------------------------------------
  // Minimal 4x4 Column-Major Matrix Math (Z-up right-handed)
  // ---------------------------------------------------------------------------

  function mat4Perspective(fovRad, aspect, near, far) {
    var f = 1.0 / Math.tan(fovRad / 2);
    var nf = 1 / (near - far);
    return new Float32Array([
      f / aspect, 0, 0, 0,
      0, f, 0, 0,
      0, 0, (far + near) * nf, -1,
      0, 0, (2 * far * near) * nf, 0,
    ]);
  }

  function mat4LookAt(eye, target, up) {
    var zx = eye[0] - target[0], zy = eye[1] - target[1], zz = eye[2] - target[2];
    var zl = Math.hypot(zx, zy, zz) || 1;
    zx /= zl; zy /= zl; zz /= zl;

    var xx = up[1] * zz - up[2] * zy;
    var xy = up[2] * zx - up[0] * zz;
    var xz = up[0] * zy - up[1] * zx;
    var xl = Math.hypot(xx, xy, xz) || 1;
    xx /= xl; xy /= xl; xz /= xl;

    var yx = zy * xz - zz * xy;
    var yy = zz * xx - zx * xz;
    var yz = zx * xy - zy * xx;

    return new Float32Array([
      xx, yx, zx, 0,
      xy, yy, zy, 0,
      xz, yz, zz, 0,
      -(xx * eye[0] + xy * eye[1] + xz * eye[2]),
      -(yx * eye[0] + yy * eye[1] + yz * eye[2]),
      -(zx * eye[0] + zy * eye[1] + zz * eye[2]),
      1,
    ]);
  }

  function mat4Mul(a, b) {
    var out = new Float32Array(16);
    for (var col = 0; col < 4; col++) {
      for (var row = 0; row < 4; row++) {
        out[col * 4 + row] =
          a[0 * 4 + row] * b[col * 4 + 0] +
          a[1 * 4 + row] * b[col * 4 + 1] +
          a[2 * 4 + row] * b[col * 4 + 2] +
          a[3 * 4 + row] * b[col * 4 + 3];
      }
    }
    return out;
  }

  // ---------------------------------------------------------------------------
  // Binary & ASCII STL Parser (ZERO subsampling - keeps every triangle intact!)
  // ---------------------------------------------------------------------------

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

    var minX = Infinity, minY = Infinity, minZ = Infinity;
    var maxX = -Infinity, maxY = -Infinity, maxZ = -Infinity;
    var verts;

    if (isBinary) {
      var count = Math.min(view.getUint32(80, true), Math.floor((buffer.byteLength - 84) / 50));
      verts = new Float32Array(count * 9);
      var w = 0;
      for (var i = 0; i < count; i++) {
        var off = 84 + i * 50;
        for (var k = 0; k < 3; k++) {
          var x = view.getFloat32(off + 12 + k * 12, true);
          var y = view.getFloat32(off + 16 + k * 12, true);
          var z = view.getFloat32(off + 20 + k * 12, true);
          verts[w++] = x; verts[w++] = y; verts[w++] = z;
          if (x < minX) minX = x; if (x > maxX) maxX = x;
          if (y < minY) minY = y; if (y > maxY) maxY = y;
          if (z < minZ) minZ = z; if (z > maxZ) maxZ = z;
        }
      }
    } else {
      var text = new TextDecoder().decode(new Uint8Array(buffer));
      var re = /vertex\s+([-+0-9.eE]+)\s+([-+0-9.eE]+)\s+([-+0-9.eE]+)/g;
      var tmp = [];
      var m;
      while ((m = re.exec(text)) !== null) {
        var vx = parseFloat(m[1]), vy = parseFloat(m[2]), vz = parseFloat(m[3]);
        tmp.push(vx, vy, vz);
        if (vx < minX) minX = vx; if (vx > maxX) maxX = vx;
        if (vy < minY) minY = vy; if (vy > maxY) maxY = vy;
        if (vz < minZ) minZ = vz; if (vz > maxZ) maxZ = vz;
      }
      var usable = Math.floor(tmp.length / 9) * 9;
      verts = new Float32Array(tmp.slice(0, usable));
    }

    return { verts: verts, minX: minX, maxX: maxX, minY: minY, maxY: maxY, minZ: minZ, maxZ: maxZ };
  }

  function buildMeshBuffers(rawParts, accentFlags) {
    var parts = [];
    rawParts.forEach(function (p, i) {
      if (p && p.verts && p.verts.length >= 9) {
        parts.push({ raw: p, accent: (accentFlags && accentFlags[i]) ? 1.0 : ((rawParts.length > 1 && (i % 2 === 1)) ? 1.0 : 0.0) });
      }
    });
    if (!parts.length) return null;

    var cols = Math.ceil(Math.sqrt(parts.length));
    var cellW = 0, cellD = 0;
    if (parts.length > 1) {
      parts.forEach(function (entry) {
        var p = entry.raw;
        cellW = Math.max(cellW, (p.maxX - p.minX) + 14);
        cellD = Math.max(cellD, (p.maxY - p.minY) + 14);
      });
    }
    var rows = Math.ceil(parts.length / cols);

    var totalFloats = 0;
    parts.forEach(function (entry) { totalFloats += entry.raw.verts.length; });

    var positioned = new Float32Array(totalFloats);
    var colorMeta = new Float32Array((totalFloats / 3) * 2);
    var minX = Infinity, minY = Infinity, maxX = -Infinity, maxY = -Infinity, maxZ = 0;
    var cursor = 0;
    var metaCursor = 0;

    parts.forEach(function (entry, idx) {
      var p = entry.raw;
      var col = idx % cols;
      var row = Math.floor(idx / cols);
      var targetX = parts.length > 1 ? (col - (cols - 1) / 2) * cellW : 0;
      var targetY = parts.length > 1 ? (row - (rows - 1) / 2) * cellD : 0;
      var pcx = (p.minX + p.maxX) / 2;
      var pcy = (p.minY + p.maxY) / 2;
      var pzSpan = Math.max(0.001, p.maxZ - p.minZ);
      var v = p.verts;
      for (var i = 0; i < v.length; i += 3) {
        var x = (v[i] - pcx) + targetX;
        var y = (v[i + 1] - pcy) + targetY;
        var z = v[i + 2] - p.minZ;
        positioned[cursor++] = x;
        positioned[cursor++] = y;
        positioned[cursor++] = z;
        colorMeta[metaCursor++] = entry.accent;
        colorMeta[metaCursor++] = Math.max(0.0, Math.min(1.0, z / pzSpan));
        if (x < minX) minX = x; if (x > maxX) maxX = x;
        if (y < minY) minY = y; if (y > maxY) maxY = y;
        if (z > maxZ) maxZ = z;
      }
    });

    var cx = (minX + maxX) / 2;
    var cy = (minY + maxY) / 2;
    var span = Math.max(maxX - minX, maxY - minY, maxZ, 1);
    var scale = 1.65 / span;

    var normals = new Float32Array(totalFloats);
    for (var t = 0; t < totalFloats; t += 9) {
      for (var k = 0; k < 3; k++) {
        positioned[t + k * 3] = (positioned[t + k * 3] - cx) * scale;
        positioned[t + k * 3 + 1] = (positioned[t + k * 3 + 1] - cy) * scale;
        positioned[t + k * 3 + 2] = positioned[t + k * 3 + 2] * scale;
      }
      var ax = positioned[t], ay = positioned[t + 1], az = positioned[t + 2];
      var bx = positioned[t + 3], by = positioned[t + 4], bz = positioned[t + 5];
      var cxv = positioned[t + 6], cyv = positioned[t + 7], czv = positioned[t + 8];
      var ux = bx - ax, uy = by - ay, uz = bz - az;
      var wx = cxv - ax, wy = cyv - ay, wz = czv - az;
      var nx = uy * wz - uz * wy;
      var ny = uz * wx - ux * wz;
      var nz = ux * wy - uy * wx;
      var nl = Math.hypot(nx, ny, nz) || 1;
      nx /= nl; ny /= nl; nz /= nl;
      for (var k2 = 0; k2 < 3; k2++) {
        normals[t + k2 * 3] = nx;
        normals[t + k2 * 3 + 1] = ny;
        normals[t + k2 * 3 + 2] = nz;
      }
    }

    // Wireframe edge lines (3 edges = 6 vertices per triangle)
    var triCount = totalFloats / 9;
    var wire = new Float32Array(triCount * 18);
    var wo = 0;
    for (var j = 0; j < totalFloats; j += 9) {
      // v0-v1
      wire[wo++] = positioned[j];     wire[wo++] = positioned[j + 1]; wire[wo++] = positioned[j + 2];
      wire[wo++] = positioned[j + 3]; wire[wo++] = positioned[j + 4]; wire[wo++] = positioned[j + 5];
      // v1-v2
      wire[wo++] = positioned[j + 3]; wire[wo++] = positioned[j + 4]; wire[wo++] = positioned[j + 5];
      wire[wo++] = positioned[j + 6]; wire[wo++] = positioned[j + 7]; wire[wo++] = positioned[j + 8];
      // v2-v0
      wire[wo++] = positioned[j + 6]; wire[wo++] = positioned[j + 7]; wire[wo++] = positioned[j + 8];
      wire[wo++] = positioned[j];     wire[wo++] = positioned[j + 1]; wire[wo++] = positioned[j + 2];
    }

    return {
      positions: positioned,
      normals: normals,
      colorMeta: colorMeta,
      wire: wire,
      vertexCount: totalFloats / 3,
      wireVertexCount: wire.length / 3,
      heightNorm: maxZ * scale,
      partCount: parts.length,
    };
  }

  function buildFixedBedMeshBuffers(placedParts, bedSizeMm) {
    var bed = Number(bedSizeMm || 220);
    var halfBed = bed / 2;
    // Match WebGL PEI plate geometry [-1.32, +1.32] => 2.64 world units = bedSizeMm
    var mmScale = 2.64 / bed;
    var valid = [];
    var totalFloats = 0;
    (placedParts || []).forEach(function (entry) {
      if (entry && entry.raw && entry.raw.verts && entry.raw.verts.length >= 9) {
        valid.push(entry);
        totalFloats += entry.raw.verts.length;
      }
    });
    if (!valid.length || totalFloats < 9) return null;

    var positioned = new Float32Array(totalFloats);
    var colorMeta = new Float32Array((totalFloats / 3) * 2);
    var maxZ = 0;
    var cursor = 0;
    var metaCursor = 0;

    valid.forEach(function (entry) {
      var p = entry.raw;
      var pcx = (p.minX + p.maxX) / 2;
      var pcy = (p.minY + p.maxY) / 2;
      var pzSpan = Math.max(0.001, p.maxZ - p.minZ);
      var rot = !!entry.rotate90;
      var tx = Number(entry.cxMm || 0) - halfBed;
      var ty = halfBed - Number(entry.cyMm || 0);
      var accentVal = entry.accent ? 1.0 : 0.0;
      var v = p.verts;
      for (var i = 0; i < v.length; i += 3) {
        var lx = v[i] - pcx;
        var ly = v[i + 1] - pcy;
        var rx = rot ? -ly : lx;
        var ry = rot ? lx : ly;
        var x = (rx + tx) * mmScale;
        var y = (ry + ty) * mmScale;
        var z = (v[i + 2] - p.minZ) * mmScale;
        positioned[cursor++] = x;
        positioned[cursor++] = y;
        positioned[cursor++] = z;
        colorMeta[metaCursor++] = accentVal;
        colorMeta[metaCursor++] = Math.max(0.0, Math.min(1.0, (v[i + 2] - p.minZ) / pzSpan));
        if (z > maxZ) maxZ = z;
      }
    });

    var normals = new Float32Array(totalFloats);
    for (var t = 0; t < totalFloats; t += 9) {
      var ax = positioned[t], ay = positioned[t + 1], az = positioned[t + 2];
      var bx = positioned[t + 3], by = positioned[t + 4], bz = positioned[t + 5];
      var cxv = positioned[t + 6], cyv = positioned[t + 7], czv = positioned[t + 8];
      var ux = bx - ax, uy = by - ay, uz = bz - az;
      var wx = cxv - ax, wy = cyv - ay, wz = czv - az;
      var nx = uy * wz - uz * wy;
      var ny = uz * wx - ux * wz;
      var nz = ux * wy - uy * wx;
      var nl = Math.hypot(nx, ny, nz) || 1;
      nx /= nl; ny /= nl; nz /= nl;
      for (var k2 = 0; k2 < 3; k2++) {
        normals[t + k2 * 3] = nx;
        normals[t + k2 * 3 + 1] = ny;
        normals[t + k2 * 3 + 2] = nz;
      }
    }

    var triCount = totalFloats / 9;
    var wire = new Float32Array(triCount * 18);
    var wo = 0;
    for (var j = 0; j < totalFloats; j += 9) {
      wire[wo++] = positioned[j];     wire[wo++] = positioned[j + 1]; wire[wo++] = positioned[j + 2];
      wire[wo++] = positioned[j + 3]; wire[wo++] = positioned[j + 4]; wire[wo++] = positioned[j + 5];
      wire[wo++] = positioned[j + 3]; wire[wo++] = positioned[j + 4]; wire[wo++] = positioned[j + 5];
      wire[wo++] = positioned[j + 6]; wire[wo++] = positioned[j + 7]; wire[wo++] = positioned[j + 8];
      wire[wo++] = positioned[j + 6]; wire[wo++] = positioned[j + 7]; wire[wo++] = positioned[j + 8];
      wire[wo++] = positioned[j];     wire[wo++] = positioned[j + 1]; wire[wo++] = positioned[j + 2];
    }

    return {
      positions: positioned,
      normals: normals,
      colorMeta: colorMeta,
      wire: wire,
      vertexCount: totalFloats / 3,
      wireVertexCount: wire.length / 3,
      heightNorm: maxZ,
      partCount: valid.length,
    };
  }

  // ---------------------------------------------------------------------------
  // WebGL Shaders
  // ---------------------------------------------------------------------------

  var MESH_VS =
    'attribute vec3 aPos;\n' +
    'attribute vec3 aNorm;\n' +
    'attribute vec2 aColorMeta;\n' +
    'uniform mat4 uMVP;\n' +
    'varying vec3 vPos;\n' +
    'varying vec3 vNorm;\n' +
    'varying vec2 vColorMeta;\n' +
    'void main() {\n' +
    '  vPos = aPos;\n' +
    '  vNorm = aNorm;\n' +
    '  vColorMeta = aColorMeta;\n' +
    '  gl_Position = uMVP * vec4(aPos, 1.0);\n' +
    '}\n';

  var MESH_FS =
    'precision mediump float;\n' +
    'uniform vec3 uColor;\n' +
    'uniform vec3 uAccentColor;\n' +
    'uniform float uColorMode;\n' +
    'uniform vec3 uEye;\n' +
    'uniform float uAlpha;\n' +
    'varying vec3 vPos;\n' +
    'varying vec3 vNorm;\n' +
    'varying vec2 vColorMeta;\n' +
    'void main() {\n' +
    '  vec3 N = normalize(vNorm);\n' +
    '  if (!gl_FrontFacing) N = -N;\n' +
    '  vec3 V = normalize(uEye - vPos);\n' +
    '  vec3 baseCol = uColor;\n' +
    '  if (uColorMode > 1.5) {\n' +
    '    float topBand = step(0.82, vColorMeta.y);\n' +
    '    baseCol = mix(uColor, uAccentColor, topBand);\n' +
    '  } else if (uColorMode > 0.5) {\n' +
    '    baseCol = mix(uColor, uAccentColor, step(0.5, vColorMeta.x));\n' +
    '  }\n' +
    '  // Adaptive studio shading: crisp rim & specular catchlights on Matte Black, sculpted shading on White\n' +
    '  float luma = dot(baseCol, vec3(0.299, 0.587, 0.114));\n' +
    '  float darkBoost = clamp((0.35 - luma) * 2.4, 0.0, 1.0);\n' +
    '  float lightDamp = clamp((luma - 0.72) * 2.5, 0.0, 1.0);\n' +
    '  vec3 L1 = normalize(vec3(0.58, 0.42, 0.82));\n' +
    '  vec3 L2 = normalize(vec3(-0.72, -0.45, 0.52));\n' +
    '  vec3 L3 = normalize(vec3(-0.18, 0.74, 0.60));\n' +
    '  float diff1 = max(dot(N, L1), 0.0);\n' +
    '  float diff2 = max(dot(N, L2), 0.0) * 0.36;\n' +
    '  float diff3 = max(dot(N, L3), 0.0) * 0.24;\n' +
    '  vec3 H1 = normalize(L1 + V);\n' +
    '  vec3 H2 = normalize(L3 + V);\n' +
    '  float spec1 = pow(max(dot(N, H1), 0.0), 36.0) * (0.32 + 0.24 * darkBoost - 0.14 * lightDamp);\n' +
    '  float spec2 = pow(max(dot(N, H2), 0.0), 18.0) * (0.14 + 0.18 * darkBoost - 0.06 * lightDamp);\n' +
    '  float fresnel = pow(1.0 - max(dot(N, V), 0.0), 2.8) * (0.14 + 0.32 * darkBoost - 0.08 * lightDamp);\n' +
    '  // Grounded contact AO near the PEI build plate (z=0)\n' +
    '  float groundAO = smoothstep(0.0, 0.20, vPos.z) * 0.22 + 0.78;\n' +
    '  vec3 baseAmb = vec3(0.25 + 0.14 * darkBoost - 0.07 * lightDamp);\n' +
    '  vec3 warmKey = vec3(1.0, 0.98, 0.95) * (diff1 * (0.72 - 0.10 * lightDamp));\n' +
    '  vec3 coolFill = vec3(0.80, 0.90, 1.0) * (diff2 + diff3 * 0.75);\n' +
    '  vec3 rimTint = vec3(0.86, 0.92, 1.0) * fresnel;\n' +
    '  vec3 col = baseCol * (baseAmb + warmKey + coolFill) * groundAO + vec3(spec1 + spec2) + rimTint;\n' +
    '  gl_FragColor = vec4(clamp(col, 0.0, 1.0), uAlpha);\n' +
    '}\n';

  var FLAT_VS =
    'attribute vec3 aPos;\n' +
    'uniform mat4 uMVP;\n' +
    'void main() { gl_Position = uMVP * vec4(aPos, 1.0); }\n';

  var FLAT_FS =
    'precision mediump float;\n' +
    'uniform vec4 uColor;\n' +
    'void main() { gl_FragColor = uColor; }\n';

  function compileShader(gl, type, src) {
    var s = gl.createShader(type);
    gl.shaderSource(s, src);
    gl.compileShader(s);
    if (!gl.getShaderParameter(s, gl.COMPILE_STATUS)) {
      throw new Error(gl.getShaderInfoLog(s));
    }
    return s;
  }

  function createProgram(gl, vsSrc, fsSrc) {
    var p = gl.createProgram();
    gl.attachShader(p, compileShader(gl, gl.VERTEX_SHADER, vsSrc));
    gl.attachShader(p, compileShader(gl, gl.FRAGMENT_SHADER, fsSrc));
    gl.linkProgram(p);
    if (!gl.getProgramParameter(p, gl.LINK_STATUS)) {
      throw new Error(gl.getProgramInfoLog(p));
    }
    return p;
  }

  // ---------------------------------------------------------------------------
  // STLViewer Component
  // ---------------------------------------------------------------------------

  function STLViewer(canvas) {
    this.canvas = canvas;
    this.gl = canvas.getContext('webgl', { antialias: true, alpha: false, depth: true, preserveDrawingBuffer: true }) ||
              canvas.getContext('experimental-webgl', { antialias: true, alpha: false, depth: true, preserveDrawingBuffer: true });
    this.colorRgb = hexToRgb01('#27272a');
    this.accentRgb = hexToRgb01('#f97316');
    this.colorMode = 'single';
    this.wireframe = false;
    this.spinning = true;
    this.yaw = 0.65;
    this.pitch = 0.48;
    this.zoom = 1.0;
    this.dragging = false;
    this.lastX = 0;
    this.lastY = 0;
    this.meshInfo = null;

    if (this.gl) {
      this._initGL();
    }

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
      self.yaw -= (e.clientX - self.lastX) * 0.009;
      self.pitch = Math.max(0.08, Math.min(1.48, self.pitch + (e.clientY - self.lastY) * 0.009));
      self.lastX = e.clientX;
      self.lastY = e.clientY;
      self.render();
    });
    canvas.addEventListener('pointerup', function () { self.dragging = false; });
    canvas.addEventListener('wheel', function (e) {
      e.preventDefault();
      self.zoom = Math.max(0.5, Math.min(2.6, self.zoom * (e.deltaY > 0 ? 0.92 : 1.08)));
      self.render();
    }, { passive: false });

    window.addEventListener('resize', function () { self.render(); });
    this._loop();
  }

  STLViewer.prototype._initGL = function () {
    var gl = this.gl;
    this.meshProg = createProgram(gl, MESH_VS, MESH_FS);
    this.flatProg = createProgram(gl, FLAT_VS, FLAT_FS);

    this.posBuf = gl.createBuffer();
    this.normBuf = gl.createBuffer();
    this.colorMetaBuf = gl.createBuffer();
    this.wireBuf = gl.createBuffer();

    // Build PEI heated build plate (slightly below Z=0 at -0.004 to prevent Z-fighting with model base)
    var h = 1.32;
    var zPlate = -0.004;
    var plateVerts = new Float32Array([
      -h, -h, zPlate,  h, -h, zPlate,  h,  h, zPlate,
      -h, -h, zPlate,  h,  h, zPlate, -h,  h, zPlate,
    ]);
    this.plateBuf = gl.createBuffer();
    gl.bindBuffer(gl.ARRAY_BUFFER, this.plateBuf);
    gl.bufferData(gl.ARRAY_BUFFER, plateVerts, gl.STATIC_DRAW);

    // Subtle grid + outer border
    var grid = [];
    var steps = 10;
    var zGrid = -0.002;
    for (var i = 0; i <= steps; i++) {
      var t = -h + (2 * h * i) / steps;
      if (i === steps / 2) continue; // center axis drawn separately in orange
      grid.push(t, -h, zGrid, t, h, zGrid);
      grid.push(-h, t, zGrid, h, t, zGrid);
    }
    this.gridCount = grid.length / 3;
    this.gridBuf = gl.createBuffer();
    gl.bindBuffer(gl.ARRAY_BUFFER, this.gridBuf);
    gl.bufferData(gl.ARRAY_BUFFER, new Float32Array(grid), gl.STATIC_DRAW);

    // Center crosshair axes + outer build-plate rim border
    var axes = new Float32Array([
      0, -h, zGrid + 0.0005, 0, h, zGrid + 0.0005,
      -h, 0, zGrid + 0.0005, h, 0, zGrid + 0.0005,
    ]);
    this.axesBuf = gl.createBuffer();
    gl.bindBuffer(gl.ARRAY_BUFFER, this.axesBuf);
    gl.bufferData(gl.ARRAY_BUFFER, axes, gl.STATIC_DRAW);

    var rim = new Float32Array([
      -h, -h, zGrid + 0.0008,  h, -h, zGrid + 0.0008,
       h, -h, zGrid + 0.0008,  h,  h, zGrid + 0.0008,
       h,  h, zGrid + 0.0008, -h,  h, zGrid + 0.0008,
      -h,  h, zGrid + 0.0008, -h, -h, zGrid + 0.0008,
    ]);
    this.rimBuf = gl.createBuffer();
    gl.bindBuffer(gl.ARRAY_BUFFER, this.rimBuf);
    gl.bufferData(gl.ARRAY_BUFFER, rim, gl.STATIC_DRAW);

    gl.enable(gl.DEPTH_TEST);
    gl.depthFunc(gl.LEQUAL);
    gl.enable(gl.BLEND);
    gl.blendFunc(gl.SRC_ALPHA, gl.ONE_MINUS_SRC_ALPHA);
  };

  STLViewer.prototype._uploadMesh = function (info) {
    this.meshInfo = info;
    if (!this.gl || !info) return;
    var gl = this.gl;
    gl.bindBuffer(gl.ARRAY_BUFFER, this.posBuf);
    gl.bufferData(gl.ARRAY_BUFFER, info.positions, gl.STATIC_DRAW);
    gl.bindBuffer(gl.ARRAY_BUFFER, this.normBuf);
    gl.bufferData(gl.ARRAY_BUFFER, info.normals, gl.STATIC_DRAW);
    gl.bindBuffer(gl.ARRAY_BUFFER, this.colorMetaBuf);
    gl.bufferData(gl.ARRAY_BUFFER, info.colorMeta, gl.STATIC_DRAW);
    gl.bindBuffer(gl.ARRAY_BUFFER, this.wireBuf);
    gl.bufferData(gl.ARRAY_BUFFER, info.wire, gl.STATIC_DRAW);
  };

  STLViewer.prototype._loop = function () {
    var self = this;
    function frame() {
      if (self.spinning && self.meshInfo && !self.dragging) {
        self.yaw += 0.005;
        self.render();
      }
      requestAnimationFrame(frame);
    }
    requestAnimationFrame(frame);
  };

  STLViewer.prototype.setColor = function (hex) {
    this.colorRgb = hexToRgb01(hex);
    this.render();
  };

  STLViewer.prototype.setColorScheme = function (primaryHex, accentHex, mode) {
    if (primaryHex) this.colorRgb = hexToRgb01(primaryHex);
    if (accentHex) this.accentRgb = hexToRgb01(accentHex);
    this.colorMode = mode || 'single';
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
    this.yaw = 0.65;
    this.pitch = 0.48;
    this.zoom = 1.0;
    this.render();
  };

  STLViewer.prototype.loadBuffer = function (buffer) {
    this._uploadMesh(buildMeshBuffers([parseRawSTL(buffer)], [false]));
    this.resetCamera();
    this.render();
  };

  STLViewer.prototype.loadMultipleBuffers = function (buffers, accentFlags) {
    this._uploadMesh(buildMeshBuffers(buffers.map(parseRawSTL), accentFlags));
    this.resetCamera();
    this.render();
  };

  STLViewer.prototype.loadFixedBedParts = function (placedParts, bedSizeMm, keepCamera) {
    var info = buildFixedBedMeshBuffers(placedParts, bedSizeMm || 220);
    this._uploadMesh(info);
    if (!keepCamera) {
      this.yaw = 0.68;
      this.pitch = 0.58;
      this.zoom = 0.86;
    }
    this.render();
  };

  STLViewer.prototype.clearMesh = function () {
    this.meshInfo = null;
    this.render();
  };

  STLViewer.prototype.setTopView = function (isTop) {
    if (isTop) {
      this.spinning = false;
      this.yaw = -Math.PI / 2;
      this.pitch = 1.47;
      this.zoom = 0.86;
    } else {
      this.yaw = 0.68;
      this.pitch = 0.58;
      this.zoom = 0.86;
    }
    if (this.onSpinChange) this.onSpinChange(this.spinning);
    this.render();
  };

  STLViewer.parseRawSTL = parseRawSTL;

  STLViewer.prototype.render = function () {
    var gl = this.gl;
    if (!gl) return;
    var canvas = this.canvas;
    var dpr = window.devicePixelRatio || 1;
    var rect = canvas.getBoundingClientRect();
    var w = Math.max(280, Math.floor(rect.width || 620));
    var h = Math.max(260, Math.floor(rect.height || 460));
    if (canvas.width !== w * dpr || canvas.height !== h * dpr) {
      canvas.width = w * dpr;
      canvas.height = h * dpr;
    }

    gl.viewport(0, 0, canvas.width, canvas.height);
    // Cool mid-tone photography studio backdrop so both Matte Black and White parts pop sharply
    gl.clearColor(0.36, 0.40, 0.46, 1.0);
    gl.clear(gl.COLOR_BUFFER_BIT | gl.DEPTH_BUFFER_BIT);

    var targetZ = this.meshInfo ? Math.min(0.75, this.meshInfo.heightNorm * 0.42) : 0.3;
    var dist = 3.18 / this.zoom;
    var cp = Math.cos(this.pitch), sp = Math.sin(this.pitch);
    var eye = [
      dist * cp * Math.cos(this.yaw),
      dist * cp * Math.sin(this.yaw),
      targetZ + dist * sp,
    ];
    var proj = mat4Perspective((36 * Math.PI) / 180, w / h, 0.05, 50.0);
    var view = mat4LookAt(eye, [0, 0, targetZ], [0, 0, 1]);
    var mvp = mat4Mul(proj, view);

    // 1. Draw Brushed Silver-Slate PEI Build Plate + Grid + Outer Rim
    gl.useProgram(this.flatProg);
    var fPos = gl.getAttribLocation(this.flatProg, 'aPos');
    var fMVP = gl.getUniformLocation(this.flatProg, 'uMVP');
    var fCol = gl.getUniformLocation(this.flatProg, 'uColor');
    gl.uniformMatrix4fv(fMVP, false, mvp);
    gl.enableVertexAttribArray(fPos);

    gl.bindBuffer(gl.ARRAY_BUFFER, this.plateBuf);
    gl.vertexAttribPointer(fPos, 3, gl.FLOAT, false, 0, 0);
    gl.uniform4f(fCol, 0.60, 0.64, 0.70, 1.0);
    gl.drawArrays(gl.TRIANGLES, 0, 6);

    gl.bindBuffer(gl.ARRAY_BUFFER, this.gridBuf);
    gl.vertexAttribPointer(fPos, 3, gl.FLOAT, false, 0, 0);
    gl.uniform4f(fCol, 0.16, 0.20, 0.26, 0.26);
    gl.drawArrays(gl.LINES, 0, this.gridCount);

    gl.bindBuffer(gl.ARRAY_BUFFER, this.rimBuf);
    gl.vertexAttribPointer(fPos, 3, gl.FLOAT, false, 0, 0);
    gl.uniform4f(fCol, 0.14, 0.18, 0.24, 0.55);
    gl.drawArrays(gl.LINES, 0, 8);

    gl.bindBuffer(gl.ARRAY_BUFFER, this.axesBuf);
    gl.vertexAttribPointer(fPos, 3, gl.FLOAT, false, 0, 0);
    gl.uniform4f(fCol, 0.976, 0.451, 0.086, 0.72);
    gl.drawArrays(gl.LINES, 0, 4);

    if (!this.meshInfo) return;

    // 2. Draw Solid 3D STL Mesh with Hardware Z-Buffer
    gl.useProgram(this.meshProg);
    var mPos = gl.getAttribLocation(this.meshProg, 'aPos');
    var mNorm = gl.getAttribLocation(this.meshProg, 'aNorm');
    var mMeta = gl.getAttribLocation(this.meshProg, 'aColorMeta');
    gl.uniformMatrix4fv(gl.getUniformLocation(this.meshProg, 'uMVP'), false, mvp);
    gl.uniform3f(gl.getUniformLocation(this.meshProg, 'uEye'), eye[0], eye[1], eye[2]);

    gl.bindBuffer(gl.ARRAY_BUFFER, this.posBuf);
    gl.enableVertexAttribArray(mPos);
    gl.vertexAttribPointer(mPos, 3, gl.FLOAT, false, 0, 0);

    gl.bindBuffer(gl.ARRAY_BUFFER, this.normBuf);
    gl.enableVertexAttribArray(mNorm);
    gl.vertexAttribPointer(mNorm, 3, gl.FLOAT, false, 0, 0);

    if (mMeta !== -1) {
      gl.bindBuffer(gl.ARRAY_BUFFER, this.colorMetaBuf);
      gl.enableVertexAttribArray(mMeta);
      gl.vertexAttribPointer(mMeta, 2, gl.FLOAT, false, 0, 0);
    }

    var modeNum = 0.0;
    if (!this.wireframe) {
      if (this.colorMode === 'layer_swap' || this.colorMode === 'ams_inlay') {
        modeNum = 2.0;
      } else if (this.colorMode === 'split_parts') {
        modeNum = (this.meshInfo && this.meshInfo.partCount > 1) ? 1.0 : 2.0;
      }
    }
    gl.uniform3f(
      gl.getUniformLocation(this.meshProg, 'uAccentColor'),
      this.accentRgb[0], this.accentRgb[1], this.accentRgb[2]
    );
    gl.uniform1f(gl.getUniformLocation(this.meshProg, 'uColorMode'), modeNum);

    if (this.wireframe) {
      gl.enable(gl.POLYGON_OFFSET_FILL);
      gl.polygonOffset(1.0, 1.0);
      gl.uniform3f(gl.getUniformLocation(this.meshProg, 'uColor'), 0.12, 0.12, 0.15);
      gl.uniform1f(gl.getUniformLocation(this.meshProg, 'uAlpha'), 0.92);
      gl.drawArrays(gl.TRIANGLES, 0, this.meshInfo.vertexCount);
      gl.disable(gl.POLYGON_OFFSET_FILL);

      gl.useProgram(this.flatProg);
      gl.uniformMatrix4fv(fMVP, false, mvp);
      gl.bindBuffer(gl.ARRAY_BUFFER, this.wireBuf);
      gl.enableVertexAttribArray(fPos);
      gl.vertexAttribPointer(fPos, 3, gl.FLOAT, false, 0, 0);
      gl.uniform4f(fCol, 0.976, 0.451, 0.086, 0.75);
      gl.drawArrays(gl.LINES, 0, this.meshInfo.wireVertexCount);
    } else {
      gl.uniform3f(
        gl.getUniformLocation(this.meshProg, 'uColor'),
        this.colorRgb[0], this.colorRgb[1], this.colorRgb[2]
      );
      gl.uniform1f(gl.getUniformLocation(this.meshProg, 'uAlpha'), 1.0);
      gl.drawArrays(gl.TRIANGLES, 0, this.meshInfo.vertexCount);
    }
  };

  // Shared offscreen WebGL renderer for instant hi-res 3D Marketplace Card thumbnails
  var _thumbViewer = null;
  STLViewer.renderThumbnail = function (buffers, hexColor) {
    try {
      if (!_thumbViewer) {
        var offCanvas = document.createElement('canvas');
        offCanvas.width = 600;
        offCanvas.height = 380;
        // Override getBoundingClientRect so render() uses exact offscreen size
        offCanvas.getBoundingClientRect = function () { return { width: 600, height: 380 }; };
        _thumbViewer = new STLViewer(offCanvas);
        _thumbViewer.setSpinning(false);
      }
      _thumbViewer.colorRgb = hexToRgb01(hexColor || '#f97316');
      var info = buildMeshBuffers(buffers.map(parseRawSTL));
      _thumbViewer._uploadMesh(info);
      _thumbViewer.yaw = 0.74;
      _thumbViewer.pitch = 0.46;
      _thumbViewer.zoom = 1.12;
      _thumbViewer.render();
      return _thumbViewer.canvas.toDataURL('image/png');
    } catch (_) {
      return '';
    }
  };

  root.AdosiaSTLViewer = STLViewer;
  root.STLViewer = STLViewer;
}(window));
