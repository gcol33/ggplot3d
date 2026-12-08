(function () {
  'use strict';
  const rad = Math.PI / 180;
  const dot = (a, b) => a.reduce((s, v, i) => s + v * b[i], 0);
  const sub = (a, b) => a.map((v, i) => v - b[i]);
  const norm = a => { const n = Math.hypot(...a); return a.map(v => v / (n || 1)); };
  const cross = (a, b) => [a[1]*b[2]-a[2]*b[1], a[2]*b[0]-a[0]*b[2], a[0]*b[1]-a[1]*b[0]];
  const arr = x => x == null ? [] : Array.isArray(x) ? x : [x];
  const css = c => 'rgba(' + Array.from(c).slice(0, 3).map(v => Math.round(v*255)).join(',') + ',' + c[3] + ')';
  const clone = x => JSON.parse(JSON.stringify(x));
  // Viewers in one link group share every orbit, zoom and reset: angle
  // changes add and zoom factors multiply, so each keeps its offset.
  const linkGroups = new Map();
  const FACE = 0, STROKE = 1, MARKER = 2, TEXT = 3, DISC = 4, QUADRIC = 5, KINDS = [FACE, STROKE, MARKER, TEXT, DISC, QUADRIC];
  const DRAW_KINDS = [FACE, STROKE, MARKER, DISC, QUADRIC];
  const INSTANCED = new Set([DISC, QUADRIC]);
  // Kinds lit by the shading kernel, whose programs compile once the widget
  // data has supplied its GLSL.
  const SHADED = new Set([FACE, QUADRIC]);
  const MAX_SHEET_PASSES = 32;

  // Table columns arrive as base64 little-endian typed arrays.
  // A column of one value, or an integer sequence, arrives as first and step.
  const TYPED = {f32: Float32Array, i32: Int32Array, u8: Uint8Array};
  function base64Bytes(text) {
    const s = atob(text), bytes = new Uint8Array(s.length);
    for (let i = 0; i < s.length; i++) bytes[i] = s.charCodeAt(i);
    return bytes;
  }
  // The bytes of a column; a compressed column holds them once inflate() ran.
  function columnBytes(c) { return c.bytes || base64Bytes(c.b64); }

  // Columns with `zip` hold zlib-compressed byte planes of elements of `zip`
  // bytes, with `delta` their differences from the element `delta` before
  // them (integers that wrap). They are inflated together before the scene
  // is built, and the promise resolves at once when there are none.
  function inflate(x) {
    const found = [];
    (function walk(v) {
      if (v == null || typeof v !== 'object') return;
      if (Array.isArray(v)) { v.forEach(walk); return; }
      if (v.zip != null && v.b64 != null && !v.bytes) { found.push(v); return; }
      Object.keys(v).forEach(k => walk(v[k]));
    })(x);
    if (!found.length) return null;
    return Promise.all(found.map(c => {
      const stream = new Blob([base64Bytes(c.b64)]).stream().pipeThrough(new DecompressionStream('deflate'));
      return new Response(stream).arrayBuffer().then(buffer => {
        const planes = new Uint8Array(buffer), w = c.zip, n = planes.length/w;
        let bytes = planes;
        if (w > 1) {
          bytes = new Uint8Array(planes.length);
          for (let k = 0; k < w; k++) for (let i = 0, o = k*n; i < n; i++) bytes[i*w+k] = planes[o+i];
        }
        if (c.delta) {
          const a = w === 2 ? new Int16Array(bytes.buffer) : new Int32Array(bytes.buffer), s = c.delta;
          for (let i = s; i < a.length; i++) a[i] += a[i-s];
        }
        c.bytes = bytes; c.b64 = null;
      });
    }));
  }

  function column(c) {
    if (c != null && typeof c === 'object' && !Array.isArray(c) && c.n != null && c.b64 == null && !c.bytes && TYPED[c.type]) {
      const out = new TYPED[c.type](c.n);
      if (c.step) for (let i = 0; i < c.n; i++) out[i] = c.first+c.step*i;
      else out.fill(c.first);
      return out;
    }
    if (c == null || typeof c !== 'object' || Array.isArray(c) || (c.b64 == null && !c.bytes)) return arr(c);
    const bytes = columnBytes(c);
    if (c.type === 'f32') return new Float32Array(bytes.buffer);
    if (c.type === 'i32') return new Int32Array(bytes.buffer);
    return bytes;
  }

  // Materials arrive as one columnar table: per field a constant, a
  // dictionary, a float32 column of fixed width, octahedral unit vectors or
  // a list of rows. Fields are read per row on demand: `get` returns the
  // value (constant and dictionary arrays are shared and frozen), `read`
  // copies a vector into a caller's array, and `row` builds the plain object
  // of a row once, for primitives that hold their material.
  const CONSTANT = 0, DICTIONARY = 1, OCTAHEDRAL = 2, NUMBERS = 3, LIST = 4;
  // Unit vector i of octahedral int16 pairs q, written into out.
  function octahedral(q, i, out) {
    let x = q[2*i]/32767, y = q[2*i+1]/32767;
    const z = 1-Math.abs(x)-Math.abs(y);
    if (z < 0) { const fx = (1-Math.abs(y))*(x >= 0 ? 1 : -1), fy = (1-Math.abs(x))*(y >= 0 ? 1 : -1); x = fx; y = fy; }
    const l = Math.sqrt(x*x+y*y+z*z); out[0] = x/l; out[1] = y/l; out[2] = z/l;
    return out;
  }
  class MaterialTable {
    constructor(t) {
      this.list = Array.isArray(t) ? t : null;
      this.n = this.list ? t.length : t.n;
      this.rows = this.list || new Array(this.n);
      this.fields = new Map();
      if (this.list) return;
      // Every field has the same shape: its kind, the per-row data and the
      // shared values.
      const field = (kind, data, values, width = 1) => ({kind, data, values, width});
      const freeze = v => Array.isArray(v) ? Object.freeze(v) : v;
      Object.keys(t.columns).forEach(key => {
        const c = t.columns[key];
        if ('const' in c) this.fields.set(key, field(CONSTANT, null, freeze(c.const)));
        else if (c.dictionary) this.fields.set(key, field(DICTIONARY, column(c.index), c.dictionary.map(freeze)));
        else if (c.type === 'oct16') this.fields.set(key, field(OCTAHEDRAL, new Int16Array(columnBytes(c).buffer), null, 3));
        else if (c.b64 != null || c.bytes) this.fields.set(key, field(NUMBERS, column(c), null, c.width));
        else if (c.rows) this.fields.set(key, field(LIST, c.rows, null));
      });
    }
    get(key, i) {
      if (this.list) return this.list[i][key];
      const f = this.fields.get(key);
      if (!f) return undefined;
      switch (f.kind) {
        case CONSTANT: return f.values;
        case DICTIONARY: return f.values[f.data[i]];
        case LIST: return f.data[i];
        case NUMBERS: if (f.width === 1) return f.data[i];
      }
      return this.read(key, i, new Array(f.width));
    }
    // Copies the vector field `key` of row i into the first entries of
    // `out`; null when absent.
    read(key, i, out) {
      const f = this.list ? null : this.fields.get(key);
      if (f && f.kind === OCTAHEDRAL) return octahedral(f.data, i, out);
      if (f && f.kind === NUMBERS) {
        const w = f.width, d = f.data;
        for (let k = 0; k < w; k++) out[k] = d[i*w+k];
        return out;
      }
      const v = this.get(key, i);
      if (v == null) return null;
      for (let k = 0; k < v.length; k++) out[k] = v[k];
      return out;
    }
    // Whether any of the fields `keys` can differ between rows.
    varies(keys) {
      return !!this.list || keys.some(key => { const f = this.fields.get(key); return f !== undefined && f.kind !== CONSTANT; });
    }
    row(i) {
      let r = this.rows[i];
      if (r) return r;
      r = {};
      this.fields.forEach((f, key) => { r[key] = this.get(key, i); });
      return (this.rows[i] = r);
    }
  }

  // Input rows of one layer: the unique source rows that carry a selection
  // key and tooltip. A tooltip is one or more lines, each a label and
  // distinct values indexed per row, joined when asked for. Rows without a key are keyed "<layer>:<row>". A source
  // row is found at its own position when the rows run 1, 2, ..., else by a
  // map built on first use.
  class LayerRows {
    constructor(l) {
      this.layer = l.layer; this.rows = column(l.rows); this.keys = l.key == null ? null : arr(l.key);
      // A line with `same` shares the strings and indices of an earlier line.
      this.tips = null;
      if (l.tooltip != null) {
        this.tips = [];
        arr(l.tooltip).forEach(t => this.tips.push(t.same != null ? {label: t.label, levels: this.tips[t.same].levels, index: this.tips[t.same].index}
          : {label: t.label, levels: arr(t.levels), index: column(t.index)}));
      }
      this.crosstalk = !!l.crosstalk; this.map = null;
    }
    index(source) {
      if (this.rows[source-1] === source) return source-1;
      if (!this.map) { this.map = new Map(); this.rows.forEach((r, j) => this.map.set(r, j)); }
      return this.map.get(source);
    }
    key(j) { return !this.keys ? this.layer+':'+this.rows[j] : this.keys[j] == null ? null : String(this.keys[j]); }
    tooltip(j) {
      if (!this.tips) return null;
      const parts = [];
      for (const t of this.tips) {
        const k = t.index[j];
        if (k == null || k < 0) return null;
        parts.push(t.label == null ? String(t.levels[k]) : t.label+': '+t.levels[k]);
      }
      return parts.join('\n');
    }
  }

  // Selection key, tooltip and crosstalk link of a primitive of view V, or
  // null for furniture and primitives without an input row.
  function identity(V, p) {
    const entry = p.furniture ? undefined : V.layers.get(p.layer), j = entry ? entry.index(p.source) : undefined;
    return j === undefined ? null : {key: entry.key(j), tooltip: entry.tooltip(j), crosstalk: entry.crosstalk};
  }

  function cameraBasis(c, vp, framing) {
    const scale = c.aspect.map(v => v/Math.max(...c.aspect));
    const extent = scale.map((v, i) => v*Math.max(Math.abs(c.target[i]), Math.abs(1-c.target[i])));
    const radius = Math.hypot(...extent), az = c.azimuth*rad, el = c.elevation*rad, roll = c.roll*rad;
    // Angles turn about the vertical axis; a cyclic permutation carries the
    // z-up frame onto it. An oblique shear tilts the sight ray.
    const axes = [0, 1, 2].map(k => (k + (c.up || 3)) % 3);
    const place = v => { const w = [0, 0, 0]; v.forEach((x, k) => { w[axes[k]] = x; }); return w; };
    const r = place([-Math.sin(az), Math.cos(az), 0]);
    const u = place([-Math.sin(el)*Math.cos(az), -Math.sin(el)*Math.sin(az), Math.cos(el)]);
    const orthoRight = r.map((v, i) => Math.cos(roll)*v-Math.sin(roll)*u[i]);
    const orthoUp = r.map((v, i) => Math.sin(roll)*v+Math.cos(roll)*u[i]);
    const forward = place([-Math.cos(el)*Math.cos(az), -Math.cos(el)*Math.sin(az), -Math.sin(el)]);
    const shear = arr(c.shear).length === 2 ? arr(c.shear) : [0, 0];
    const right = orthoRight.map((v, i) => v+shear[0]*forward[i]);
    const up = orthoUp.map((v, i) => v+shear[1]*forward[i]);
    const ray = forward.map((v, i) => v-shear[0]*orthoRight[i]-shear[1]*orthoUp[i]);
    const perspective = c.projection === 'perspective', ratio = vp.width_mm/vp.height_mm;
    const tolerance = 64*Number.EPSILON*Math.max(1, radius);
    const distance = perspective ? (c.distance == null ? radius/Math.sin(Math.atan(Math.tan(c.fov*rad/2)*Math.min(1, ratio)))+tolerance : c.distance) : 2*radius+1;
    const base = (perspective ? 1/Math.tan(c.fov*rad/2) : Math.min(1, ratio)/radius)*c.zoom*framing.zoom_scale;
    return {scale, radius, right, up, forward, ray, orthoRight, orthoUp, distance, perspective, base,
      near: c.near == null ? Math.max(tolerance, distance-radius-tolerance) : c.near,
      far: c.far == null ? distance+radius+tolerance : c.far};
  }

  // The inverse of the matrix whose rows are the screen right, screen up and
  // forward vectors, column-major: it carries camera offsets back to
  // aspect-scaled model offsets, as RayFrame in src/scene/quadric.h.
  function frameInverse(b) {
    const a = b.right, u = b.up, f = b.forward, d = dot(a, cross(u, f));
    const x = cross(u, f), y = cross(f, a), z = cross(a, u);
    return new Float32Array([...x, ...y, ...z].map(v => v/d));
  }

  // Fog weight of depth_cue_3d(), depth_cue_weight_3d() in R: the camera
  // depth d as a fraction of the box's depth extent (uFogDepth.xy: nearest
  // depth and extent), ramped from near to far (uFogDepth.zw). uFog holds the
  // linear-light fog colour and its share at full weight; uFogWidth the share
  // by which strokes thin.
  const FOG = `
    uniform vec4 uFog, uFogDepth; uniform float uFogWidth;
    float fogWeight(float d) {
      float s = (d-uFogDepth.x)/uFogDepth.y;
      return clamp((s-uFogDepth.z)/(uFogDepth.w-uFogDepth.z), 0.0, 1.0);
    }`;
  const toLinear = c => c <= 0.04045 ? c/12.92 : Math.pow((c+0.055)/1.055, 2.4);
  const toSrgb = l => l <= 0.0031308 ? 12.92*l : 1.055*Math.pow(l, 1/2.4)-0.055;

  // Shaders. Every kind projects with the static backends' camera model and
  // writes its colour or, with PICK defined, its primitive id, or, with DEPTH
  // defined, its camera depth.
  const PROJECT = `
    uniform vec3 uTarget, uScale, uRight, uUp, uForward;
    uniform float uDistance, uNear, uFar, uBase, uPerspective, uPpm;
    uniform vec2 uSize, uOrigin, uInner;
    const vec4 OFFSCREEN = vec4(2.0, 2.0, 2.0, 1.0);
    vec4 project(vec3 p, out float d) {
      vec3 delta = (p-uTarget)*uScale;
      d = uDistance+dot(delta, uForward);
      float w = mix(1.0, d, uPerspective);
      vec2 xy = vec2(dot(delta, uRight), dot(delta, uUp))*uBase/w;
      xy *= vec2(uInner.y/uInner.x, 1.0)*0.5;
      float z = mix(2.0*(d-uNear)/(uFar-uNear)-1.0,
        (uFar+uNear)/(uFar-uNear)-2.0*uFar*uNear/((uFar-uNear)*d), uPerspective);
      return vec4(uOrigin+(xy+0.5)*uInner, z, w);
    }
    vec4 clipPosition(vec2 px, float z, float w) { return vec4((2.0*px/uSize-1.0)*w, z*w, w); }
    ${FOG}`;
  const COLOUR_SPACE = `
    vec3 toLinear(vec3 c) { return mix(c/12.92, pow((c+0.055)/1.055, vec3(2.4)), step(vec3(0.04045), c)); }
    vec3 toSrgb(vec3 l) { return mix(12.92*l, 1.055*pow(l, vec3(1.0/2.4))-0.055, step(vec3(0.0031308), l)); }`;
  const FRAGMENT = `
    uniform float uClipData; uniform int uOitPass;
    uniform vec3 uTarget, uScale, uForward; uniform float uDistance;
    in vec3 vModel; in vec4 vColour; flat in uint vId; flat in float vClip;
    out vec4 outColour;
    ${COLOUR_SPACE}
    ${FOG}
    float eyeDepth(vec3 m) { return uDistance+dot((m-uTarget)*uScale, uForward); }
    bool outsideData(vec3 m) {
      return uClipData > 0.5 && vClip > 0.5 && (any(lessThan(m, vec3(0.0))) || any(greaterThan(m, vec3(1.0))));
    }
    void clipData() { if (outsideData(vModel)) discard; }
    // Colour c of the fragment at model point m and window depth z.
    void emitAt(vec4 c, vec3 m, float z) {
    #if defined(PICK)
      outColour = vec4(float(vId & 255u), float((vId >> 8) & 255u), float((vId >> 16) & 255u), float((vId >> 24) & 255u))/255.0;
    #elif defined(DEPTH)
      if (c.a <= 0.0) discard;
      outColour = vec4(eyeDepth(m), 0.0, 0.0, 1.0);
    #else
      if (c.a <= 0.0) discard;
      if (uFog.a > 0.0 && vClip > 0.5) c.rgb = toSrgb(clamp(mix(toLinear(c.rgb), uFog.rgb, uFog.a*fogWeight(eyeDepth(m))), 0.0, 1.0));
      if (uOitPass == 1) {
        float weight = clamp(pow(c.a+0.01, 3.0)*1000.0*pow(1.0-z*0.9, 3.0), 0.01, 30.0);
        outColour = vec4(toLinear(c.rgb)*c.a, c.a)*weight;
      } else if (uOitPass == 2) outColour = vec4(c.a);
      else outColour = c;
    #endif
    }
    void emit(vec4 c) { emitAt(c, vModel, gl_FragCoord.z); }`;
  const VARYINGS = 'out vec3 vModel; out vec4 vColour; flat out uint vId; flat out float vClip;';

  // Vertex layouts: one interleaved buffer per kind. A per-vertex state
  // stream (opacity factor of selection dimming) and, for strokes, the dash
  // phase at each segment start follow as separate streams. Discs carry
  // their selection state inside the instance record.
  // Face materials (material, material2, style, style_a, style_b, emission)
  // are rows of six float texels, fetched by the vertex shader.
  const MATERIAL_TEXTURE_WIDTH = 4096;
  const LAYOUTS = {
    [FACE]: [['aPos', 3, 'f32'], ['aNormal', 3, 'f32'], ['aColour', 4, 'u8n'], ['aId', 1, 'u32'], ['aFlags', 4, 'u8'],
      ['aMaterialRow', 1, 'u32'], ['aTexture', 4, 'f32']],
    [STROKE]: [['aA', 3, 'f32'], ['aB', 3, 'f32'], ['aCorner', 4, 'f32'], ['aWidth', 1, 'f32'],
      ['aColour', 4, 'u8n'], ['aId', 1, 'u32'], ['aFlags', 4, 'u8']],
    [MARKER]: [['aPos', 3, 'f32'], ['aOffset', 2, 'f32'], ['aLocal', 2, 'f32'], ['aShape', 3, 'f32'],
      ['aColour', 4, 'u8n'], ['aOutline', 4, 'u8n'], ['aId', 1, 'u32'], ['aFlags', 4, 'u8']],
    [DISC]: [['aPos', 3, 'f32'], ['aAngle', 1, 'f32'], ['aShape', 3, 'f32'],
      ['aColour', 4, 'u8n'], ['aOutline', 4, 'u8n'], ['aId', 1, 'u32'], ['aFlags', 4, 'u8'], ['aState', 1, 'f32']],
    [TEXT]: [['aPos', 3, 'f32'], ['aCorner', 2, 'f32'], ['aBox', 4, 'f32'], ['aAngle', 1, 'f32'], ['aId', 1, 'u32']],
    [QUADRIC]: [['aBox0', 4, 'f32'], ['aBox1', 4, 'f32'], ['aBox2', 4, 'f32'], ['aBox3', 4, 'f32'],
      ['aLocal0', 4, 'f32'], ['aLocal1', 4, 'f32'], ['aLocal2', 4, 'f32'], ['aLocal3', 4, 'f32'], ['aShape', 4, 'f32'],
      ['aColour', 4, 'u8n'], ['aId', 1, 'u32'], ['aFlags', 4, 'u8'], ['aMaterial', 4, 'f32'], ['aMaterial2', 4, 'f32'], ['aState', 1, 'f32'], ['aEmission', 3, 'f32']]
  };
  const STREAMS = {[FACE]: ['aState'], [STROKE]: ['aState', 'aDashStart'], [MARKER]: ['aState'], [TEXT]: ['aState'], [DISC]: [], [QUADRIC]: []};

  // Where the sight ray a + tb, in homogeneous local coordinates of a unit
  // sphere (kind 1), cylinder (2) or cone (3) along local z in [0, 1] whose
  // radius at z = 1 is ratio times that at z = 0, enters and leaves the solid
  // (curved surface and end planes): (t, part) of each, part 0 the curved
  // surface, 1 and 2 the end planes, -1 none. The candidates are the roots of
  // each constraint and the plane at infinity; the inside of each span between
  // them is decided at its midpoint, as in src/scene/quadric.h, so cones whose
  // sight lines cross both nappes and projective camera pre maps need no
  // special case.
  const QUADRIC_CAST = `
    float quadricForm(vec2 shape, vec4 a, vec4 b) {
      if (shape.x < 1.5) return dot(a.xyz, b.xyz)-a.w*b.w;
      float c = shape.y-1.0;
      return a.x*b.x+a.y*b.y-(a.w+c*a.z)*(b.w+c*b.z);
    }
    bool quadricInside(vec2 shape, vec4 x) {
      if (!(abs(x.w) > 0.0) || quadricForm(shape, x, x) > 0.0) return false;
      if (shape.x < 1.5) return true;
      float z = x.z/x.w;
      return z >= 0.0 && z <= 1.0;
    }
    vec4 quadricCast(vec2 shape, vec4 a, vec4 b) {
      float t[5], part[5]; int n = 0;
      float qa = quadricForm(shape, b, b), qb = quadricForm(shape, a, b), qc = quadricForm(shape, a, a);
      float scale = max(abs(qa), max(abs(qb), abs(qc)));
      if (scale > 0.0) {
        if (abs(qa) <= 1e-6*scale) {
          if (qb != 0.0) { t[n] = -qc/(2.0*qb); part[n] = 0.0; n++; }
        } else if (qb*qb-qa*qc >= 0.0) {
          float q = -(qb+(qb >= 0.0 ? 1.0 : -1.0)*sqrt(qb*qb-qa*qc));
          t[n] = q/qa; part[n] = 0.0; n++;
          if (q != 0.0) { t[n] = qc/q; part[n] = 0.0; n++; }
        }
      }
      if (shape.x > 1.5) {
        if (b.z != 0.0) { t[n] = -a.z/b.z; part[n] = 1.0; n++; }
        if (b.w != b.z) { t[n] = -(a.w-a.z)/(b.w-b.z); part[n] = 2.0; n++; }
      }
      if (b.w != 0.0) { t[n] = -a.w/b.w; part[n] = -1.0; n++; }
      for (int i = 1; i < 5; i++) {
        if (i >= n) break;
        for (int j = i; j > 0; j--) {
          if (t[j-1] < t[j] || (t[j-1] == t[j] && part[j-1] <= part[j])) break;
          float x = t[j]; t[j] = t[j-1]; t[j-1] = x;
          x = part[j]; part[j] = part[j-1]; part[j-1] = x;
        }
      }
      vec4 span = vec4(0.0, -1.0, 0.0, -1.0); bool first = true;
      for (int i = 0; i <= 5; i++) {
        if (i > n) break;
        bool low = i > 0, high = i < n;
        float lo = low ? t[i-1] : 0.0, hi = high ? t[i] : 0.0;
        if (low && high && lo == hi) continue;
        float mid = n == 0 ? 0.0 : !low ? hi-1.0-abs(hi) : !high ? lo+1.0+abs(lo) : 0.5*(lo+hi);
        if (!quadricInside(shape, a+mid*b)) continue;
        if (first) { span.xy = low ? vec2(lo, part[i-1]) : vec2(0.0, -1.0); first = false; }
        span.zw = high ? vec2(hi, part[i]) : vec2(0.0, -1.0);
      }
      return span;
    }`;

  const SHADERS = {
    // Faces interpolate the model-space normal and the linear-light colour
    // of their vertices and are lit per fragment (Phong 1975) by the shading
    // kernel, whose GLSL (SHADE_GLSL, from src/shade/shade.h) arrives with
    // the widget data. Positions and point lights are relative to the camera
    // target in aspect-scaled model units. A textured face (aTexture: u, v,
    // layer of the texture array or -1, alpha of the fill under it) samples
    // its sRGB texture layer, filtered in linear light and mipmapped by the
    // GPU, perspective-correctly, and paints it over its fill; outside
    // [0, 1] it shows the fill alone.
    [FACE]: [`
      in vec3 aPos; in vec3 aNormal; in vec4 aColour; in uint aId; in vec4 aFlags; in float aState;
      in uint aMaterialRow; in vec4 aTexture; uniform highp sampler2D uMaterials;
      flat out vec3 vEmission;
      ${VARYINGS}
      out vec3 vNormal; out vec3 vLinear; flat out float vShade; flat out vec4 vMaterial; flat out vec4 vMaterial2;
      flat out vec4 vStyle; flat out vec4 vStyleA; flat out vec4 vStyleB;
      out vec2 vUv; flat out vec2 vLayer;
      uniform float uLight; uniform vec3 uRay;
      ${COLOUR_SPACE}
      SHADE_GLSL
      // Row aMaterialRow of the material table: six texels in a row-major
      // ${MATERIAL_TEXTURE_WIDTH}-texel-wide texture.
      vec4 materialTexel(int k) {
        int i = int(aMaterialRow)*6+k;
        return texelFetch(uMaterials, ivec2(i % ${MATERIAL_TEXTURE_WIDTH}, i / ${MATERIAL_TEXTURE_WIDTH}), 0);
      }
      void main() {
        float d; vec4 p = project(aPos, d);
        gl_Position = clipPosition(p.xy, p.z, p.w);
        vec4 aMaterial = materialTexel(0), aMaterial2 = materialTexel(1), aStyle = materialTexel(2),
          aStyleA = materialTexel(3), aStyleB = materialTexel(4);
        vNormal = aNormal/uScale; vLinear = toLinear(aColour.rgb); vShade = aFlags.x;
        vEmission = materialTexel(5).xyz;
        vMaterial = aMaterial; vMaterial2 = aMaterial2; vStyle = aStyle; vStyleA = aStyleA; vStyleB = aStyleB; vUv = aTexture.xy; vLayer = aTexture.zw;
        vColour = vec4(aColour.rgb, aColour.a*aState); vModel = aPos; vId = aId; vClip = aFlags.y;
        // Vertex lighting (Gouraud 1971): the lit colour at each corner,
        // interpolated over the face in place of per-sample shading.
        if (aFlags.z > 0.5 && vShade > 0.5 && uLight > 0.5 && aTexture.z < 0.0 && dot(vNormal, vNormal) > 0.0) {
          vec3 q = (aPos-uTarget)*uScale;
          vec3 v = uViewer > 0.0 ? normalize(-uViewer*0.5*length(uScale)*uForward-q) : uPerspective > 0.5 ? normalize(-uDistance*uForward-q) : -uRay;
          vLinear = clamp(shade(normalize(vNormal), q, v, clamp(vLinear, 0.0, 1.0), aMaterial, aMaterial2, aStyle, aStyleA, aStyleB), 0.0, 1.0);
          vShade = 0.0;
        }
      }`, `
      uniform float uLight, uPerspective; uniform vec3 uRay; uniform highp sampler2DArray uTextures;
      flat in vec3 vEmission;
      in vec3 vNormal; in vec3 vLinear; flat in float vShade; flat in vec4 vMaterial; flat in vec4 vMaterial2;
      flat in vec4 vStyle; flat in vec4 vStyleA; flat in vec4 vStyleB;
      in vec2 vUv; flat in vec2 vLayer;
      SHADE_GLSL
      void main() {
        clipData();
        vec3 l = clamp(vLinear, 0.0, 1.0);
        float a = 1.0;
        if (vLayer.x >= 0.0) {
          vec4 t = all(greaterThanEqual(vUv, vec2(0.0))) && all(lessThanEqual(vUv, vec2(1.0))) ?
            texture(uTextures, vec3(vUv, vLayer.x)) : vec4(0.0);
          float under = vLayer.y*(1.0-t.a);
          a = t.a+under;
          if (a > 0.0) l = (t.rgb*t.a+l*under)/a;
        }
        if (vShade > 0.5 && uLight > 0.5 && dot(vNormal, vNormal) > 0.0) {
          vec3 q = (vModel-uTarget)*uScale;
          vec3 v = uViewer > 0.0 ? normalize(-uViewer*0.5*length(uScale)*uForward-q) : uPerspective > 0.5 ? normalize(-uDistance*uForward-q) : -uRay;
          l = clamp(shade(normalize(vNormal), q, v, l, vMaterial, vMaterial2, vStyle, vStyleA, vStyleB), 0.0, 1.0);
        }
        l += vEmission;
        emit(vec4(clamp(toSrgb(l), 0.0, 1.0), vColour.a*a));
      }`],
    [STROKE]: [`
      in vec3 aA; in vec3 aB; in vec4 aCorner; in float aWidth; in vec4 aColour; in uint aId; in vec4 aFlags;
      in float aState; in float aDashStart;
      ${VARYINGS}
      flat out vec4 vSegment; flat out vec4 vCaps; flat out float vDashStart;
      void main() {
        float da, db; vec4 pa = project(aA, da), pb = project(aB, db);
        vec2 dir = pb.xy-pa.xy; float len = length(dir);
        if ((uPerspective > 0.5 && (da <= 0.0 || db <= 0.0)) || len < 1e-6) { gl_Position = OFFSCREEN; return; }
        dir /= len;
        vec2 n = vec2(-dir.y, dir.x);
        float thin = aFlags.y > 0.5 ? 1.0-uFogWidth*fogWeight(0.5*(da+db)) : 1.0;
        float hw = max(0.5, aWidth*thin*uPpm*0.5);
        bool atEnd = aCorner.y > 0.5;
        float cap = atEnd ? aCorner.w : aCorner.z;
        vec4 q = atEnd ? pb : pa;
        vec2 px = q.xy+(atEnd ? dir : -dir)*(cap > 0.5 ? hw : 0.0)+n*aCorner.x*hw;
        gl_Position = clipPosition(px, q.z, q.w);
        vColour = vec4(aColour.rgb, aColour.a*aState);
        vModel = atEnd ? aB : aA; vId = aId; vClip = aFlags.y;
        vSegment = vec4(pa.xy, pb.xy); vCaps = vec4(aCorner.zw, hw, aFlags.z); vDashStart = aDashStart;
      }`, `
      uniform float uRatio, uPpm; uniform highp sampler2D uDash;
      flat in vec4 vSegment; flat in vec4 vCaps; flat in float vDashStart;
      bool dashOn(int row, float along) {
        int n = int(texelFetch(uDash, ivec2(0, row), 0).r);
        float period = 0.0;
        for (int k = 1; k <= 8; k++) { if (k > n) break; period += texelFetch(uDash, ivec2(k, row), 0).r; }
        if (period <= 0.0) return true;
        float phase = mod(along, period);
        for (int k = 1; k <= 8; k++) {
          if (k > n) break;
          float v = texelFetch(uDash, ivec2(k, row), 0).r;
          if (phase < v) return k % 2 == 1;
          phase -= v;
        }
        return true;
      }
      void main() {
        clipData();
        vec2 f = gl_FragCoord.xy/uRatio, a = vSegment.xy, b = vSegment.zw, ab = b-a;
        float l2 = max(dot(ab, ab), 1e-12), t = dot(f-a, ab)/l2;
        if (t < 0.0 && vCaps.x > 1.5 && length(f-a) > vCaps.z) discard;
        if (t > 1.0 && vCaps.y > 1.5 && length(f-b) > vCaps.z) discard;
        if (vCaps.w > 0.5 && !dashOn(int(vCaps.w)-1, vDashStart+clamp(t, 0.0, 1.0)*sqrt(l2)/uPpm)) discard;
        emit(vColour);
      }`],
    [MARKER]: [`
      in vec3 aPos; in vec3 aShape; in vec4 aColour; in vec4 aOutline;
      #ifdef INSTANCED
      in float aAngle;
      #else
      in vec2 aOffset; in vec2 aLocal;
      #endif
      in uint aId; in vec4 aFlags; in float aState;
      ${VARYINGS}
      out vec2 vLocal; flat out vec3 vShape; flat out vec4 vOutline; flat out vec3 vMode;
      void main() {
        float d; vec4 p = project(aPos, d);
        #ifdef INSTANCED
        vec2 local = vec2((gl_VertexID & 1) == 0 ? -1.0 : 1.0, (gl_VertexID & 2) == 0 ? -1.0 : 1.0);
        vec2 offset = local*aShape.xy;
        offset = mat2(cos(aAngle), sin(aAngle), -sin(aAngle), cos(aAngle))*offset;
        #else
        vec2 local = aLocal, offset = aOffset;
        #endif
        gl_Position = clipPosition(p.xy+offset*uPpm, p.z, p.w);
        vColour = vec4(aColour.rgb, aColour.a*aState); vOutline = vec4(aOutline.rgb, aOutline.a*aState);
        vModel = aPos; vId = aId; vClip = aFlags.y;
        vLocal = local; vShape = aShape; vMode = aFlags.xzw;
      }`, `
      in vec2 vLocal; flat in vec3 vShape; flat in vec4 vOutline; flat in vec3 vMode;
      void main() {
        clipData();
        if (vMode.x < 0.5) { emit(vColour); return; }
        float r = length(vLocal), aa = max(fwidth(r), 1e-6);
        float cover = clamp((1.0-r)/aa+0.5, 0.0, 1.0);
        if (cover <= 0.0) discard;
        vec4 c = vColour;
        if (vMode.y > 0.5 || vMode.z > 0.5) {
          float rim = length(vLocal*vShape.xy)/max(r, 1e-6);
          float inner = max(0.0, 1.0-2.0*vShape.z/max(rim, 1e-6));
          if (r > inner) c = vOutline; else if (vMode.y > 0.5) discard;
        }
        emit(vec4(c.rgb, c.a*cover));
      }`],
    [TEXT]: [`
      in vec3 aPos; in vec2 aCorner; in vec4 aBox; in float aAngle; in uint aId; in float aState;
      ${VARYINGS}
      void main() {
        float d; vec4 p = project(aPos, d);
        vec2 o = vec2((aCorner.x-aBox.z)*aBox.x, (aCorner.y-aBox.w)*aBox.y);
        float a = radians(aAngle);
        o = vec2(cos(a)*o.x-sin(a)*o.y, sin(a)*o.x+cos(a)*o.y);
        gl_Position = clipPosition(p.xy+o*uPpm, p.z, p.w);
        vColour = vec4(1.0); vModel = aPos; vId = aId; vClip = 0.0;
      }`, `
      void main() { emit(vColour); }`]
  };
  // Quadrics are ray cast (Sigg, Weyrich, Botsch and Gross 2006): an instance
  // per quadric covers the screen rectangle of its projected bounding box, or
  // the whole canvas when the box reaches behind the eye, and each fragment
  // intersects its sight ray with the canonical primitive through the inverse
  // placement, writing the exact depth and lighting the exact normal with the
  // shading kernel. uSide 0 keeps the nearest drawn hit (opaque drawing,
  // picking, depth); 1 and 2 keep the near and the far side for weighted
  // transparency, so a translucent quadric shows both, as in the static
  // backends. A hit outside the near-far range or, for data, the panel box
  // gives way to the far side, which shows where the quadric is cut.
  SHADERS[QUADRIC] = [`
    in vec4 aBox0; in vec4 aBox1; in vec4 aBox2; in vec4 aBox3;
    in vec4 aLocal0; in vec4 aLocal1; in vec4 aLocal2; in vec4 aLocal3;
    in vec4 aShape; in vec4 aColour; in uint aId; in vec4 aFlags; in vec4 aMaterial; in vec4 aMaterial2; in float aState;
    in vec3 aEmission; flat out vec3 vEmission;
    ${VARYINGS}
    flat out mat4 vToLocal; flat out vec4 vShape; flat out vec3 vLinear; flat out float vShade;
    flat out vec4 vMaterial; flat out vec4 vMaterial2;
    ${COLOUR_SPACE}
    void main() {
      mat4 toBox = mat4(aBox0, aBox1, aBox2, aBox3);
      float r = max(1.0, aShape.y), z0 = aShape.x < 1.5 ? -1.0 : 0.0;
      vec2 lo = vec2(1e30), hi = vec2(-1e30);
      bool whole = false;
      for (int i = 0; i < 8; i++) {
        vec4 c = toBox*vec4((i & 1) == 0 ? -r : r, (i & 2) == 0 ? -r : r, (i & 4) == 0 ? z0 : 1.0, 1.0);
        float d; vec4 p = project(c.xyz/c.w, d);
        if (!(c.w > 0.0) || (uPerspective > 0.5 && d <= 0.0)) whole = true;
        lo = min(lo, p.xy); hi = max(hi, p.xy);
      }
      vec2 corner = vec2((gl_VertexID & 1) == 0 ? 0.0 : 1.0, (gl_VertexID & 2) == 0 ? 0.0 : 1.0);
      lo = whole ? vec2(0.0) : clamp(lo-1.0, vec2(0.0), uSize); hi = whole ? uSize : clamp(hi+1.0, vec2(0.0), uSize);
      gl_Position = vec4(2.0*mix(lo, hi, corner)/uSize-1.0, 0.0, 1.0);
      vec4 centre = toBox*vec4(0.0, 0.0, aShape.x < 1.5 ? 0.0 : 0.5, 1.0);
      vModel = centre.xyz/centre.w; vId = aId; vClip = aFlags.y;
      vColour = vec4(aColour.rgb, aColour.a*aState); vLinear = toLinear(aColour.rgb); vShade = aFlags.x;
      vToLocal = mat4(aLocal0, aLocal1, aLocal2, aLocal3); vShape = aShape;
      vMaterial = aMaterial; vMaterial2 = aMaterial2;
      vEmission = aEmission;
    }`, `
    uniform float uLight, uPerspective, uNear, uFar, uBase, uRatio; uniform vec3 uRay; uniform vec2 uOrigin, uInner;
    uniform mat3 uFrame; uniform int uSide;
    flat in mat4 vToLocal; flat in vec4 vShape; flat in vec3 vLinear; flat in float vShade;
    flat in vec3 vEmission;
    flat in vec4 vMaterial; flat in vec4 vMaterial2;
    ${QUADRIC_CAST}
    SHADE_GLSL
    void main() {
      // The sight ray through this pixel in box coordinates, its parameter
      // the camera depth.
      vec2 ab = ((gl_FragCoord.xy/uRatio-uOrigin)/uInner-0.5)/(vec2(uInner.y/uInner.x, 1.0)*0.5*uBase);
      vec3 origin = uFrame*(uPerspective > 0.5 ? vec3(0.0, 0.0, -uDistance) : vec3(ab, -uDistance));
      vec3 direction = uFrame*(uPerspective > 0.5 ? vec3(ab, 1.0) : vec3(0.0, 0.0, 1.0));
      origin = uTarget+origin/uScale; direction /= uScale;
      vec4 a = vToLocal*vec4(origin, 1.0), b = vToLocal*vec4(direction, 0.0);
      // Parameters count from the ray's point nearest the primitive's centre,
      // where the quadratic loses the least precision.
      vec3 centre = vec3(0.0, 0.0, vShape.x < 1.5 ? 0.0 : 0.5), p0 = a.xyz-centre*a.w, p1 = b.xyz-centre*b.w;
      float shift = dot(p1, p1) > 0.0 ? -dot(p0, p1)/dot(p1, p1) : 0.0;
      a += shift*b;
      vec4 span = quadricCast(vShape.xy, a, b);
      vec2 hit = vec2(0.0, -1.0);
      for (int side = 0; side < 2; side++) {
        vec2 h = side == 0 ? span.xy : span.zw;
        if ((uSide == 1 && side == 1) || (uSide == 2 && side == 0) || h.y < -0.5 || hit.y > -0.5) continue;
        if ((h.y > 0.5 && h.y < 1.5 && vShape.z < 0.5) || (h.y > 1.5 && vShape.w < 0.5)) continue;
        float d = shift+h.x;
        if (d < uNear || d > uFar || outsideData(origin+d*direction)) continue;
        hit = h;
      }
      if (hit.y < -0.5) discard;
      float depth = shift+hit.x;
      vec3 m = origin+depth*direction;
      float z = uPerspective > 0.5 ? (uFar+uNear)/(uFar-uNear)-2.0*uFar*uNear/((uFar-uNear)*depth) : 2.0*(depth-uNear)/(uFar-uNear)-1.0;
      gl_FragDepth = clamp(0.5*z+0.5, 0.0, 1.0);
      vec3 l = clamp(vLinear, 0.0, 1.0);
      if (vShade > 0.5 && uLight > 0.5) {
        // Outward normal: the gradient of the curved surface's form or of the
        // end plane's coordinate, carried to box space by the transposed
        // inverse placement.
        vec4 x = a+hit.x*b, g;
        if (hit.y < 0.5) {
          float c = vShape.y-1.0, w = x.w+c*x.z;
          g = vShape.x < 1.5 ? vec4(x.xyz, -x.w) : vec4(x.x, x.y, -c*w, -w);
        } else {
          float s = hit.y < 1.5 ? -1.0 : 1.0;
          g = vec4(0.0, 0.0, s/x.w, -s*x.z/(x.w*x.w));
        }
        vec3 n = (g*vToLocal).xyz/uScale;
        if (dot(n, n) > 0.0) {
          vec3 q = (m-uTarget)*uScale;
          vec3 v = uViewer > 0.0 ? normalize(-uViewer*0.5*length(uScale)*uForward-q) : uPerspective > 0.5 ? normalize(-uDistance*uForward-q) : -uRay;
          l = clamp(shade(normalize(n), q, v, l, vMaterial, vMaterial2, vec4(0.0), vec4(0.0), vec4(0.0)), 0.0, 1.0);
        }
      }
      l += vEmission;
      emitAt(vec4(clamp(toSrgb(l), 0.0, 1.0), vColour.a), m, gl_FragDepth);
    }`];
  SHADERS[DISC] = SHADERS[MARKER];

  // mode: false for colour, true for pick ids, 'depth' for camera depth.
  // The shading kernel's GLSL; programs of SHADED kinds compile once the
  // widget data has supplied it.
  let shadeGlsl = '';
  const MAX_LIGHTS = 8;
  function compile(gl, kind, mode) {
    const header = '#version 300 es\nprecision highp float;\nprecision highp int;\n' + (mode === true ? '#define PICK\n' : '') +
      (mode === 'depth' ? '#define DEPTH\n' : '') + (INSTANCED.has(kind) ? '#define INSTANCED\n' : '');
    return shaderProgram(gl, header+PROJECT+SHADERS[kind][0].replace('SHADE_GLSL', shadeGlsl), header+FRAGMENT+SHADERS[kind][1].replace('SHADE_GLSL', shadeGlsl),
      LAYOUTS[kind].concat(STREAMS[kind].map(n => [n])).map(a => a[0]));
  }
  function shaderProgram(gl, vertex, fragment, attributes = []) {
    const shader = (type, source) => {
      const s = gl.createShader(type); gl.shaderSource(s, source); gl.compileShader(s);
      if (!gl.getShaderParameter(s, gl.COMPILE_STATUS)) throw Error(gl.getShaderInfoLog(s));
      return s;
    };
    const p = gl.createProgram();
    const shaders = [shader(gl.VERTEX_SHADER, vertex), shader(gl.FRAGMENT_SHADER, fragment)];
    shaders.forEach(s => gl.attachShader(p, s));
    attributes.forEach((a, loc) => gl.bindAttribLocation(p, loc, a));
    gl.linkProgram(p);
    if (!gl.getProgramParameter(p, gl.LINK_STATUS)) throw Error(gl.getProgramInfoLog(p));
    shaders.forEach(s => gl.deleteShader(s));
    const cache = {};
    p.uniform = name => name in cache ? cache[name] : (cache[name] = gl.getUniformLocation(p, name));
    return p;
  }

  // Eye-dome lighting of depth_cue_3d(edl) (Boucheny 2009), the formula of
  // the raster backend: the camera depth of the opaque data is drawn into a
  // float target; a full-panel pass then multiplies each pixel by
  // exp(-40 * strength * r), where r averages over the eight neighbours how
  // far each lies in front in log2 of the depth normalised to the near-far
  // range. Empty pixels lie at the far plane and are not darkened.
  class EyeDome {
    constructor(gl) {
      this.gl = gl;
      this.depth = gl.createRenderbuffer(); this.texture = gl.createTexture(); this.framebuffer = gl.createFramebuffer();
      this.vao = gl.createVertexArray();
      this.program = shaderProgram(gl, `#version 300 es
        void main() { vec2 p = vec2((gl_VertexID << 1) & 2, gl_VertexID & 2); gl_Position = vec4(p*2.0-1.0, 0.0, 1.0); }`,
        `#version 300 es
        precision highp float;
        uniform highp sampler2D uDepth; uniform float uStrength, uNear, uFar;
        out vec4 colour;
        float level(ivec2 p) {
          float z = texelFetch(uDepth, clamp(p, ivec2(0), textureSize(uDepth, 0)-1), 0).r;
          return z > 0.0 ? log2(clamp((z-uNear)/(uFar-uNear), 1e-6, 1.0)) : 0.0;
        }
        void main() {
          ivec2 p = ivec2(gl_FragCoord.xy);
          if (texelFetch(uDepth, p, 0).r <= 0.0) { colour = vec4(1.0); return; }
          float centre = level(p), response = 0.0;
          for (int dy = -1; dy <= 1; dy++) for (int dx = -1; dx <= 1; dx++)
            if (dx != 0 || dy != 0) response += max(0.0, centre-level(p+ivec2(dx, dy)));
          colour = vec4(vec3(exp(-40.0*uStrength*response/8.0)), 1.0);
        }`);
    }
    resize(width, height) {
      if (width === this.width && height === this.height) return;
      const gl = this.gl; this.width = width; this.height = height;
      gl.bindTexture(gl.TEXTURE_2D, this.texture);
      gl.texImage2D(gl.TEXTURE_2D, 0, gl.R32F, width, height, 0, gl.RED, gl.FLOAT, null);
      [gl.TEXTURE_MIN_FILTER, gl.TEXTURE_MAG_FILTER].forEach(f => gl.texParameteri(gl.TEXTURE_2D, f, gl.NEAREST));
      gl.bindRenderbuffer(gl.RENDERBUFFER, this.depth); gl.renderbufferStorage(gl.RENDERBUFFER, gl.DEPTH_COMPONENT24, width, height);
      gl.bindFramebuffer(gl.FRAMEBUFFER, this.framebuffer);
      gl.framebufferTexture2D(gl.FRAMEBUFFER, gl.COLOR_ATTACHMENT0, gl.TEXTURE_2D, this.texture, 0);
      gl.framebufferRenderbuffer(gl.FRAMEBUFFER, gl.DEPTH_ATTACHMENT, gl.RENDERBUFFER, this.depth);
      if (gl.checkFramebufferStatus(gl.FRAMEBUFFER) !== gl.FRAMEBUFFER_COMPLETE) throw Error('The eye-dome lighting framebuffer is unavailable.');
    }
    bind() { this.gl.bindFramebuffer(this.gl.FRAMEBUFFER, this.framebuffer); }
    // Multiplies the default framebuffer's colour by the shading, alpha kept.
    shade(strength, near, far) {
      const gl = this.gl, p = this.program;
      gl.bindFramebuffer(gl.FRAMEBUFFER, null);
      gl.disable(gl.DEPTH_TEST); gl.depthMask(false);
      gl.enable(gl.BLEND); gl.blendFuncSeparate(gl.ZERO, gl.SRC_COLOR, gl.ZERO, gl.ONE);
      gl.useProgram(p); gl.bindVertexArray(this.vao);
      gl.activeTexture(gl.TEXTURE0); gl.bindTexture(gl.TEXTURE_2D, this.texture); gl.uniform1i(p.uniform('uDepth'), 0);
      gl.uniform1f(p.uniform('uStrength'), strength); gl.uniform1f(p.uniform('uNear'), near); gl.uniform1f(p.uniform('uFar'), far);
      gl.drawArrays(gl.TRIANGLES, 0, 3);
    }
    release() {
      const gl = this.gl;
      gl.deleteFramebuffer(this.framebuffer); gl.deleteTexture(this.texture); gl.deleteRenderbuffer(this.depth);
      gl.deleteVertexArray(this.vao); gl.deleteProgram(this.program);
    }
  }

  // Weighted blended transparency (McGuire and Bavoil 2013) accumulates
  // linear-light colour and alpha weights separately from the product of
  // fragment transmittances.
  //
  // Faces of an alpha_mode = "surface" sheet count once per pixel: only the
  // nearest fragment of each sheet enters the accumulation, as in the static
  // backends. A sheet pass copies the opaque depth into a second depth buffer,
  // draws the sheet's faces depth-only with a LESS test, which leaves the
  // nearest sheet depth where the sheet is in front of the opaque scene, and
  // accumulates the same faces with an EQUAL test against it: a one-layer
  // depth peel per sheet (Everitt 2001; Bavoil and Myers 2008). The same
  // program and vertices write and test the depth, so the nearest fragment
  // passes exactly, and the rasteriser's fill rule keeps shared edges from
  // passing twice. Sheets whose screen boxes do not overlap share one pass.
  class Transparency {
    constructor(gl) {
      this.gl = gl;
      if (!gl.getExtension('EXT_color_buffer_float')) throw Error('Transparent scenes need WebGL 2 with EXT_color_buffer_float.');
      this.depth = gl.createRenderbuffer();
      this.targets = [gl.RGBA8, gl.RGBA8, gl.RGBA16F, gl.RGBA8].map(format =>
        ({format, framebuffer: gl.createFramebuffer(), texture: gl.createTexture()}));
      this.sheetDepth = gl.createRenderbuffer();
      this.sheetTargets = [null, 2, 3].map(texture => ({texture, framebuffer: gl.createFramebuffer()}));
      this.vao = gl.createVertexArray();
      this.program = shaderProgram(gl, `#version 300 es
        void main() { vec2 p = vec2((gl_VertexID << 1) & 2, gl_VertexID & 2); gl_Position = vec4(p*2.0-1.0, 0.0, 1.0); }`,
        `#version 300 es
        precision highp float;
        uniform sampler2D uScene, uAccum, uReveal; uniform vec2 uSize; uniform bool uCopy;
        out vec4 colour;
        ${COLOUR_SPACE}
        void main() {
          vec2 uv = gl_FragCoord.xy/uSize;
          vec4 base = texture(uScene, uv);
          if (uCopy) { colour = base; return; }
          vec4 accum = texture(uAccum, uv);
          float alpha = 1.0-texture(uReveal, uv).r;
          vec3 average = accum.rgb/max(accum.a, 1e-8);
          float total = alpha+base.a*(1.0-alpha);
          vec3 rgb = average*alpha+toLinear(base.rgb/max(base.a, 1e-8))*base.a*(1.0-alpha);
          colour = vec4(toSrgb(clamp(rgb/max(total, 1e-8), 0.0, 1.0))*total, total);
        }`);
    }
    resize(width, height) {
      if (width === this.width && height === this.height) return;
      const gl = this.gl; this.width = width; this.height = height;
      gl.bindRenderbuffer(gl.RENDERBUFFER, this.depth); gl.renderbufferStorage(gl.RENDERBUFFER, gl.DEPTH_COMPONENT24, width, height);
      this.targets.forEach(t => {
        gl.bindTexture(gl.TEXTURE_2D, t.texture);
        gl.texImage2D(gl.TEXTURE_2D, 0, t.format, width, height, 0, gl.RGBA, t.format === gl.RGBA16F ? gl.HALF_FLOAT : gl.UNSIGNED_BYTE, null);
        [gl.TEXTURE_MIN_FILTER, gl.TEXTURE_MAG_FILTER].forEach(f => gl.texParameteri(gl.TEXTURE_2D, f, gl.NEAREST));
        [gl.TEXTURE_WRAP_S, gl.TEXTURE_WRAP_T].forEach(f => gl.texParameteri(gl.TEXTURE_2D, f, gl.CLAMP_TO_EDGE));
        gl.bindFramebuffer(gl.FRAMEBUFFER, t.framebuffer);
        gl.framebufferTexture2D(gl.FRAMEBUFFER, gl.COLOR_ATTACHMENT0, gl.TEXTURE_2D, t.texture, 0);
        gl.framebufferRenderbuffer(gl.FRAMEBUFFER, gl.DEPTH_ATTACHMENT, gl.RENDERBUFFER, this.depth);
        if (gl.checkFramebufferStatus(gl.FRAMEBUFFER) !== gl.FRAMEBUFFER_COMPLETE) throw Error('The transparency framebuffer is unavailable.');
      });
      gl.bindRenderbuffer(gl.RENDERBUFFER, this.sheetDepth); gl.renderbufferStorage(gl.RENDERBUFFER, gl.DEPTH_COMPONENT24, width, height);
      this.sheetTargets.forEach(t => {
        gl.bindFramebuffer(gl.FRAMEBUFFER, t.framebuffer);
        if (t.texture != null) gl.framebufferTexture2D(gl.FRAMEBUFFER, gl.COLOR_ATTACHMENT0, gl.TEXTURE_2D, this.targets[t.texture].texture, 0);
        else gl.drawBuffers([gl.NONE]);
        gl.framebufferRenderbuffer(gl.FRAMEBUFFER, gl.DEPTH_ATTACHMENT, gl.RENDERBUFFER, this.sheetDepth);
        if (gl.checkFramebufferStatus(gl.FRAMEBUFFER) !== gl.FRAMEBUFFER_COMPLETE) throw Error('The sheet framebuffer is unavailable.');
      });
    }
    // Starts a sheet pass: the opaque depth becomes the sheet depth, bound for
    // the depth-only draw. bindSheet(1) and bindSheet(2) then select the
    // accumulation and transmittance targets tested against it.
    startSheet() {
      const gl = this.gl;
      gl.bindFramebuffer(gl.READ_FRAMEBUFFER, this.targets[3].framebuffer);
      gl.bindFramebuffer(gl.DRAW_FRAMEBUFFER, this.sheetTargets[0].framebuffer);
      gl.blitFramebuffer(0, 0, this.width, this.height, 0, 0, this.width, this.height, gl.DEPTH_BUFFER_BIT, gl.NEAREST);
      gl.bindFramebuffer(gl.FRAMEBUFFER, this.sheetTargets[0].framebuffer);
    }
    bindSheet(pass) { this.gl.bindFramebuffer(this.gl.FRAMEBUFFER, this.sheetTargets[pass].framebuffer); }
    bind(index, clear) {
      const gl = this.gl;
      gl.bindFramebuffer(gl.FRAMEBUFFER, this.targets[index].framebuffer);
      if (clear != null) { gl.clearColor(clear, clear, clear, clear); gl.clear(gl.COLOR_BUFFER_BIT); }
    }
    resolve(source, copy = false) {
      const gl = this.gl, p = this.program;
      if (copy) gl.bindFramebuffer(gl.FRAMEBUFFER, null); else this.bind(1-source);
      gl.disable(gl.BLEND); gl.disable(gl.DEPTH_TEST); gl.depthMask(false);
      gl.useProgram(p); gl.bindVertexArray(this.vao); gl.uniform2f(p.uniform('uSize'), this.width, this.height);
      gl.uniform1i(p.uniform('uCopy'), copy ? 1 : 0);
      [source, 2, 3].forEach((index, unit) => {
        gl.activeTexture(gl.TEXTURE0+unit); gl.bindTexture(gl.TEXTURE_2D, this.targets[index].texture);
        gl.uniform1i(p.uniform(['uScene', 'uAccum', 'uReveal'][unit]), unit);
      });
      gl.drawArrays(gl.TRIANGLES, 0, 3);
      return 1-source;
    }
    release() {
      const gl = this.gl;
      this.targets.forEach(t => { gl.deleteFramebuffer(t.framebuffer); gl.deleteTexture(t.texture); });
      this.sheetTargets.forEach(t => gl.deleteFramebuffer(t.framebuffer));
      gl.deleteRenderbuffer(this.sheetDepth);
      gl.deleteRenderbuffer(this.depth); gl.deleteVertexArray(this.vao); gl.deleteProgram(this.program);
    }
  }

  // An interleaved vertex array that grows as primitives are added.
  class Vertices {
    constructor(layout) {
      let offset = 0;
      this.attrs = layout.map(([name, size, type]) => {
        const a = {name, size, type, offset};
        offset += type === 'f32' || type === 'u32' ? 4*size : size;
        offset = Math.ceil(offset/4)*4;
        return a;
      });
      this.byName = {}; this.attrs.forEach(a => { this.byName[a.name] = a; });
      this.stride = offset; this.count = 0; this.allocate(256);
    }
    allocate(capacity) {
      const old = this.u8, buffer = new ArrayBuffer(capacity*this.stride);
      this.capacity = capacity; this.f32 = new Float32Array(buffer); this.u32 = new Uint32Array(buffer); this.u8 = new Uint8Array(buffer);
      if (old) this.u8.set(old);
    }
    add(values) {
      if (this.count === this.capacity) this.allocate(this.capacity*2);
      const v = this.count++;
      return this.set(v, values);
    }
    set(v, values) {
      for (const name in values) {
        const a = this.byName[name], x = values[name], base = v*this.stride+a.offset;
        if (a.type === 'f32') for (let k = 0; k < a.size; k++) this.f32[base/4+k] = x[k];
        else if (a.type === 'u32') this.u32[base/4] = x;
        else if (a.type === 'u8n') for (let k = 0; k < a.size; k++) this.u8[base+k] = Math.round(Math.max(0, Math.min(1, x[k]))*255);
        else for (let k = 0; k < a.size; k++) this.u8[base+k] = x[k];
      }
      return v;
    }
    data() { return this.u8.subarray(0, this.count*this.stride); }
  }

  // Growable element indices of one primitive kind.
  class Indices {
    constructor(capacity = 256) { this.data = new Uint32Array(capacity); this.length = 0; }
    reserve(n) {
      if (this.length+n <= this.data.length) return;
      const data = new Uint32Array(Math.max(2*this.data.length, this.length+n));
      data.set(this.data.subarray(0, this.length)); this.data = data;
    }
    push() {
      const n = arguments.length;
      this.reserve(n);
      for (let k = 0; k < n; k++) this.data[this.length++] = arguments[k];
    }
    array() { return this.data.slice(0, this.length); }
  }

  function bindAttributes(gl, vertices, start = 0, divisor = 0) {
    vertices.attrs.forEach((a, loc) => {
      const offset = a.offset+start*vertices.stride;
      gl.enableVertexAttribArray(loc);
      if (a.type === 'u32') gl.vertexAttribIPointer(loc, a.size, gl.UNSIGNED_INT, vertices.stride, offset);
      else gl.vertexAttribPointer(loc, a.size, a.type === 'f32' ? gl.FLOAT : gl.UNSIGNED_BYTE, a.type === 'u8n', vertices.stride, offset);
      gl.vertexAttribDivisor(loc, divisor);
    });
  }

  // A face of a packet, row `row` of its face table: its fields and corners
  // stay in the packet's columns and are read on demand. `points` can be
  // set (glyph faces set them), `partition` too (furniture sets it).
  class Face {
    constructor(packet, row, furniture) {
      this.packet = packet; this.row = row; this.furniture = furniture;
      this.partition = packet.faces.partition[row]; this.ownPoints = null; this.glyph = undefined;
      this.index = 0; this.vertexStart = 0; this.vertexCount = 0; this.elementStart = 0; this.elementCount = 0;
      this.skip = false; this.hidden = false; this.dimmed = false; this.translucent = false;
    }
    get kind() { return FACE; }
    get table() { return this.packet.faces; }
    get cornerStart() { return this.packet.faces.offset[this.row]-1; }
    get cornerCount() { return this.packet.faces.count[this.row]; }
    get style() { return this.packet.faces.style_id[this.row]-1; }
    get material() { return this.packet.materials.row(this.style); }
    get opacity() { return this.packet.faces.opacity[this.row]; }
    get primitiveId() { return this.packet.faces.primitive_id[this.row]; }
    get layer() { return this.packet.faces.layer_id[this.row]; }
    get source() { return this.packet.faces.source_row[this.row]; }
    get sheet() { return this.packet.face_sheet[this.row] || 0; }
    get points() {
      if (this.ownPoints) return this.ownPoints;
      const P = this.packet, out = [];
      for (let j = 0; j < this.cornerCount; j++) {
        const v = P.corners.vertex[this.cornerStart+j]-1;
        out.push([P.vertices.x[v], P.vertices.y[v], P.vertices.z[v]]);
      }
      return out;
    }
    set points(value) { this.ownPoints = value; }
  }

  // Fill and normal of the faces of a packet: its own faces' fields for the
  // first `n` faces, then those of its lattice faces, a cell fill and a
  // normal of three floats (NaN for none) per face.
  class LatticeFaceFields {
    constructor(own, n, fill, normal) { this.own = own; this.n = n; this.fill = fill; this.normal = normal; }
    read(key, i, out) {
      if (i < this.n) return this.own.read(key, i, out);
      const c = i-this.n, N = this.normal;
      if (key === 'fill') return this.fill.read('fill', c, out);
      if (key !== 'normal' || !N || !Number.isFinite(N[3*c])) return null;
      out[0] = N[3*c]; out[1] = N[3*c+1]; out[2] = N[3*c+2];
      return out;
    }
  }

  // The faces of a packet's lattices join its face table after its own
  // faces, as the scene contract defines them: per cell three corners at its
  // points' vertices, cell code 2*(a*(columns-1)+b)+h giving the triangle
  // (a, b), (a+1, b), (a, b+1) for h = 0 and (a+1, b), (a+1, b+1), (a, b+1)
  // for h = 1 of points a*columns+b; the lattice's id (counted up), layer,
  // style, partition and opacity; the source row of the first corner; the
  // cell's fill; and the mean of the corners' unit point normals,
  // renormalised, where all three are given.
  function expandLattices(packet) {
    const L = packet.lattices;
    packet.lattices = null;
    const g = {};
    Object.keys(L.grids).forEach(k => { g[k] = column(L.grids[k]); });
    const point = column(L.point), pointSource = column(L.source_row), cell = column(L.cell);
    const given = L.normal ? column(L.normal_given) : null, oct = L.normal ? new Int16Array(columnBytes(L.normal).buffer) : null;
    const F = packet.faces, C = packet.corners, nf0 = F.offset.length, nc0 = C.vertex.length, nc = cell.length;
    const extend = (a, n, fill) => { const out = new a.constructor(a.length+n); out.set(a); if (fill !== 0) out.fill(fill, a.length); return out; };
    Object.keys(F).forEach(k => { F[k] = extend(F[k], nc, k === 'coverage_opaque' ? 1 : 0); });
    Object.keys(C).forEach(k => { C[k] = extend(C[k], 3*nc, k === 'vertex' ? 0 : NaN); });
    const normal = oct ? new Float32Array(3*nc) : null, unit = [0, 0, 0];
    let p0 = 0, c = 0;
    for (let k = 0; k < g.primitive_id.length; k++) {
      const columns = g.columns[k], np = g.vertex_count[k], first = point[p0], last = point[p0+np-1];
      // Position of each lattice point among the lattice's points.
      const slot = new Int32Array(last-first+1).fill(-1);
      for (let i = 0; i < np; i++) slot[point[p0+i]-first] = i;
      for (let e = c+g.cell_count[k]; c < e; c++) {
        const code = cell[c], h = code & 1, q = code >> 1, a = Math.floor(q/(columns-1)), b = q-a*(columns-1), at = a*columns+b;
        const corners = h ? [at+columns, at+columns+1, at+1] : [at, at+columns, at+1];
        const f = nf0+c, o = nc0+3*c;
        let sx = 0, sy = 0, sz = 0, defined = !!normal;
        for (let j = 0; j < 3; j++) {
          const i = slot[corners[j]-first];
          C.vertex[o+j] = g.vertex_offset[k]+i;
          if (defined && given[p0+i]) { octahedral(oct, p0+i, unit); sx += unit[0]; sy += unit[1]; sz += unit[2]; } else defined = false;
          if (j === 0) F.source_row[f] = pointSource[p0+i];
        }
        F.primitive_id[f] = g.primitive_id[k]+c-(e-g.cell_count[k]); F.layer_id[f] = g.layer_id[k]; F.style_id[f] = g.style_id[k];
        F.offset[f] = o+1; F.count[f] = 3; F.partition[f] = g.partition[k]; F.opacity[f] = g.opacity[k];
        if (normal) {
          const l = Math.sqrt(sx*sx+sy*sy+sz*sz);
          if (defined && l > 0) { normal[3*c] = sx/l; normal[3*c+1] = sy/l; normal[3*c+2] = sz/l; } else normal[3*c] = NaN;
        }
      }
      p0 += np;
    }
    packet.face_fields = new LatticeFaceFields(packet.face_fields, nf0, new MaterialTable(L.fill), normal);
  }

  function packetPrimitives(packet, furniture, glyphs = new Map()) {
    ['vertices','corners','faces','polylines','markers','text','footprints','footprint_vertices','quadrics'].forEach(name => {
      if (packet[name]) Object.keys(packet[name]).forEach(key => { packet[name][key] = column(packet[name][key]); });
    });
    const materials = packet.materials = packet.materials instanceof MaterialTable ? packet.materials : new MaterialTable(packet.materials);
    // Each face's own fill and normal, one row per face.
    if (!(packet.face_fields instanceof MaterialTable || packet.face_fields instanceof LatticeFaceFields))
      packet.face_fields = new MaterialTable(packet.face_fields);
    if (packet.lattices) expandLattices(packet);
    packet.face_sheet = column(packet.face_sheet);
    const vx = packet.vertices.x, vy = packet.vertices.y, vz = packet.vertices.z, corner = packet.corners.vertex;
    // Optional corner normals and encoded colours of smooth layers.
    const cornerColumns = names => names.every(n => packet.corners[n]) ? names.map(n => packet.corners[n]) : null;
    const cornerNormal = cornerColumns(['normal_x', 'normal_y', 'normal_z']), cornerColour = cornerColumns(['red', 'green', 'blue']);
    const cornerUv = cornerColumns(['u', 'v']);
    packet.cornerNormal = cornerNormal; packet.cornerColour = cornerColour; packet.cornerUv = cornerUv;
    const result = [];
    ['faces', 'polylines', 'markers', 'text'].forEach((name, kind) => {
      const t = packet[name];
      for (let i = 0; i < t.offset.length; i++) {
        const style = t.style_id[i]-1;
        if (materials.get('anchor', style)) continue;
        if (kind === FACE) {
          const p = new Face(packet, i, furniture);
          if (glyphs.size) {
            const glyph = [];
            for (let j = 0; j < p.cornerCount; j++) glyph.push(glyphs.get(corner[p.cornerStart+j]));
            if (glyph.some(Boolean)) p.glyph = glyph;
          }
          result.push(p);
          continue;
        }
        const points = [], glyph = [];
        for (let j = 0; j < t.count[i]; j++) {
          const v = corner[t.offset[i]+j-1]-1;
          points.push([vx[v], vy[v], vz[v]]); glyph.push(glyphs.get(v+1));
        }
        const p = {kind, points, style, material: materials.row(style), opacity: t.opacity[i], partition: t.partition[i], furniture, row: i, table: t, packet,
          primitiveId: t.primitive_id[i], layer: t.layer_id[i], source: t.source_row[i], sheet: 0};
        if (glyph.some(Boolean)) p.glyph = glyph;
        result.push(p);
      }
    });
    // Ray-cast quadrics: placement into the box and its inverse (16
    // column-major entries each), and the shape (kind, radius ratio, whether
    // each end disk is drawn).
    const q = packet.quadrics;
    for (let i = 0; q && q.kind && i < q.kind.length; i++) {
      const toBox = Array.from(q.to_box.subarray(16*i, 16*i+16)), toLocal = Array.from(q.to_local.subarray(16*i, 16*i+16));
      const kind = q.kind[i], ratio = kind === 3 ? q.radius_ratio[i] : 1, z = kind === 1 ? 0 : 0.5;
      const w = z*toBox[11]+toBox[15];
      const style = q.style_id[i]-1;
      result.push({kind: QUADRIC, toBox, toLocal, style, material: materials.row(style), opacity: q.opacity[i],
        shape: [kind, ratio, kind !== 1 && q.cap_0[i] === 1 ? 1 : 0, kind !== 1 && q.cap_1[i] === 1 && ratio > 0 ? 1 : 0],
        points: [[0, 1, 2].map(k => (z*toBox[8+k]+toBox[12+k])/w)],
        partition: q.partition[i], furniture, row: i, table: q, packet, primitiveId: q.primitive_id[i],
        layer: q.layer_id[i], source: q.source_row[i], sheet: 0});
    }
    return result;
  }

  // Writes the corners of face p into the FACE vertex buffer V: position,
  // the corner normal where all three components are finite (else the face
  // normal: the face's own, or that of the first three corners), the corner
  // colour likewise (else the face's paint `colour`; always its alpha), and
  // texture coordinates when the material has a texture layer.
  const finite3 = (cols, c) => cols && Number.isFinite(cols[0][c]) && Number.isFinite(cols[1][c]) && Number.isFinite(cols[2][c]);
  const faceFill = [0, 0, 0, 0], faceNormal = [0, 0, 0];
  function faceVertices(V, p, id, clip, materialRow, colour) {
    const P = p.packet, M = P.materials, F = P.face_fields, s = p.style, vx = P.vertices.x, vy = P.vertices.y, vz = P.vertices.z, corner = P.corners.vertex;
    const N = P.cornerNormal, C = P.cornerColour, U = P.cornerUv, n = p.cornerCount, c0 = p.cornerStart;
    const texture = M.get('texture', s), layer = texture >= 0 ? texture : -1, under = F.read('fill', p.row, faceFill)[3] > 0 ? 1 : 0;
    const shade = M.get('shade', s) ? 1 : 0, vertex = M.get('vertex', s) ? 1 : 0;
    const normal = F.read('normal', p.row, faceNormal);
    let fx, fy, fz;
    if (normal) { fx = normal[0]; fy = normal[1]; fz = normal[2]; }
    else {
      const a = corner[c0]-1, b = corner[c0+1]-1, d = corner[c0+2]-1;
      const ux = vx[b]-vx[a], uy = vy[b]-vy[a], uz = vz[b]-vz[a], wx = vx[d]-vx[a], wy = vy[d]-vy[a], wz = vz[d]-vz[a];
      fx = uy*wz-uz*wy; fy = uz*wx-ux*wz; fz = ux*wy-uy*wx;
    }
    if (V.count+n > V.capacity) V.allocate(Math.max(2*V.capacity, V.count+n));
    const A = V.byName, f32 = V.f32, u32 = V.u32, u8 = V.u8, stride = V.stride;
    const unit = x => Math.round(Math.max(0, Math.min(1, x))*255);
    for (let j = 0; j < n; j++) {
      const c = c0+j, v = corner[c]-1, row = (V.count++)*stride;
      let o = (row+A.aPos.offset) >> 2; f32[o] = vx[v]; f32[o+1] = vy[v]; f32[o+2] = vz[v];
      o = (row+A.aNormal.offset) >> 2;
      if (finite3(N, c)) { f32[o] = N[0][c]; f32[o+1] = N[1][c]; f32[o+2] = N[2][c]; } else { f32[o] = fx; f32[o+1] = fy; f32[o+2] = fz; }
      o = row+A.aColour.offset;
      if (finite3(C, c)) { u8[o] = unit(C[0][c]); u8[o+1] = unit(C[1][c]); u8[o+2] = unit(C[2][c]); }
      else { u8[o] = unit(colour[0]); u8[o+1] = unit(colour[1]); u8[o+2] = unit(colour[2]); }
      u8[o+3] = unit(colour[3]);
      u32[(row+A.aId.offset) >> 2] = id;
      o = row+A.aFlags.offset; u8[o] = shade; u8[o+1] = clip; u8[o+2] = vertex; u8[o+3] = 0;
      u32[(row+A.aMaterialRow.offset) >> 2] = materialRow;
      o = (row+A.aTexture.offset) >> 2;
      const uv = layer >= 0 && U && Number.isFinite(U[0][c]) && Number.isFinite(U[1][c]);
      f32[o] = uv ? U[0][c] : 0; f32[o+1] = uv ? U[1][c] : 0; f32[o+2] = uv ? layer : -1; f32[o+3] = uv ? under : 0;
    }
  }

  // Scratch paint colour of the per-primitive loops.
  const paint = [0, 0, 0, 0];

  // Paint colour of a primitive before lighting and selection, written into
  // `out` (a new array by default): the fill of faces (their own), quadrics
  // and filled marker shapes, else the colour, with the primitive's opacity
  // as alpha where the paint is visible (or the face textured) and 0
  // elsewhere.
  function paintOf(p, out = [0, 0, 0, 0]) {
    const M = p.packet.materials, s = p.style, k = p.kind;
    if (k === FACE) p.packet.face_fields.read('fill', p.row, out);
    else M.read(k === QUADRIC || ((k === MARKER || k === DISC) && Number(M.get('shape', s)) >= 21) ? 'fill' : 'colour', s, out);
    out[3] = out[3] > 0 || (k === FACE && M.get('texture', s) >= 0) ? p.opacity : 0;
    return out;
  }

  // GPU geometry of one panel. Primitive i (0-based) carries pick id i+1;
  // furniture carries 0 and is never picked.
  // Textures of a panel as one sRGB texture array, filled as the PNG images
  // decode; `ready` runs once they are uploaded. Every layer is resampled to
  // the largest image side (at most the GPU limit), smoothly or, for sharp
  // pixels, by nearest neighbour. Magnification is linear when every texture
  // interpolates and nearest when none does; a mix is resampled to at least
  // 1024 texels a side and magnified linearly. Minification is mipmapped,
  // anisotropic where the GPU offers it. An empty layer is transparent.
  function textureArray(gl, sources, ready) {
    const texture = gl.createTexture(), layers = Math.max(1, sources.length);
    gl.bindTexture(gl.TEXTURE_2D_ARRAY, texture);
    gl.texImage3D(gl.TEXTURE_2D_ARRAY, 0, gl.SRGB8_ALPHA8, 1, 1, layers, 0, gl.RGBA, gl.UNSIGNED_BYTE, new Uint8Array(4*layers));
    [gl.TEXTURE_WRAP_S, gl.TEXTURE_WRAP_T].forEach(w => gl.texParameteri(gl.TEXTURE_2D_ARRAY, w, gl.CLAMP_TO_EDGE));
    gl.texParameteri(gl.TEXTURE_2D_ARRAY, gl.TEXTURE_MIN_FILTER, gl.NEAREST);
    gl.texParameteri(gl.TEXTURE_2D_ARRAY, gl.TEXTURE_MAG_FILTER, gl.NEAREST);
    if (!sources.length) return texture;
    const images = sources.map(s => { const image = new Image(); image.src = 'data:image/png;base64,'+s.png; return image; });
    Promise.all(images.map(image => image.decode())).then(() => {
      const limit = gl.getParameter(gl.MAX_TEXTURE_SIZE);
      const smooth = sources.map(s => !!s.interpolate), mixed = smooth.some(Boolean) && !smooth.every(Boolean);
      const side = Math.min(limit, Math.max(mixed ? 1024 : 1, ...images.map(i => Math.max(i.naturalWidth, i.naturalHeight)))), w = side, h = side;
      const canvas = document.createElement('canvas'); canvas.width = w; canvas.height = h;
      const context = canvas.getContext('2d');
      gl.bindTexture(gl.TEXTURE_2D_ARRAY, texture);
      gl.texImage3D(gl.TEXTURE_2D_ARRAY, 0, gl.SRGB8_ALPHA8, w, h, layers, 0, gl.RGBA, gl.UNSIGNED_BYTE, null);
      gl.pixelStorei(gl.UNPACK_FLIP_Y_WEBGL, true);
      images.forEach((image, k) => {
        context.clearRect(0, 0, w, h); context.imageSmoothingEnabled = !!sources[k].interpolate;
        context.drawImage(image, 0, 0, w, h);
        gl.texSubImage3D(gl.TEXTURE_2D_ARRAY, 0, 0, 0, k, w, h, 1, gl.RGBA, gl.UNSIGNED_BYTE, canvas);
      });
      gl.pixelStorei(gl.UNPACK_FLIP_Y_WEBGL, false);
      gl.generateMipmap(gl.TEXTURE_2D_ARRAY);
      gl.texParameteri(gl.TEXTURE_2D_ARRAY, gl.TEXTURE_MIN_FILTER, gl.LINEAR_MIPMAP_LINEAR);
      gl.texParameteri(gl.TEXTURE_2D_ARRAY, gl.TEXTURE_MAG_FILTER, mixed || smooth[0] ? gl.LINEAR : gl.NEAREST);
      const anisotropic = gl.getExtension('EXT_texture_filter_anisotropic');
      if (anisotropic) gl.texParameterf(gl.TEXTURE_2D_ARRAY, anisotropic.TEXTURE_MAX_ANISOTROPY_EXT,
        Math.min(16, gl.getParameter(anisotropic.MAX_TEXTURE_MAX_ANISOTROPY_EXT)));
      ready();
    }, () => {});
    return texture;
  }

  function buildScene(gl, panel, ready = () => {}) {
    const glyphs = new Map();
    arr(panel.glyphs).forEach(g => {
      const rows = column(g.rows), angle = column(g.angle);
      const vectors = {};
      ['centre', 'local', 'u', 'v', 'up'].forEach(key => { vectors[key] = g[key] == null ? null : column(g[key]); });
      const at = (key, i) => vectors[key] == null ? null : Array.from(vectors[key].slice(3*i, 3*i+3));
      rows.forEach((row, i) => glyphs.set(row, {facing: g.facing, angle: angle[i]*rad,
        centre: at('centre', i), local: at('local', i), u: at('u', i), v: at('v', i), up: at('up', i)}));
    });
    const prims = packetPrimitives(panel.scene, false, glyphs).concat(packetPrimitives(panel.furniture, true));
    prims.forEach(p => {
      if (p.kind === MARKER && p.packet.footprints.kind[p.packet.markers.footprint_id[p.row]-1] === 1) p.kind = DISC;
    });
    const vertices = {}, elements = {};
    KINDS.forEach(k => { vertices[k] = new Vertices(LAYOUTS[k]); elements[k] = new Indices(); });
    let faceCorners = 0, faceIndices = 0;
    prims.forEach(p => { if (p.kind === FACE) { faceCorners += p.cornerCount; faceIndices += 3*Math.max(0, p.cornerCount-2); } });
    vertices[FACE].allocate(Math.max(256, faceCorners));
    elements[FACE].reserve(faceIndices);
    // Rows are found by the identity of the six arrays (shared when a field
    // is constant over the packet), then by their values.
    const materialRows = [], materialIndex = new Map(), materialOf = new Map();
    const MATERIAL_FIELDS = ['material', 'material2', 'style', 'style_a', 'style_b', 'emission'];
    const fieldValues = new Array(MATERIAL_FIELDS.length);
    const materialRow = (M, s) => {
      let node = materialOf;
      for (let k = 0; k < MATERIAL_FIELDS.length; k++) {
        const v = fieldValues[k] = M.get(MATERIAL_FIELDS[k], s) ?? null;
        let next = node.get(v);
        if (!next) node.set(v, next = new Map());
        node = next;
      }
      if (node.has('row')) return node.get('row');
      const [material, material2, style, styleA, styleB, emission] = fieldValues;
      const values = [material || [1, 1, 0, 10], material2 || [1, -1, 0, 0], style || [0, 0, 0, 0],
        styleA || [0, 0, 0, 0], styleB || [0, 0, 0, 0], (emission || [0, 0, 0]).concat(0)];
      const key = values.join(';');
      if (!materialIndex.has(key)) { materialIndex.set(key, materialRows.length); materialRows.push(values); }
      node.set('row', materialIndex.get(key));
      return materialIndex.get(key);
    };
    // A packet whose six fields are constant has one row for all its faces.
    const packetRow = new Map();
    const faceMaterialRow = p => {
      const M = p.packet.materials;
      let r = packetRow.get(M);
      if (r === undefined) packetRow.set(M, r = M.varies(MATERIAL_FIELDS) ? null : materialRow(M, p.style));
      return r === null ? materialRow(M, p.style) : r;
    };
    const dashes = [], dashRows = new Map(), dashed = [];
    const dashRow = pattern => {
      const key = pattern.join(',');
      if (!dashRows.has(key)) { dashRows.set(key, dashes.length); dashes.push(pattern.slice(0, 8)); }
      return dashRows.get(key);
    };
    prims.forEach((p, i) => {
      p.index = i;
      const id = p.furniture ? 0 : i+1, clip = p.furniture || (p.kind === QUADRIC && p.table.clip_data && !p.table.clip_data[p.row]) ? 0 : 1, V = vertices[p.kind], E = elements[p.kind];
      p.vertexStart = V.count; p.elementStart = E.length;
      if (p.kind !== TEXT && paintOf(p, paint)[3] <= 0) { p.skip = true; }
      else if (p.kind === FACE && p.cornerCount >= 3) {
        faceVertices(V, p, id, clip, faceMaterialRow(p), paint);
        for (let j = 1; j < p.cornerCount-1; j++) E.push(p.vertexStart, p.vertexStart+j, p.vertexStart+j+1);
      } else if (p.kind === STROKE && !['blank', '0'].includes(String(p.material.linetype))) {
        const t = p.table, width = t.width_mm[p.row] || p.material.width_mm;
        const lineCap = [0, 2, 1][t.cap[p.row]] || 0, join = t.join[p.row] === 0 ? 2 : 0;
        const pattern = arr(p.material.dash).filter(Number.isFinite), row = pattern.length ? dashRow(pattern)+1 : 0;
        const segments = [], colour = paintOf(p);
        for (let j = 1; j < p.points.length; j++) {
          const a = p.points[j-1], b = p.points[j];
          const caps = [j === 1 ? lineCap : join, j === p.points.length-1 ? lineCap : join];
          const start = V.count;
          [[-1, 0], [1, 0], [-1, 1], [1, 1]].forEach(([side, end]) =>
            V.add({aA: a, aB: b, aCorner: [side, end, caps[0], caps[1]], aWidth: [width], aColour: colour, aId: id, aFlags: [0, clip, row, 0]}));
          E.push(start, start+1, start+2, start+2, start+1, start+3);
          segments.push(start);
        }
        if (row) dashed.push({p, segments, period: pattern.reduce((s, v) => s+v, 0)});
      } else if (p.kind === QUADRIC) {
        const b = p.toBox, l = p.toLocal;
        V.add({aBox0: b.slice(0, 4), aBox1: b.slice(4, 8), aBox2: b.slice(8, 12), aBox3: b.slice(12, 16),
          aLocal0: l.slice(0, 4), aLocal1: l.slice(4, 8), aLocal2: l.slice(8, 12), aLocal3: l.slice(12, 16), aShape: p.shape,
          aColour: paintOf(p), aId: id, aFlags: [p.material.shade ? 1 : 0, clip, 0, 0], aState: [1],
          aMaterial: p.material.material || [1, 1, 0, 10], aMaterial2: p.material.material2 || [1, -1, 0, 0], aEmission: p.material.emission || [0, 0, 0]});
        E.push(p.vertexStart);
      } else if (p.kind === MARKER || p.kind === DISC) {
        markerGeometry(p, V, E, id, clip);
      } else if (p.kind === TEXT) {
        const t = p.table, r = p.row, box = [t.width_mm[r], t.height_mm[r], t.hjust[r], t.vjust[r]];
        [[0, 0], [1, 0], [0, 1], [1, 1]].forEach(c => V.add({aPos: p.points[0], aCorner: c, aBox: box, aAngle: [t.angle[r]], aId: id}));
        E.push(p.vertexStart, p.vertexStart+1, p.vertexStart+2, p.vertexStart+2, p.vertexStart+1, p.vertexStart+3);
      }
      p.vertexCount = V.count-p.vertexStart; p.elementCount = E.length-p.elementStart;
      if (!p.elementCount) p.skip = true;
    });
    // Furniture and labels are filtered once here, so a frame's work scales
    // with them and the translucent primitives, not with the whole scene.
    const scene = {prims, dashed, kinds: {}, glyphs, glyphFaces: prims.filter(p => p.glyph && p.kind === FACE && !p.skip),
      furniture: prims.filter(p => p.furniture && !p.skip && p.kind !== TEXT),
      labels: prims.filter(p => p.kind === TEXT && !p.furniture && !p.skip)};
    KINDS.forEach(k => {
      const V = vertices[k], vao = gl.createVertexArray(), buffer = gl.createBuffer();
      gl.bindVertexArray(vao);
      gl.bindBuffer(gl.ARRAY_BUFFER, buffer); gl.bufferData(gl.ARRAY_BUFFER, INSTANCED.has(k) ? 0 : V.data(), gl.STATIC_DRAW);
      bindAttributes(gl, V);
      const streams = STREAMS[k].map((name, j) => {
        const b = gl.createBuffer(), values = new Float32Array(Math.max(1, V.count)).fill(name === 'aState' ? 1 : 0), loc = V.attrs.length+j;
        gl.bindBuffer(gl.ARRAY_BUFFER, b); gl.bufferData(gl.ARRAY_BUFFER, values, gl.DYNAMIC_DRAW);
        gl.enableVertexAttribArray(loc); gl.vertexAttribPointer(loc, 1, gl.FLOAT, false, 0, 0);
        return {name, buffer: b, values};
      });
      gl.bindVertexArray(null);
      const all = elements[k].array();
      scene.kinds[k] = {vao, buffer, streams, elements: all, count: V.count, vertices: V, instanced: INSTANCED.has(k),
        states: streams.length ? streams[0].values : new Float32Array(V.count).fill(1),
        fixed: gl.createBuffer(), frame: gl.createBuffer(), fixedRanges: [[0, 0], [0, 0], [0, 0]],
        fixedData: new Uint32Array(all.length), frameData: new Uint32Array(all.length)};
    });
    const dashTexture = gl.createTexture(), rows = Math.max(1, dashes.length), texels = new Float32Array(9*rows);
    dashes.forEach((d, r) => { texels[9*r] = d.length; d.forEach((v, j) => { texels[9*r+1+j] = v; }); });
    gl.bindTexture(gl.TEXTURE_2D, dashTexture);
    gl.texImage2D(gl.TEXTURE_2D, 0, gl.R32F, 9, rows, 0, gl.RED, gl.FLOAT, texels);
    [gl.TEXTURE_MIN_FILTER, gl.TEXTURE_MAG_FILTER].forEach(f => gl.texParameteri(gl.TEXTURE_2D, f, gl.NEAREST));
    scene.dashTexture = dashTexture;
    const materialTexture = gl.createTexture(), texelCount = Math.max(1, 6*materialRows.length);
    const materialWidth = Math.min(MATERIAL_TEXTURE_WIDTH, texelCount), materialHeight = Math.ceil(texelCount/MATERIAL_TEXTURE_WIDTH);
    const materialTexels = new Float32Array(4*materialWidth*materialHeight);
    materialRows.forEach((values, r) => values.forEach((v, k) => materialTexels.set(v, 4*(6*r+k))));
    gl.bindTexture(gl.TEXTURE_2D, materialTexture);
    gl.texImage2D(gl.TEXTURE_2D, 0, gl.RGBA32F, materialWidth, materialHeight, 0, gl.RGBA, gl.FLOAT, materialTexels);
    [gl.TEXTURE_MIN_FILTER, gl.TEXTURE_MAG_FILTER].forEach(f => gl.texParameteri(gl.TEXTURE_2D, f, gl.NEAREST));
    scene.materialTexture = materialTexture;
    scene.textures = textureArray(gl, arr(panel.scene.textures), ready);
    scene.release = () => {
      KINDS.forEach(k => { const g = scene.kinds[k]; gl.deleteVertexArray(g.vao); [g.buffer, g.fixed, g.frame, ...g.streams.map(s => s.buffer)].forEach(b => gl.deleteBuffer(b)); });
      gl.deleteTexture(dashTexture); gl.deleteTexture(materialTexture); gl.deleteTexture(scene.textures);
    };
    return scene;
  }

  // Outline vertices are positioned in model space before the colour and id
  // passes. The same updated positions also supply face normals and labels.
  function updateGlyphs(gl, V) {
    if (!V.scene.glyphFaces.length) return;
    const b = V.basis, c = V.camera, step = 1e-3;
    const depth = b.perspective ? b.distance+step*dot(b.right, b.forward) : 1;
    const factor = step*b.base*V.data.viewport.height_mm/(2*depth);
    const k = step/Math.hypot(dot(b.right, b.right)*factor, dot(b.right, b.up)*factor);
    function planeUp(n, hint) {
      let v = sub(hint, n.map(x => x*dot(hint, n)));
      if (dot(v, v) < 1e-20) {
        const index = n.reduce((best, x, i) => Math.abs(x) < Math.abs(n[best]) ? i : best, 0);
        const axis = [0, 0, 0]; axis[index] = 1;
        v = sub(axis, n.map(x => x*dot(axis, n)));
      }
      return norm(v);
    }
    V.scene.glyphs.forEach(g => {
      const delta = g.centre.map((x, i) => (x-c.target[i])*b.scale[i]);
      const toward = b.perspective ? delta.map((x, i) => -x-b.forward[i]*b.distance) : b.ray.map(x => -x);
      let u, v, n;
      if (g.facing === 'fixed') {
        u = g.u; v = g.v; n = cross(u, v);
        if (dot(n, toward) < 0) u = u.map(x => -x);
      } else {
        n = norm(g.facing === 'camera_point' ? toward : (b.perspective ? b.forward : b.ray).map(x => -x));
        v = planeUp(n, g.up || b.up); u = norm(cross(v, n));
      }
      const x = g.local[0]*Math.cos(g.angle)-g.local[1]*Math.sin(g.angle);
      const y = g.local[0]*Math.sin(g.angle)+g.local[1]*Math.cos(g.angle);
      g.point = g.centre.map((a, i) => a+(x*u[i]+y*v[i])*k/b.scale[i]);
    });
    const geometry = V.scene.kinds[FACE], vertices = geometry.vertices, ranges = [];
    V.scene.glyphFaces.forEach(p => {
      p.points = p.glyph.map((g, i) => g ? g.point : p.points[i]);
      p.normal = cross(sub(p.points[1], p.points[0]), sub(p.points[2], p.points[0]));
      p.points.forEach((point, i) => vertices.set(p.vertexStart+i, {aPos: point, aNormal: p.normal}));
      const end = p.vertexStart+p.vertexCount, last = ranges[ranges.length-1];
      if (last && last[1] === p.vertexStart) last[1] = end;
      else ranges.push([p.vertexStart, end]);
    });
    gl.bindBuffer(gl.ARRAY_BUFFER, geometry.buffer);
    ranges.forEach(([start, end]) => gl.bufferSubData(gl.ARRAY_BUFFER, start*vertices.stride,
      vertices.u8.subarray(start*vertices.stride, end*vertices.stride)));
  }

  // Marker footprints in mm around the anchor: ellipses as one quad whose
  // fragment shader cuts the outline and border, other shapes as triangles.
  function markerGeometry(p, V, E, id, clip) {
    const fp = p.packet.footprints, i = p.packet.markers.footprint_id[p.row]-1;
    const shape = Number(p.material.shape), border = p.material.border_mm;
    const hollow = [0, 1, 2, 5, 6].includes(shape), separate = shape >= 21 && shape <= 25;
    const outline = p.material.colour.slice(), colour = paintOf(p); outline[3] *= p.opacity;
    const angle = fp.angle[i]*rad, rotate = v => [Math.cos(angle)*v[0]-Math.sin(angle)*v[1], Math.sin(angle)*v[0]+Math.cos(angle)*v[1]];
    const start = V.count;
    if (fp.kind[i] === 1) {
      const rx = fp.radius_x_mm[i], ry = fp.radius_y_mm[i];
      V.add({aPos: p.points[0], aAngle: [angle], aState: [1], aShape: [rx, ry, border],
        aColour: colour, aOutline: outline, aId: id, aFlags: [1, clip, hollow ? 1 : 0, separate ? 1 : 0]});
      E.push(start);
      return;
    }
    const fv = p.packet.footprint_vertices, rings = []; let ring, last;
    for (let j = fp.offset[i]-1; j < fp.offset[i]+fp.count[i]-1; j++) {
      if (fv.ring[j] !== last) { ring = []; rings.push(ring); last = fv.ring[j]; }
      ring.push([fv.x_mm[j], fv.y_mm[j]]);
    }
    const outer = rings[0];
    if (!outer) return;
    let inner = rings[1];
    if (!inner && (hollow || separate)) inner = outer.map(v => v.map(x => x*Math.max(0, 1-2*border/Math.max(1e-9, Math.hypot(...v)))));
    const vertex = (v, c) => V.add({aPos: p.points[0], aOffset: rotate(v), aLocal: [0, 0], aShape: [0, 0, 0], aColour: c, aOutline: c, aId: id, aFlags: [0, clip, 0, 0]});
    if (inner && inner.length === outer.length) {
      outer.forEach((v, j) => {
        const k = (j+1)%outer.length, a = vertex(v, outline), b = vertex(outer[k], outline), c = vertex(inner[j], outline), d = vertex(inner[k], outline);
        E.push(a, b, c, c, b, d);
      });
    }
    if (!hollow) {
      const ring = inner || outer, centre = ring.reduce((a, b) => a.map((v, j) => v+b[j]/ring.length), [0, 0]);
      const c = vertex(centre, colour), first = V.count;
      ring.forEach(v => vertex(v, colour));
      ring.forEach((_, j) => E.push(c, first+j, first+(j+1)%ring.length));
    }
  }

  // Proxy messages for a viewer that has not rendered yet wait on its element.
  if (HTMLWidgets.shinyMode && window.Shiny && window.Shiny.addCustomMessageHandler) {
    window.Shiny.addCustomMessageHandler('ggplot3d-proxy', message => {
      const el = document.getElementById(message.id);
      if (!el) return;
      if (el.ggplot3d) el.ggplot3d.apply(message);
      else (el.ggplot3dPending = el.ggplot3dPending || []).push(message);
    });
  }

  HTMLWidgets.widget({
    name: 'ggplot3d_view', type: 'output',
    factory: function (el, width, height) {
      el.classList.add('ggplot3d_view');
      const chrome = document.createElement('div'); chrome.className = 'gg3d-chrome';
      const canvas = document.createElement('canvas'), labels = document.createElement('canvas');
      canvas.className = 'gg3d-surface'; labels.className = 'gg3d-labels';
      canvas.tabIndex = 0;
      canvas.setAttribute('aria-label', '3D scene. Drag or use arrow keys to orbit. Wheel, pinch, plus or minus to zoom. Click to select, Escape to clear.');
      const tip = document.createElement('div'); tip.className = 'gg3d-tooltip'; tip.hidden = true; tip.setAttribute('role', 'tooltip');
      const controls = document.createElement('div'); controls.className = 'gg3d-controls';
      const play = document.createElement('button'), reset = document.createElement('button'), report = document.createElement('button');
      play.textContent = 'Play'; reset.textContent = 'Reset'; report.textContent = 'Camera code';
      play.type = reset.type = report.type = 'button'; play.hidden = true; controls.append(play, reset, report);
      const code = document.createElement('textarea'); code.className = 'gg3d-code'; code.hidden = true;
      code.readOnly = true; code.rows = 3; code.setAttribute('aria-label', 'Current coord_3d camera call');
      el.append(chrome, canvas, labels, tip, controls, code);
      const ctx = labels.getContext('2d');
      const gl = canvas.getContext('webgl2', {alpha: true, antialias: true, preserveDrawingBuffer: true});
      if (!gl) {
        el.replaceChildren(document.createTextNode('WebGL 2 is unavailable. Enable WebGL to view this scene.'));
        return {renderValue: function () {}, resize: function () {}};
      }
      const programs = {}, pickPrograms = {};
      KINDS.forEach(k => { if (!SHADED.has(k)) { programs[k] = compile(gl, k, false); pickPrograms[k] = compile(gl, k, true); } });
      const pickTarget = {framebuffer: gl.createFramebuffer(), colour: gl.createRenderbuffer(), depth: gl.createRenderbuffer(), panel: -1};
      let transparency = null, eyeDome = null, depthPrograms = null;
      let data, views = [], frame, active = 0, frameRequest, pickRequest, hovered = null;
      let selected = new Set(), filter = null, selectionHandle = null, filterHandle = null;
      let playback = null, pathIndex = 0, group = null;

      function frameLayout() {
        const ppm = Math.min(width/frame.width_mm, height/frame.height_mm);
        return {ppm, x: (width-frame.width_mm*ppm)/2, y: (height-frame.height_mm*ppm)/2};
      }
      function project(V, p) {
        const b = V.basis, L = V.layout, c = V.camera;
        const delta = p.map((v, i) => (v-c.target[i])*b.scale[i]);
        const depth = b.distance+dot(delta, b.forward);
        const m = b.base/(b.perspective ? depth : 1)/2;
        return [L.ox+(0.5+dot(delta, b.right)*m*V.data.viewport.height_mm/V.data.viewport.width_mm)*L.iw,
          L.oy+(0.5+dot(delta, b.up)*m)*L.ih, depth];
      }
      function visiblePoint(V, p) {
        const q = project(V, p);
        return q[2] >= V.basis.near && q[2] <= V.basis.far && (!V.camera.clip_data || p.every(v => v >= 0 && v <= 1));
      }
      // A pane faces away when its outward normal points away from the eye.
      function rearFacing(V, normal, points) {
        const b = V.basis, centre = [0, 1, 2].map(i => points.reduce((s, v) => s+v[i], 0)/points.length);
        const delta = centre.map((v, i) => (v-V.camera.target[i])*b.scale[i]);
        const toward = b.perspective ? b.forward.map((v, i) => -v*b.distance-delta[i]) : b.ray.map(v => -v);
        const facing = dot(normal, toward);
        return facing <= 64*Number.EPSILON*Math.max(1, Math.abs(facing));
      }
      function furnitureVisible(V, p) {
        const f = p.material.frame;
        if (!f) return true;
        const names = arr(f.panes), normals = f.normals || [], framing = V.data.framing;
        const rear = normals.every(n => rearFacing(V, n, p.points));
        p.partition = V.camera.clip_data ? (rear ? 0 : 2) : 1;
        if (f.type === 'edge') return framing.box === 'all' || (framing.box === 'back' && rear);
        const name = names[0], panes = arr(framing.panes);
        return panes.includes(name) || (panes.includes('floor') && arr(framing.floor).includes(name)) ||
          (panes.includes('back') && arr(framing.back).includes(name) && rear);
      }

      // Selection state: dimmed primitives move to the translucent pass,
      // filtered primitives leave the scene.
      function uploadOrder(g, buffer, indices, count, usage) {
        if (g.instanced) {
          const source = g.vertices, bytes = new Uint8Array(count*source.stride);
          for (let i = 0; i < count; i++) {
            const j = indices[i], begin = j*source.stride;
            source.f32[(begin+source.byName.aState.offset)/4] = g.states[j];
            bytes.set(source.u8.subarray(begin, begin+source.stride), i*source.stride);
          }
          gl.bindBuffer(gl.ARRAY_BUFFER, g[buffer]); gl.bufferData(gl.ARRAY_BUFFER, bytes, usage);
        } else {
          gl.bindBuffer(gl.ELEMENT_ARRAY_BUFFER, g[buffer]); gl.bufferData(gl.ELEMENT_ARRAY_BUFFER, indices.subarray(0, count), usage);
        }
      }
      function applyState(V) {
        const S = V.scene, dim = data.selection.dim;
        KINDS.forEach(k => S.kinds[k].states.fill(1));
        const keyed = filter || selected.size > 0;
        S.prims.forEach(p => {
          const id = keyed ? identity(V, p) : null, key = id ? id.key : null;
          p.hidden = !!(filter && id && id.crosstalk && !filter.has(key));
          p.dimmed = !p.furniture && selected.size > 0 && !selected.has(key);
          if (p.dimmed && !p.skip) S.kinds[p.kind].states.fill(dim, p.vertexStart, p.vertexStart+p.vertexCount);
          const outline = (p.kind === MARKER || p.kind === DISC) && p.material.colour[3]*p.opacity < 1;
          const coverageOpaque = p.kind !== FACE || !p.table.coverage_opaque || Boolean(p.table.coverage_opaque[p.row]);
          p.translucent = paintOf(p, paint)[3] < 1 || !coverageOpaque || outline || p.dimmed;
        });
        // Opaque primitives per kind and partition, in primitive order.
        const opaque = {};
        KINDS.forEach(k => { opaque[k] = [[], [], []]; });
        S.prims.forEach(p => {
          if (p.furniture || p.skip || p.hidden || p.translucent || p.kind === TEXT) return;
          const bucket = opaque[p.kind][p.partition];
          if (bucket) bucket.push(p);
        });
        KINDS.forEach(k => {
          const g = S.kinds[k], s = g.streams[0];
          if (s) { gl.bindBuffer(gl.ARRAY_BUFFER, s.buffer); gl.bufferSubData(gl.ARRAY_BUFFER, 0, s.values); }
          let n = 0;
          [0, 1, 2].forEach(part => {
            const start = n;
            opaque[k][part].forEach(p => {
              g.fixedData.set(g.elements.subarray(p.elementStart, p.elementStart+p.elementCount), n); n += p.elementCount;
            });
            g.fixedRanges[part] = [start, n-start];
          });
          uploadOrder(g, 'fixed', g.fixedData, n, gl.DYNAMIC_DRAW);
        });
        V.translucent = S.prims.filter(p => !p.furniture && !p.skip && !p.hidden && p.translucent && p.kind !== TEXT);
        V.pickDirty = true;
      }

      // Per-frame lists: furniture (camera-dependent panes and edges),
      // translucent primitives batched by kind, and the
      // labels that are visible for picking.
      function prepare(V) {
        const S = V.scene;
        const furniture = S.furniture.filter(p => furnitureVisible(V, p));
        const fill = {}; KINDS.forEach(k => { fill[k] = 0; });
        const push = p => { const g = S.kinds[p.kind]; g.frameData.set(g.elements.subarray(p.elementStart, p.elementStart+p.elementCount), fill[p.kind]); fill[p.kind] += p.elementCount; };
        V.furnitureRanges = [0, 1, 2].map(part => {
          const out = {};
          KINDS.forEach(k => {
            const start = fill[k];
            furniture.forEach(p => { if (p.kind === k && p.partition === part && !p.translucent) push(p); });
            out[k] = [start, fill[k]-start];
          });
          return out;
        });
        const translucent = V.translucent.concat(furniture.filter(p => p.translucent));
        const batches = sheetBatches(V, translucent), isolated = new Set(batches.flat());
        V.runs = [0, 1, 2].map(part => {
          const runs = [];
          DRAW_KINDS.forEach(kind => {
            const start = fill[kind];
            translucent.forEach(p => { if (p.partition === part && p.kind === kind && !isolated.has(p)) push(p); });
            if (fill[kind] > start) runs.push({kind, start, count: fill[kind]-start});
          });
          return runs;
        });
        V.sheetRuns = batches.map(batch => {
          const start = fill[FACE];
          batch.forEach(push);
          return {kind: FACE, start, count: fill[FACE]-start};
        });
        // Labels lie over all scene geometry, back to front by anchor depth.
        V.prims = S.prims;
        V.labels = S.labels.filter(p => !p.hidden && visiblePoint(V, p.points[0]))
          .map(p => [project(V, p.points[0])[2], p]).sort((a, b) => b[0]-a[0]).map(e => e[1]);
        const textStart = fill[TEXT];
        V.labels.forEach(push);
        V.textRange = [textStart, fill[TEXT]-textStart];
        KINDS.forEach(k => {
          const g = S.kinds[k];
          uploadOrder(g, 'frame', g.frameData, fill[k], gl.STREAM_DRAW);
        });
        if (S.dashed.length) dashPhases(V);
      }
      // Sheet passes of the translucent alpha_mode = "surface" faces of the
      // data partition. Sheets are placed first fit, largest first, into the
      // first pass whose sheets' screen boxes they do not overlap; a sheet
      // that finds no room once MAX_SHEET_PASSES passes exist is composited
      // face by face.
      function sheetBatches(V, translucent) {
        const sheets = new Map();
        translucent.forEach(p => {
          if (p.kind !== FACE || p.partition !== 1 || !(p.sheet > 0)) return;
          if (!sheets.has(p.sheet)) sheets.set(p.sheet, []);
          sheets.get(p.sheet).push(p);
        });
        if (sheets.size <= 1) return Array.from(sheets.values());
        const items = Array.from(sheets.values()).sort((a, b) => b.length-a.length).map(faces => {
          const box = [Infinity, Infinity, -Infinity, -Infinity];
          faces.forEach(p => p.points.forEach(v => {
            const q = project(V, v);
            box[0] = Math.min(box[0], q[0]); box[1] = Math.min(box[1], q[1]);
            box[2] = Math.max(box[2], q[0]); box[3] = Math.max(box[3], q[1]);
          }));
          return {faces, box};
        });
        const overlap = (a, b) => a[0] <= b[2]+1 && b[0] <= a[2]+1 && a[1] <= b[3]+1 && b[1] <= a[3]+1;
        const passes = [];
        items.forEach(item => {
          let pass = passes.find(q => q.boxes.every(b => !overlap(b, item.box)));
          if (!pass && passes.length < MAX_SHEET_PASSES) passes.push(pass = {boxes: [], faces: []});
          if (pass) { pass.boxes.push(item.box); pass.faces.push(...item.faces); }
        });
        return passes.map(q => q.faces);
      }
      // Dashes continue along a polyline in projected millimetres.
      function dashPhases(V) {
        const g = V.scene.kinds[STROKE], s = g.streams[1];
        V.scene.dashed.forEach(({p, segments, period}) => {
          let travel = 0;
          for (let j = 0; j < segments.length; j++) {
            const pa = project(V, p.points[j]), pb = project(V, p.points[j+1]);
            s.values.fill(period > 0 ? travel%period : 0, segments[j], segments[j]+4);
            travel += Math.hypot(pb[0]-pa[0], pb[1]-pa[1])/V.layout.ppm;
          }
        });
        gl.bindBuffer(gl.ARRAY_BUFFER, s.buffer); gl.bufferSubData(gl.ARRAY_BUFFER, 0, s.values);
      }
      function uniforms(prog, V) {
        const b = V.basis, L = V.layout, set3 = (n, v) => gl.uniform3fv(prog.uniform(n), v), set1 = (n, v) => gl.uniform1f(prog.uniform(n), v);
        gl.useProgram(prog);
        set3('uTarget', V.camera.target); set3('uScale', b.scale); set3('uRight', b.right); set3('uUp', b.up); set3('uForward', b.forward);
        set1('uDistance', b.distance); set1('uNear', b.near); set1('uFar', b.far); set1('uBase', b.base);
        set1('uPerspective', b.perspective ? 1 : 0); set1('uPpm', L.ppm); set1('uRatio', canvas.width/width);
        set1('uClipData', V.camera.clip_data ? 1 : 0);
        gl.uniformMatrix3fv(prog.uniform('uFrame'), false, V.frame);
        gl.uniform2f(prog.uniform('uSize'), width, height); gl.uniform2f(prog.uniform('uOrigin'), L.ox, L.oy);
        gl.uniform2f(prog.uniform('uInner'), L.iw, L.ih);
        const light = V.data.light;
        set1('uLight', light ? 1 : 0);
        if (light) {
          // Light vectors in the kernel's space: camera axes, aspect-scaled
          // panel axes, or positions relative to the target.
          const lights = arr(light.lights).slice(0, MAX_LIGHTS), n = MAX_LIGHTS;
          const kind = new Int32Array(n), vector = new Float32Array(3*n), colour = new Float32Array(3*n),
            ground = new Float32Array(3*n), falloff = new Float32Array(n);
          const cameraAxes = v => [0, 1, 2].map(i => b.orthoRight[i]*v[0]+b.orthoUp[i]*v[1]-b.forward[i]*v[2]);
          lights.forEach((l, i) => {
            let v = arr(l.vector);
            if (l.kind === 2) v = l.space === 'camera' ? cameraAxes(v) : v.map((x, k) => (x-V.camera.target[k])*b.scale[k]);
            else if (l.kind !== 3) v = norm(l.space === 'camera' ? cameraAxes(v) : v.map((x, k) => x*b.scale[k]));
            kind[i] = l.kind; vector.set(v, 3*i); colour.set(arr(l.colour), 3*i); ground.set(arr(l.ground), 3*i); falloff[i] = l.falloff;
          });
          gl.uniform1i(prog.uniform('uLightCount'), lights.length);
          gl.uniform1iv(prog.uniform('uLightKind'), kind); gl.uniform3fv(prog.uniform('uLightVector'), vector);
          gl.uniform3fv(prog.uniform('uLightColour'), colour); gl.uniform3fv(prog.uniform('uLightGround'), ground);
          gl.uniform1fv(prog.uniform('uLightFalloff'), falloff);
          set3('uAmbient', arr(light.ambient)); set3('uRay', b.ray); set1('uEncoded', light.encoded || 0); set1('uViewer', light.viewer || 0);
          gl.uniform4fv(prog.uniform('uTransfer'), arr(light.transfer)); set3('uToneShadow', arr(light.shadow)); set3('uToneHighlight', arr(light.highlight));
          set3('uFrameScale', b.scale); set3('uFrameRight', b.orthoRight); set3('uFrameUp', b.orthoUp); set3('uFrameToward', b.forward.map(x => -x));
        }
        const cue = V.data.depth_cue, depth = V.fogDepth || [0, 1];
        const fog = cue && cue.amount > 0 && cue.fog[3] > 0;
        gl.uniform4f(prog.uniform('uFog'), ...(fog ? cue.fog.slice(0, 3).map(toLinear) : [0, 0, 0]), fog ? cue.amount : 0);
        gl.uniform4f(prog.uniform('uFogDepth'), depth[0], depth[1], cue ? cue.near : 0, cue ? cue.far : 1);
        set1('uFogWidth', cue ? cue.linewidth : 0);
        gl.activeTexture(gl.TEXTURE0); gl.bindTexture(gl.TEXTURE_2D, V.scene.dashTexture);
        gl.uniform1i(prog.uniform('uDash'), 0);
        gl.activeTexture(gl.TEXTURE5); gl.bindTexture(gl.TEXTURE_2D_ARRAY, V.scene.textures);
        gl.uniform1i(prog.uniform('uTextures'), 5);
        gl.activeTexture(gl.TEXTURE6); gl.bindTexture(gl.TEXTURE_2D, V.scene.materialTexture);
        gl.uniform1i(prog.uniform('uMaterials'), 6);
        gl.activeTexture(gl.TEXTURE0);
      }
      // Nearest camera depth of the panel box and its depth extent.
      function boxDepth(V) {
        const b = V.basis, depths = arr(V.data.box_bounds || V.data.bounds).map(p => b.distance+dot(p.map((v, i) => (v-V.camera.target[i])*b.scale[i]), b.forward));
        const low = Math.min(...depths);
        return [low, Math.max(...depths)-low];
      }
      function shadeEyeDome(V) {
        const cue = V.data.depth_cue, L = V.layout;
        if (!cue || !(cue.edl > 0) || !gl.getExtension('EXT_color_buffer_float')) return;
        if (!eyeDome) eyeDome = new EyeDome(gl);
        if (!depthPrograms) { depthPrograms = {}; KINDS.forEach(k => { depthPrograms[k] = compile(gl, k, 'depth'); }); }
        eyeDome.resize(canvas.width, canvas.height); eyeDome.bind();
        gl.enable(gl.SCISSOR_TEST); gl.scissor(...rect([L.px, L.py, L.pw, L.ph]));
        gl.clearColor(0, 0, 0, 0); gl.clearDepth(1); gl.depthMask(true);
        gl.clear(gl.COLOR_BUFFER_BIT | gl.DEPTH_BUFFER_BIT);
        if (V.camera.clip) gl.scissor(...rect([L.ox, L.oy, L.iw, L.ih]));
        gl.disable(gl.BLEND); gl.enable(gl.DEPTH_TEST); gl.depthFunc(gl.LEQUAL);
        DRAW_KINDS.forEach(k => drawRange(V, k, 'fixed', V.scene.kinds[k].fixedRanges[1], depthPrograms));
        eyeDome.shade(cue.edl, V.basis.near, V.basis.far);
        gl.depthMask(true); gl.disable(gl.SCISSOR_TEST); gl.bindVertexArray(null);
      }
      function drawRange(V, kind, buffer, range, set, oitPass = 0) {
        if (!range || range[1] <= 0) return;
        uniforms(set[kind], V);
        gl.uniform1i(set[kind].uniform('uOitPass'), oitPass);
        const g = V.scene.kinds[kind];
        if (g.instanced) {
          gl.bindVertexArray(g.vao); gl.bindBuffer(gl.ARRAY_BUFFER, g[buffer]);
          bindAttributes(gl, g.vertices, range[0], 1);
          // Translucent quadrics accumulate their near and far sides.
          (kind === QUADRIC && oitPass > 0 ? [1, 2] : [0]).forEach(side => {
            gl.uniform1i(set[kind].uniform('uSide'), side);
            gl.drawArraysInstanced(gl.TRIANGLE_STRIP, 0, 4, range[1]);
          });
          return;
        }
        gl.bindVertexArray(g.vao); gl.bindBuffer(gl.ELEMENT_ARRAY_BUFFER, g[buffer]);
        gl.drawElements(gl.TRIANGLES, range[1], gl.UNSIGNED_INT, range[0]*4);
      }
      function rect(r) {
        const ratio = canvas.width/width;
        return r.map(v => Math.round(v*ratio));
      }
      function drawPanel(V, pick) {
        const set = pick ? pickPrograms : programs, L = V.layout;
        const oit = !pick && (V.runs.some(runs => runs.length) || V.sheetRuns.length > 0);
        let source = 0;
        if (oit) {
          if (!transparency) transparency = new Transparency(gl);
          transparency.resize(canvas.width, canvas.height); transparency.bind(source);
        }
        gl.enable(gl.SCISSOR_TEST);
        gl.scissor(...rect([L.px, L.py, L.pw, L.ph]));
        const bg = pick ? [0, 0, 0, 0] : V.data.background;
        gl.clearColor(...(oit ? bg.map((v, i) => i < 3 ? v*bg[3] : v) : bg)); gl.clearDepth(1); gl.depthMask(true);
        gl.clear(gl.COLOR_BUFFER_BIT | gl.DEPTH_BUFFER_BIT);
        if (V.camera.clip) gl.scissor(...rect([L.ox, L.oy, L.iw, L.ih]));
        else gl.disable(gl.SCISSOR_TEST);
        if (pick) gl.disable(gl.BLEND);
        else { gl.enable(gl.BLEND); gl.blendFuncSeparate(gl.SRC_ALPHA, gl.ONE_MINUS_SRC_ALPHA, gl.ONE, gl.ONE_MINUS_SRC_ALPHA); }
        gl.depthFunc(gl.LEQUAL);
        [0, 1, 2].forEach(part => {
          if (oit) {
            transparency.bind(source);
            gl.enable(gl.BLEND); gl.blendFuncSeparate(gl.SRC_ALPHA, gl.ONE_MINUS_SRC_ALPHA, gl.ONE, gl.ONE_MINUS_SRC_ALPHA);
          }
          if (part === 1) gl.enable(gl.DEPTH_TEST); else gl.disable(gl.DEPTH_TEST);
          gl.depthMask(part === 1);
          DRAW_KINDS.forEach(k => {
            drawRange(V, k, 'fixed', V.scene.kinds[k].fixedRanges[part], set);
            drawRange(V, k, 'frame', V.furnitureRanges[part][k], set);
          });
          gl.depthMask(pick && part === 1);
          const sheetRuns = part === 1 ? V.sheetRuns : [];
          const accumulate = pass => {
            gl.enable(gl.BLEND);
            if (pass === 1) gl.blendFunc(gl.ONE, gl.ONE);
            else gl.blendFunc(gl.ZERO, gl.ONE_MINUS_SRC_COLOR);
          };
          if (oit && (V.runs[part].length || sheetRuns.length)) {
            [1, 2].forEach(pass => {
              transparency.bind(pass+1, pass === 1 ? 0 : 1);
              accumulate(pass);
              V.runs[part].forEach(r => drawRange(V, r.kind, 'frame', [r.start, r.count], set, pass));
            });
            sheetRuns.forEach(r => {
              transparency.startSheet();
              gl.disable(gl.BLEND); gl.colorMask(false, false, false, false);
              gl.depthMask(true); gl.depthFunc(gl.LESS);
              drawRange(V, r.kind, 'frame', [r.start, r.count], set);
              gl.colorMask(true, true, true, true); gl.depthMask(false); gl.depthFunc(gl.EQUAL);
              [1, 2].forEach(pass => {
                transparency.bindSheet(pass);
                accumulate(pass);
                drawRange(V, r.kind, 'frame', [r.start, r.count], set, pass);
              });
              gl.depthFunc(gl.LEQUAL);
            });
            source = transparency.resolve(source);
          } else V.runs[part].concat(sheetRuns).forEach(r => drawRange(V, r.kind, 'frame', [r.start, r.count], set));
        });
        if (pick) { gl.disable(gl.DEPTH_TEST); drawRange(V, TEXT, 'frame', V.textRange, set); }
        gl.depthMask(true); gl.disable(gl.SCISSOR_TEST); gl.bindVertexArray(null);
        if (oit) {
          gl.enable(gl.SCISSOR_TEST); gl.scissor(...rect([L.px, L.py, L.pw, L.ph]));
          transparency.resolve(source, true);
          gl.depthMask(true); gl.disable(gl.SCISSOR_TEST); gl.bindVertexArray(null);
        }
      }

      function textFont(style, ppm) {
        const face = style.face, bold = face === 'bold' || face === 2 || face === 4, italic = face === 'italic' || face === 3 || face === 4;
        return (italic ? 'italic ' : '')+(bold ? 'bold ' : '')+Math.max(11, style.size*25.4/72.27*ppm)+'px '+(style.family || 'sans-serif');
      }
      function text(label, xy, style, angle, hjust, vjust, ppm, halo) {
        if (!label || !style.visible) return;
        ctx.save(); ctx.translate(xy[0], height-xy[1]); ctx.rotate(-angle*rad);
        ctx.font = textFont(style, ppm);
        ctx.fillStyle = css(style.colour); ctx.textAlign = 'left'; ctx.textBaseline = 'middle';
        const w = ctx.measureText(label).width, x = -hjust*w, y = (vjust-0.5)*style.size*25.4/72.27*ppm;
        if (halo) {
          // Halo radius as on the static page: clearance_halo_r_3d times the
          // height of a capital X (about 0.7 of the font size).
          ctx.strokeStyle = css(halo); ctx.lineJoin = 'round';
          ctx.lineWidth = 2*0.25*0.7*Math.max(11, style.size*25.4/72.27*ppm);
          ctx.strokeText(label, x, y);
        }
        ctx.fillText(label, x, y); ctx.restore();
      }
      // Places of the scene labels for the current camera, by the rule print
      // uses (clear_text_3d() in R/label-clearance.R): each label of a layer
      // drawn with clear = TRUE takes, of the place it was set and the eight
      // places around its anchor, the one needing the shortest slide outward
      // until it stands clear of the points and lines of the scene and of the
      // labels placed before it; a slide longer than the label's diagonal does
      // not count. A label with no such place keeps its place, on a halo of the
      // panel background when it lies over data, or is dropped under
      // check_overlap when it overlaps an earlier label. Faces, the strokes of
      // layers that draw faces and the frame's own strokes are not obstacles.
      // Positions are canvas pixels with y up, as project() returns them.
      // While the camera moves, a label keeps the place it had in the last
      // frame as long as that place stays free, so labels do not hop between
      // equally free sides from one frame to the next.
      function placeLabels(V) {
        const placed = new Map(), clear = new Set(arr(V.data.clear_layers || [])), overlap = new Set(arr(V.data.overlap_layers || []));
        if (!clear.size || !V.labels.length) return placed;
        const ppm = V.layout.ppm, frameLayer = 2147483647, faceLayers = new Set(), obstacles = [];
        (V.prims || []).forEach(p => { if (p.kind === FACE && !p.skip) faceLayers.add(p.layer); });
        (V.prims || []).forEach(p => {
          if (p.furniture || p.skip || p.hidden || p.layer === frameLayer) return;
          if (p.kind === MARKER || p.kind === DISC) {
            const fp = p.packet.footprints, i = p.packet.markers.footprint_id[p.row]-1, c = project(V, p.points[0]);
            const r = Math.max(fp.radius_x_mm[i], fp.radius_y_mm[i])*ppm;
            if (Number.isFinite(r)) obstacles.push([c[0]-r, c[1]-r, c[0]+r, c[1]+r]);
          } else if (p.kind === STROKE && !faceLayers.has(p.layer)) {
            const half = (p.table.width_mm[p.row] || p.material.width_mm || 0.5)/2*ppm, xy = p.points.map(q => project(V, q));
            // Boxes around pieces of at most 2 mm stay close to a slanted stroke.
            for (let k = 0; k+1 < xy.length; k++) {
              const a = xy[k], b = xy[k+1], pieces = Math.max(1, Math.ceil(Math.hypot(b[0]-a[0], b[1]-a[1])/(2*ppm)));
              for (let j = 0; j < pieces; j++) {
                const s = [a[0]+(b[0]-a[0])*j/pieces, a[1]+(b[1]-a[1])*j/pieces];
                const e = [a[0]+(b[0]-a[0])*(j+1)/pieces, a[1]+(b[1]-a[1])*(j+1)/pieces];
                obstacles.push([Math.min(s[0], e[0])-half, Math.min(s[1], e[1])-half, Math.max(s[0], e[0])+half, Math.max(s[1], e[1])+half]);
              }
            }
          }
        });
        const meets = (b, boxes) => boxes.some(o => o[0] < b[2] && o[2] > b[0] && o[1] < b[3] && o[3] > b[1]);
        // Slide a box of half size `half` from `centre` along `direction` until
        // it clears every box by `gap`; null when no slide in that direction can.
        const slide = (centre, half, direction, gap, boxes) => {
          const n = Math.hypot(direction[0], direction[1]);
          if (n < 1e-9) return centre;
          const d = [direction[0]/n, direction[1]/n];
          let at = centre;
          for (let step = 0; step <= boxes.length; step++) {
            const b = [at[0]-half[0]-gap, at[1]-half[1]-gap, at[0]+half[0]+gap, at[1]+half[1]+gap];
            let move = -1;
            boxes.forEach(o => {
              if (!(o[0] < b[2] && o[2] > b[0] && o[1] < b[3] && o[3] > b[1])) return;
              let t = Infinity;
              for (let a = 0; a < 2; a++) {
                if (d[a] > 1e-9) t = Math.min(t, (o[a+2]-b[a])/d[a]);
                else if (d[a] < -1e-9) t = Math.min(t, (o[a]-b[a+2])/d[a]);
              }
              move = Math.max(move, t);
            });
            if (move < 0) break;
            if (!Number.isFinite(move)) return null;
            at = [at[0]+d[0]*(move+1e-6), at[1]+d[1]*(move+1e-6)];
          }
          return at;
        };
        const occupied = [], previous = V.labelPlaces || new Map(), current = new Map();
        V.labelPlaces = current;
        V.labels.filter(p => clear.has(p.layer)).sort((a, b) => a.layer-b.layer || a.row-b.row).forEach(p => {
          const m = p.material, t = p.table, i = p.row, angle = t.angle[i]*rad;
          ctx.font = textFont({size: m.fontsize, family: m.family, face: m.fontface}, ppm);
          const w = ctx.measureText(m.label || '').width, h = Math.max(11, m.fontsize*25.4/72.27*ppm);
          const gap = 0.25*m.fontsize*25.4/72.27*ppm, anchor = project(V, p.points[0]);
          const co = Math.cos(angle), si = Math.sin(angle);
          const local = [(0.5-t.hjust[i])*w, (0.5-t.vjust[i])*h], offset = [co*local[0]-si*local[1], si*local[0]+co*local[1]];
          const size = [Math.abs(co)*w+Math.abs(si)*h, Math.abs(si)*w+Math.abs(co)*h], half = [size[0]/2, size[1]/2];
          const reach = Math.max(Math.abs(offset[0])-half[0], Math.abs(offset[1])-half[1], 0);
          const around = [];
          for (const sx of [-1, 0, 1]) for (const sy of [-1, 0, 1]) if (sx || sy) around.push([sx*(half[0]+reach), sy*(half[1]+reach)]);
          around.sort((a, b) => Math.hypot(a[0]-offset[0], a[1]-offset[1])-Math.hypot(b[0]-offset[0], b[1]-offset[1]));
          const places = [offset].concat(around);
          const diagonal = Math.hypot(size[0], size[1]), near = 3*diagonal+Math.hypot(offset[0], offset[1]);
          const blocking = obstacles.concat(occupied).filter(o =>
            o[2] > anchor[0]-near && o[0] < anchor[0]+near && o[3] > anchor[1]-near && o[1] < anchor[1]+near);
          const direction = Math.hypot(offset[0], offset[1]) > 1e-9 ? offset : [0, 1];
          let best = null, bestTravel = Infinity, firstTravel = 0, bestPlace = 0;
          const kept = previous.get(p);
          const order = kept !== undefined && kept > 0 && kept < places.length ? [0, kept].concat(places.map((_, k) => k).filter(k => k !== 0 && k !== kept)) : places.map((_, k) => k);
          for (const k of order) {
            const place = places[k], start = [anchor[0]+place[0], anchor[1]+place[1]];
            const end = slide(start, half, [place[0]+direction[0]*1e-9, place[1]+direction[1]*1e-9], gap, blocking);
            const travel = end ? Math.hypot(end[0]-start[0], end[1]-start[1]) : Infinity;
            if (k === 0) firstTravel = travel;
            if (travel < bestTravel) { bestTravel = travel; best = end; bestPlace = k; }
            if (k === 0 && travel === 0) break;
            if (k === kept && travel === 0) break;
          }
          const set = [anchor[0]+offset[0], anchor[1]+offset[1]];
          const box = c => [c[0]-half[0], c[1]-half[1], c[0]+half[0], c[1]+half[1]];
          let centre = set, halo = null;
          if (firstTravel > 0 && bestTravel <= diagonal) { centre = best; current.set(p, bestPlace); }
          else if (firstTravel > 0) {
            if (overlap.has(p.layer) && meets(box(set), occupied)) { placed.set(p, {drop: true}); return; }
            if (!m.halo_colour && meets([set[0]-half[0]-gap, set[1]-half[1]-gap, set[0]+half[0]+gap, set[1]+half[1]+gap], obstacles))
              halo = V.data.background;
          }
          const b = box(centre);
          occupied.push([b[0]-gap/2, b[1]-gap/2, b[2]+gap/2, b[3]+gap/2]);
          const move = [centre[0]-set[0], centre[1]-set[1]], back = [co*move[0]+si*move[1], -si*move[0]+co*move[1]];
          placed.set(p, {hjust: t.hjust[i]-back[0]/Math.max(w, 1e-6), vjust: t.vjust[i]-back[1]/Math.max(h, 1e-6), halo});
        });
        return placed;
      }
      function axes(V) {
        const L = V.layout, P = p => project(V, p), ppm = L.ppm;
        const pts = arr(V.data.bounds).map(P), centre = [0, 1].map(a => pts.reduce((s, p) => s+p[a], 0)/pts.length);
        const occupied = [];
        function line(a, b, s) {
          if (!s.visible) return;
          ctx.beginPath(); ctx.strokeStyle = css(s.colour); ctx.lineWidth = s.width*ppm;
          ctx.moveTo(a[0], height-a[1]); ctx.lineTo(b[0], height-b[1]); ctx.stroke();
        }
        function polyline(points, s) {
          if (!s.visible || points.length < 2) return;
          ctx.beginPath(); ctx.strokeStyle = css(s.colour); ctx.lineWidth = s.width*ppm;
          points.forEach((p, i) => i ? ctx.lineTo(p[0], height-p[1]) : ctx.moveTo(p[0], height-p[1])); ctx.stroke();
        }
        arr(V.data.axes).forEach(g => {
          if (!g.visible) return;
          const options = arr(g.candidates.options), choices = options.flatMap((c, i) => {
            const path = arr(c.path).map(P), a = path[0], b = path[path.length-1], d = sub(b, a), len = Math.hypot(d[0], d[1]);
            const depth = path.reduce((s, p) => s+p[2], 0)/path.length;
            if (len < 1e-7) {
              if (path.length <= 2) return [];
              const low = Math.min(...path.map(p => p[1])), xs = path.map(p => p[0]);
              const mid = [(Math.min(...xs)+Math.max(...xs))/2, low];
              return [{c, i, path, closed: true, n: [0, -1], a, b, mid, exterior: false, distance: centre[1]-low, depth}];
            }
            let n = [-d[1]/len, d[0]/len]; const mid = [(a[0]+b[0])/2, (a[1]+b[1])/2];
            if (dot(n, sub(mid, centre)) < 0) n = n.map(v => -v);
            const exterior = Math.max(...pts.map(p => dot(sub(p.slice(0, 2), a.slice(0, 2)), n))) <= 1e-6;
            return [{c, i, path, closed: false, n, a, b, mid, exterior, distance: dot(n, sub(mid, centre)), depth: (a[2]+b[2])/2}];
          });
          const auto = q => g.candidates.auto === 'lower' ? -q.mid[1] : q.distance;
          const score = q => g.position === 'top' ? q.mid[1] : g.position === 'bottom' ? -q.mid[1] : g.position === 'left' ? -q.mid[0] : g.position === 'right' ? q.mid[0] : auto(q);
          const rounded = (v, n) => Math.round(v*Math.pow(10, n))/Math.pow(10, n);
          choices.sort((a, b) => Number(b.exterior)-Number(a.exterior) || rounded(score(b)/ppm, 8)-rounded(score(a)/ppm, 8) || rounded(a.depth, 12)-rounded(b.depth, 12) || a.i-b.i);
          let q = choices[0];
          if (typeof g.position === 'number' || /^[1-4]$/.test(g.position)) q = choices.find(q => q.i === Number(g.position)-1);
          if (g.secondary && q) {
            const primary = q;
            q = choices.slice().sort((a, b) => Number(b.exterior)-Number(a.exterior) || Math.hypot(...sub(b.mid, primary.mid))-Math.hypot(...sub(a.mid, primary.mid)))[0];
          }
          if (!q) return;
          const straight = q.path.length === 2, values = arr(g.values), labelText = arr(g.labels), d = sub(q.b, q.a);
          const ticks = arr(q.c.ticks).map(P), before = arr(q.c.before).map(P), after = arr(q.c.after).map(P);
          // A curved axis turns its ticks with the local direction, away from the frame centre.
          const normalAt = i => {
            if (straight || !before[i]) return q.n;
            const t = sub(after[i], before[i]), len = Math.hypot(t[0], t[1]) || 1;
            let n = [-t[1]/len, t[0]/len];
            if (dot(n, sub(ticks[i].slice(0, 2), centre)) < 0) n = n.map(v => -v);
            return n;
          };
          const lo = (g.cap === 'lower' || g.cap === 'both') && values.length ? Math.min(...values) : 0;
          const hi = (g.cap === 'upper' || g.cap === 'both') && values.length ? Math.max(...values) : 1;
          if (straight) line(q.a.map((v, i) => v+d[i]*lo), q.a.map((v, i) => v+d[i]*hi), g.line);
          else polyline(q.path, g.line);
          const titleSize = arr(g.title_size).flat(), sizes = g.label_size || [];
          const sizeAt = i => Array.isArray(sizes[0]) ? sizes[i] : [sizes[i], sizes[i+values.length]];
          const tangent = straight ? norm(d.slice(0, 2)) : null;
          // Labels stand in dodge rows as deep as the deepest label along the normal.
          const depths = values.map((value, i) => { const size = sizeAt(i), n = normalAt(i); return Math.abs(n[0])*size[0]+Math.abs(n[1])*size[1]; });
          const step = (depths.length ? Math.max(...depths) : 0)+g.gap/2, band = depths.length ? g.dodge*step-g.gap/2 : 0;
          const candidates = values.map((value, i) => {
            const a = ticks[i], size = sizeAt(i), n = normalAt(i);
            const offset = g.tick_length+g.gap+depths[i]/2+(i%g.dodge)*step;
            const xy = a.slice(0, 2).map((v, j) => v+n[j]*offset*ppm);
            line(a, a.slice(0, 2).map((v, j) => v+n[j]*g.tick_length*ppm), g.ticks);
            const w = size[0]*ppm, h = size[1]*ppm;
            return {i, xy, box: [xy[0]-w/2, xy[1]-h/2, xy[0]+w/2, xy[1]+h/2], end: tangent ? dot(xy, tangent)+(Math.abs(tangent[0])*w+Math.abs(tangent[1])*h)/2 : i};
          });
          if (g.minor_ticks) arr(q.c.minor).map(P).forEach(a => line(a, a.slice(0, 2).map((v, j) => v+q.n[j]*g.tick_length/2*ppm), g.ticks));
          candidates.sort((a, b) => a.end-b.end || a.i-b.i).forEach(c => {
            const b = c.box, gap = (g.check_overlap ? 1 : 0.5)*ppm;
            if (b.some(v => !Number.isFinite(v))) return;
            if (g.thin && (b[0] < 0 || b[1] < 0 || b[2] > width || b[3] > height || occupied.some(a => a[0] < b[2]+gap && a[2] > b[0]-gap && a[1] < b[3]+gap && a[3] > b[1]-gap))) return;
            occupied.push(b); text(labelText[c.i], c.xy, g.text, g.angle, 0.5, 0.5, ppm);
          });
          const title = arr(g.title)[0];
          if (title) {
            const th = Array.isArray(titleSize[0]) ? titleSize[0][1] : titleSize[1];
            const offset = (g.tick_length+g.gap+(g.text.visible ? band : 0)+g.title_gap+th/2)*ppm;
            let anchor = q.mid, n = q.n, angle = 0;
            if (q.c.title_at) {
              anchor = P(q.c.title_at); n = norm(sub(anchor.slice(0, 2), centre));
            } else if (q.closed) {
              anchor = [q.mid[0], Math.min(q.mid[1], ...pts.map(p => p[1]))]; n = [0, -1];
            } else {
              if (!straight) {
                const offsets = q.path.map(p => dot(sub(p.slice(0, 2), q.a.slice(0, 2)), n)), side = Math.abs(Math.max(...offsets)) >= Math.abs(Math.min(...offsets)) ? 1 : -1;
                const bulge = Math.max(0, ...offsets.map(v => side*v)); n = n.map(v => side*v); anchor = q.mid.map((v, j) => v+n[j]*bulge);
              }
              angle = Math.atan2(d[1], d[0])/rad; if (angle > 90) angle -= 180; if (angle < -90) angle += 180;
            }
            text(title, anchor.slice(0, 2).map((v, j) => v+n[j]*offset), g.title_style, angle, 0.5, 0.5, ppm);
          }
        });
      }
      function sceneLabels(V) {
        const placed = placeLabels(V);
        V.labels.forEach(p => {
          const m = p.material, t = p.table, i = p.row, c = paintOf(p), at = placed.get(p) || {};
          if (at.drop) return;
          if (p.dimmed) c[3] *= data.selection.dim;
          text(m.label, project(V, p.points[0]), {visible: true, colour: c, size: m.fontsize, family: m.family, face: m.fontface}, t.angle[i],
            at.hjust ?? t.hjust[i], at.vjust ?? t.vjust[i], V.layout.ppm, m.halo_colour || at.halo);
        });
      }

      function cameraCode(camera, framing) {
        const n = x => Number(x.toFixed(6));
        const vector = v => 'c('+v.map(n).join(', ')+')';
        const shear = arr(camera.shear), oblique = camera.projection === 'oblique' ? ', oblique = c(angle = '+n(Math.atan2(shear[1], shear[0])/rad)+', ratio = '+n(Math.hypot(shear[0], shear[1]))+')' : '';
        const vertical = (camera.up || 3) !== 3 ? ', up = "'+'xyz'[camera.up-1]+'"' : '';
        return 'coord_3d(azimuth = '+n(camera.azimuth)+', elevation = '+n(camera.elevation)+',\n  roll = '+n(camera.roll)+', zoom = '+n(camera.zoom)+', projection = "'+camera.projection+'"'+oblique+vertical+',\n  frame = "'+framing.frame+'", aspect = '+vector(camera.aspect)+',\n  target = '+vector(camera.target)+', fov = '+n(camera.fov)+
          (camera.distance == null ? '' : ', distance = '+n(camera.distance))+
          (camera.near == null ? '' : ', near = '+n(camera.near))+(camera.far == null ? '' : ', far = '+n(camera.far))+')';
      }
      function publish() {
        const V = views[active], snapshot = clone(V.camera);
        el.ggplot3dCamera = snapshot;
        el.dispatchEvent(new CustomEvent('ggplot3d:camera', {detail: snapshot}));
        if (window.Shiny && el.id) window.Shiny.setInputValue(el.id+'_camera', snapshot, {priority: 'event'});
        code.value = cameraCode(V.camera, V.data.framing);
      }
      function draw() {
        frameRequest = null; if (!data) return;
        const F = frameLayout();
        gl.viewport(0, 0, canvas.width, canvas.height);
        gl.disable(gl.SCISSOR_TEST); gl.clearColor(0, 0, 0, 0); gl.clear(gl.COLOR_BUFFER_BIT);
        ctx.setTransform(labels.width/width, 0, 0, labels.height/height, 0, 0); ctx.clearRect(0, 0, width, height);
        views.forEach(V => {
          const vp = V.data.viewport, r = V.data.rect_mm, ppm = F.ppm;
          V.basis = cameraBasis(V.camera, vp, V.framing);
          V.frame = frameInverse(V.basis);
          V.fogDepth = boxDepth(V);
          updateGlyphs(gl, V);
          const px = F.x+r[0]*ppm, py = F.y+r[1]*ppm;
          V.layout = {ppm, px, py, pw: r[2]*ppm, ph: r[3]*ppm,
            ox: px+(r[2]-vp.outer_width_mm)*ppm/2+V.data.framing.origin[0]*ppm,
            oy: py+(r[3]-vp.outer_height_mm)*ppm/2+V.data.framing.origin[1]*ppm,
            iw: vp.width_mm*ppm, ih: vp.height_mm*ppm};
          prepare(V);
          drawPanel(V, false);
          shadeEyeDome(V);
          V.pickDirty = true;
          sceneLabels(V); axes(V);
        });
        publish(); el.dataset.rendered = 'true'; el.dataset.renderer = 'webgl2';
      }
      function schedule() { if (!frameRequest) frameRequest = requestAnimationFrame(draw); }

      // Picking renders the panel's ids offscreen and reads a small window
      // around the pointer, nearest hit first.
      function pickAt(x, y, radius) {
        const i = panelAt(x, y);
        if (i < 0 || !data) return null;
        const V = views[i], w = canvas.width, h = canvas.height, ratio = w/width;
        if (pickTarget.width !== w || pickTarget.height !== h) {
          gl.bindRenderbuffer(gl.RENDERBUFFER, pickTarget.colour); gl.renderbufferStorage(gl.RENDERBUFFER, gl.RGBA8, w, h);
          gl.bindRenderbuffer(gl.RENDERBUFFER, pickTarget.depth); gl.renderbufferStorage(gl.RENDERBUFFER, gl.DEPTH_COMPONENT24, w, h);
          gl.bindFramebuffer(gl.FRAMEBUFFER, pickTarget.framebuffer);
          gl.framebufferRenderbuffer(gl.FRAMEBUFFER, gl.COLOR_ATTACHMENT0, gl.RENDERBUFFER, pickTarget.colour);
          gl.framebufferRenderbuffer(gl.FRAMEBUFFER, gl.DEPTH_ATTACHMENT, gl.RENDERBUFFER, pickTarget.depth);
          pickTarget.width = w; pickTarget.height = h; pickTarget.panel = -1;
        }
        gl.bindFramebuffer(gl.FRAMEBUFFER, pickTarget.framebuffer);
        if (pickTarget.panel !== i || V.pickDirty) {
          gl.viewport(0, 0, w, h);
          drawPanel(V, true);
          pickTarget.panel = i; V.pickDirty = false;
        }
        const r = Math.round((radius == null ? 4 : radius)*ratio), cx = Math.round(x*ratio), cy = Math.round((height-y)*ratio);
        const x0 = Math.max(0, cx-r), y0 = Math.max(0, cy-r), x1 = Math.min(w-1, cx+r), y1 = Math.min(h-1, cy+r);
        let best = null;
        if (x1 >= x0 && y1 >= y0) {
          const pixels = new Uint8Array(4*(x1-x0+1)*(y1-y0+1));
          gl.readPixels(x0, y0, x1-x0+1, y1-y0+1, gl.RGBA, gl.UNSIGNED_BYTE, pixels);
          for (let yy = y0; yy <= y1; yy++) for (let xx = x0; xx <= x1; xx++) {
            const k = 4*((yy-y0)*(x1-x0+1)+(xx-x0)), id = pixels[k]+256*pixels[k+1]+65536*pixels[k+2]+16777216*pixels[k+3];
            const d = Math.hypot(xx-cx, yy-cy);
            if (id && d <= r && (!best || d < best.d)) best = {id, d};
          }
        }
        gl.bindFramebuffer(gl.FRAMEBUFFER, null);
        if (!best) return null;
        const p = V.scene.prims[best.id-1], id = p ? identity(V, p) : null;
        return p ? {panel: i+1, panel_id: V.data.id, primitive_id: p.primitiveId, layer: p.layer, row: p.source,
          key: id ? id.key : null, tooltip: id ? id.tooltip : null} : null;
      }
      function panelAt(x, y) {
        const yy = height-y;
        return views.findIndex(V => V.layout && x >= V.layout.px && x <= V.layout.px+V.layout.pw && yy >= V.layout.py && yy <= V.layout.py+V.layout.ph);
      }

      function setSelection(keys, notify) {
        selected = new Set(arr(keys).map(String));
        views.forEach(applyState); schedule();
        if (!notify) return;
        const value = Array.from(selected);
        el.dispatchEvent(new CustomEvent('ggplot3d:select', {detail: {keys: value}}));
        if (window.Shiny && el.id) window.Shiny.setInputValue(el.id+'_selected', value, {priority: 'event'});
        if (selectionHandle) {
          const linked = value.filter(k => views.some(V => V.crosstalkKeys.has(k)));
          if (linked.length) selectionHandle.set(linked); else selectionHandle.clear();
        }
      }
      function click(x, y, extend) {
        const mode = data.selection.mode;
        if (mode === 'none') return;
        const hit = pickAt(x, y);
        if (!hit || hit.key == null) { if (!extend && selected.size) setSelection([], true); return; }
        let keys;
        if (mode === 'multiple' && extend) {
          keys = new Set(selected);
          if (keys.has(hit.key)) keys.delete(hit.key); else keys.add(hit.key);
        } else keys = selected.size === 1 && selected.has(hit.key) ? [] : [hit.key];
        setSelection(Array.from(keys), true);
      }
      function hover(x, y) {
        pickRequest = null;
        const hit = data ? pickAt(x, y) : null, same = hit && hovered && hit.panel === hovered.panel && hit.primitive_id === hovered.primitive_id;
        if (!same) {
          hovered = hit;
          el.dispatchEvent(new CustomEvent('ggplot3d:hover', {detail: hit}));
        }
        canvas.classList.toggle('gg3d-pickable', !!(hit && (hit.key != null || hit.tooltip)));
        if (!hit || !hit.tooltip) { tip.hidden = true; return; }
        tip.textContent = hit.tooltip; tip.hidden = false;
        const w = tip.offsetWidth, h = tip.offsetHeight;
        tip.style.left = Math.max(0, Math.min(width-w, x+12))+'px';
        tip.style.top = Math.max(0, Math.min(height-h, y+12 + (y+12+h > height ? -h-24 : 0)))+'px';
      }

      function resize(w, h) {
        width = w; height = h; const ratio = window.devicePixelRatio || 1;
        [canvas, labels].forEach(c => { c.width = Math.round(w*ratio); c.height = Math.round(h*ratio); });
        schedule();
      }
      const observer = new ResizeObserver(entries => {
        const box = entries[0].contentRect;
        if (box.width > 0 && box.height > 0 && (Math.abs(box.width-width) > 0.5 || Math.abs(box.height-height) > 0.5)) resize(box.width, box.height);
      });
      observer.observe(el);

      // Orbit and zoom apply to the panel under the pointer, or to every
      // panel by the same amount when cameras are linked. A turn or reset,
      // from this viewer or one of its link group, stops path playback.
      function turnViews(change) {
        if (!data) return;
        stop();
        (data.link ? views : [views[active]]).forEach(V => {
          const c = V.camera;
          if (change.azimuth) c.azimuth += change.azimuth;
          if (change.elevation) c.elevation = Math.max(-90, Math.min(90, c.elevation+change.elevation));
          if (change.roll) c.roll += change.roll;
          if (change.zoom) c.zoom *= change.zoom;
        });
        schedule();
      }
      function resetViews() {
        if (!data) return;
        stop(); pathIndex = 0;
        views.forEach(V => { V.camera = clone(V.initial); V.framing = V.data.framing; });
        schedule();
      }
      const self = {turn: turnViews, reset: resetViews};
      function peers() { return group ? Array.from(linkGroups.get(group) || []) : [self]; }
      function move(change) { if (data) peers().forEach(v => v.turn(change)); }
      function joinLink(name) {
        if (group) linkGroups.get(group).delete(self);
        group = name || null;
        if (group) { if (!linkGroups.has(group)) linkGroups.set(group, new Set()); linkGroups.get(group).add(self); }
      }

      // Path playback sets every panel's camera to the sampled view of the
      // current frame, with the magnification of the path's framing.
      const pathOf = () => (data && views.length ? views[0].data.path : null);
      function pathFrame(k) {
        pathIndex = k;
        views.forEach(V => {
          const p = V.data.path; if (!p) return;
          const at = key => arr(p[key])[k];
          Object.assign(V.camera, {azimuth: at('azimuth'), elevation: at('elevation'), roll: at('roll'), zoom: at('zoom'),
            fov: at('fov'), projection: at('projection'), distance: at('distance') > 0 ? at('distance') : null,
            target: [at('target_x'), at('target_y'), at('target_z')], shear: [at('shear_x'), at('shear_y')]});
          V.framing = Object.assign({}, V.data.framing, {zoom_scale: p.zoom_scale});
        });
        schedule();
      }
      function stop() {
        if (playback) cancelAnimationFrame(playback.request);
        playback = null; play.textContent = 'Play';
      }
      function tick(now) {
        const P = pathOf(), n = arr(P.azimuth).length;
        let k = Math.floor((now-playback.start)/1000/P.step);
        if (P.loop) k %= n;
        else if (k >= n-1) { pathFrame(n-1); stop(); pathIndex = 0; return; }
        pathFrame(k); playback.request = requestAnimationFrame(tick);
      }
      function start() {
        const P = pathOf(); if (!P) return;
        stop(); playback = {start: performance.now()-pathIndex*P.step*1000};
        play.textContent = 'Pause'; playback.request = requestAnimationFrame(tick);
      }
      play.addEventListener('click', () => (playback ? stop() : start()));
      const local = e => { const box = canvas.getBoundingClientRect(); return [e.clientX-box.left, e.clientY-box.top]; };
      const pointers = new Map(); let pinch, press;
      canvas.addEventListener('pointerdown', e => {
        stop(); canvas.focus(); canvas.setPointerCapture(e.pointerId); pointers.set(e.pointerId, [e.clientX, e.clientY]);
        const xy = local(e), i = panelAt(...xy);
        if (i >= 0) active = i;
        press = pointers.size === 1 ? {xy, client: [e.clientX, e.clientY], extend: e.shiftKey || e.ctrlKey || e.metaKey} : null;
        const ps = Array.from(pointers.values()); pinch = ps.length === 2 ? Math.hypot(...sub(ps[0], ps[1])) : null;
      });
      canvas.addEventListener('pointermove', e => {
        if (!data) return;
        if (!pointers.has(e.pointerId)) {
          const xy = local(e);
          if (!pickRequest) pickRequest = requestAnimationFrame(() => hover(...xy));
          return;
        }
        tip.hidden = true;
        const old = pointers.get(e.pointerId); pointers.set(e.pointerId, [e.clientX, e.clientY]);
        if (pointers.size === 1) {
          if (press && Math.hypot(e.clientX-press.client[0], e.clientY-press.client[1]) > 3) press = null;
          if (!press) move({azimuth: -(e.clientX-old[0])*0.5, elevation: (e.clientY-old[1])*0.5});
        } else {
          press = null;
          const ps = Array.from(pointers.values()), d = Math.hypot(...sub(ps[0], ps[1]));
          if (pinch) move({zoom: d/pinch});
          pinch = d;
        }
      });
      function release(e) {
        if (press && e.type === 'pointerup' && pointers.size === 1) click(...press.xy, press.extend);
        pointers.delete(e.pointerId); pinch = null; press = null;
      }
      canvas.addEventListener('pointerup', release); canvas.addEventListener('pointercancel', release);
      canvas.addEventListener('pointerleave', () => { tip.hidden = true; });
      canvas.addEventListener('wheel', e => {
        if (!data) return; e.preventDefault();
        const i = panelAt(...local(e)); if (i >= 0) active = i;
        move({zoom: Math.exp(-Math.max(-100, Math.min(100, e.deltaY))*0.001)});
      }, {passive: false});
      canvas.addEventListener('keydown', e => {
        if (!data) return;
        const actions = {ArrowLeft: {azimuth: -5}, ArrowRight: {azimuth: 5}, ArrowUp: {elevation: 5}, ArrowDown: {elevation: -5},
          '+': {zoom: 1.1}, '=': {zoom: 1.1}, '-': {zoom: 1/1.1}};
        if (actions[e.key]) { e.preventDefault(); move(actions[e.key]); }
        if (e.key === 'Escape' && selected.size) { e.preventDefault(); setSelection([], true); }
      });
      reset.addEventListener('click', () => { if (data) peers().forEach(v => v.reset()); });
      report.addEventListener('click', () => { publish(); code.hidden = !code.hidden; if (!code.hidden) { code.focus(); code.select(); } });

      function connectCrosstalk(group) {
        if (selectionHandle) { selectionHandle.close(); filterHandle.close(); selectionHandle = filterHandle = null; }
        if (!group || !window.crosstalk) return;
        selectionHandle = new window.crosstalk.SelectionHandle(group);
        filterHandle = new window.crosstalk.FilterHandle(group);
        selectionHandle.on('change', e => { if (e.sender !== selectionHandle) setSelection(e.value || [], false); });
        filterHandle.on('change', e => { filter = e.value ? new Set(e.value.map(String)) : null; views.forEach(applyState); schedule(); });
        filter = filterHandle.filteredKeys ? new Set(filterHandle.filteredKeys.map(String)) : null;
        if (selectionHandle.value && selectionHandle.value.length) selected = new Set(selectionHandle.value.map(String));
      }

      resize(width, height);
      let renderToken = 0;
      return {
        renderValue: function (x) {
          const token = ++renderToken, pending = inflate(x);
          if (!pending) render(x);
          else pending.then(() => { if (token === renderToken) render(x); }, error => console.error('ggplot3d:', error));
        }, resize
      };

      function render(x) {
          if (x.schema_version !== 4) throw Error('Unsupported ggplot3d viewer schema');
          if (x.shade_glsl !== shadeGlsl || !programs[FACE]) {
            shadeGlsl = x.shade_glsl;
            SHADED.forEach(k => { programs[k] = compile(gl, k, false); pickPrograms[k] = compile(gl, k, true); });
            depthPrograms = null;
          }
          stop(); pathIndex = 0;
          views.forEach(V => V.scene.release());
          if (transparency) { transparency.release(); transparency = null; }
          if (eyeDome) { eyeDome.release(); eyeDome = null; }
          data = x; frame = x.frame; active = 0; selected = new Set(); filter = null; hovered = null;
          chrome.innerHTML = x.chrome || '';
          const svg = chrome.querySelector('svg');
          if (svg) { svg.setAttribute('width', '100%'); svg.setAttribute('height', '100%'); svg.setAttribute('preserveAspectRatio', 'xMidYMid meet'); }
          views = arr(x.panels).map(panel => {
            if (panel.scene.schema_version !== 4) throw Error('Unsupported ggplot3d scene schema');
            const scene = buildScene(gl, panel, () => schedule()), layers = new Map(), crosstalkKeys = new Set();
            arr(panel.layers).forEach(l => {
              const entry = new LayerRows(l);
              layers.set(l.layer, entry);
              if (entry.crosstalk) entry.keys.forEach(k => crosstalkKeys.add(String(k)));
            });
            const camera = clone(panel.camera);
            return {data: panel, scene, camera, initial: clone(camera), framing: panel.framing, layers, crosstalkKeys};
          });
          play.hidden = !pathOf();
          joinLink(x.link_group); el.dataset.link = group || '';
          connectCrosstalk(x.selection.group);
          views.forEach(applyState);
          el.ggplot3d = {
            getCamera: panel => clone(views[(panel || active+1)-1].camera),
            setCamera: (values, panel) => { (panel ? [views[panel-1]] : views).forEach(V => Object.assign(V.camera, values)); schedule(); },
            getProjectedBox: panel => { const V = views[(panel || 1)-1]; return arr(V.data.bounds).map(p => project(V, p)); },
            pick: (x, y, radius) => pickAt(x, y, radius),
            select: keys => setSelection(keys, true),
            getSelection: () => Array.from(selected),
            redraw: draw,
            turn: move, play: start, pause: stop, setPathFrame: pathFrame, playing: () => playback !== null,
            // Messages of view3dProxy(): camera, select, play, pause, frame.
            apply: message => {
              const a = message.args || {};
              if (message.method === 'camera') { stop(); el.ggplot3d.setCamera(a.values, a.panel); }
              else if (message.method === 'select') setSelection(arr(a.keys), true);
              else if (message.method === 'play') { if (pathOf() && !playback) start(); }
              else if (message.method === 'pause') stop();
              else if (message.method === 'frame') { stop(); if (pathOf()) pathFrame(Math.min(a.frame, arr(pathOf().azimuth).length-1)); }
            }
          };
          (el.ggplot3dPending || []).forEach(el.ggplot3d.apply);
          el.ggplot3dPending = [];
          draw();
      }
    }
  });
})();
