// Helpers the programs share, in the manner of tutorial code.
var canvas = document.getElementById('c');
var gl = canvas.getContext('webgl', { antialias: false, stencil: true, preserveDrawingBuffer: true });
function shader(type, source) {
  var s = gl.createShader(type);
  gl.shaderSource(s, source);
  gl.compileShader(s);
  if (!gl.getShaderParameter(s, gl.COMPILE_STATUS)) throw new Error(gl.getShaderInfoLog(s));
  return s;
}
function program(vs, fs) {
  var p = gl.createProgram();
  gl.attachShader(p, shader(gl.VERTEX_SHADER, vs));
  gl.attachShader(p, shader(gl.FRAGMENT_SHADER, fs));
  gl.linkProgram(p);
  if (!gl.getProgramParameter(p, gl.LINK_STATUS)) throw new Error(gl.getProgramInfoLog(p));
  gl.useProgram(p);
  return p;
}
function buffer(data, target) {
  var b = gl.createBuffer();
  gl.bindBuffer(target || gl.ARRAY_BUFFER, b);
  gl.bufferData(target || gl.ARRAY_BUFFER, data, gl.STATIC_DRAW);
  return b;
}
function attribute(p, name, data, size) {
  buffer(new Float32Array(data));
  var at = gl.getAttribLocation(p, name);
  gl.enableVertexAttribArray(at);
  gl.vertexAttribPointer(at, size, gl.FLOAT, false, 0, 0);
}
function uniform(p, name) { return gl.getUniformLocation(p, name); }
function identity() { return [1, 0, 0, 0, 0, 1, 0, 0, 0, 0, 1, 0, 0, 0, 0, 1]; }
function multiply(a, b) {
  var r = [];
  for (var c = 0; c < 4; c++)
    for (var w = 0; w < 4; w++) {
      var s = 0;
      for (var k = 0; k < 4; k++) s += a[k * 4 + w] * b[c * 4 + k];
      r.push(s);
    }
  return r;
}
function translate(x, y, z) { var m = identity(); m[12] = x; m[13] = y; m[14] = z; return m; }
function scale(x, y, z) { var m = identity(); m[0] = x; m[5] = y; m[10] = z; return m; }
function rotateX(a) { var m = identity(), c = Math.cos(a), s = Math.sin(a); m[5] = c; m[6] = s; m[9] = -s; m[10] = c; return m; }
function rotateY(a) { var m = identity(), c = Math.cos(a), s = Math.sin(a); m[0] = c; m[2] = -s; m[8] = s; m[10] = c; return m; }
function perspective(fovy, aspect, near, far) {
  var f = 1 / Math.tan(fovy / 2), d = 1 / (near - far);
  return [f / aspect, 0, 0, 0, 0, f, 0, 0, 0, 0, (far + near) * d, -1, 0, 0, 2 * far * near * d, 0];
}
// A cube: positions, normals, texture coordinates and indices.
function cube() {
  var faces = [[0, 1, 2, 1], [0, 1, 2, -1], [1, 2, 0, 1], [1, 2, 0, -1], [2, 0, 1, 1], [2, 0, 1, -1]];
  var positions = [], normals = [], uvs = [], indices = [];
  faces.forEach(function (f, n) {
    var sign = f[3];
    [[-1, -1], [1, -1], [1, 1], [-1, 1]].forEach(function (c) {
      var v = [0, 0, 0], u = [0, 0, 0];
      v[f[2]] = sign; u[f[2]] = sign;
      v[f[0]] = sign * c[0]; v[f[1]] = c[1];
      positions.push(v[0], v[1], v[2]);
      normals.push(u[0], u[1], u[2]);
      uvs.push((c[0] + 1) / 2, (c[1] + 1) / 2);
    });
    var b = 4 * n;
    indices.push(b, b + 1, b + 2, b, b + 2, b + 3);
  });
  return { positions: positions, normals: normals, uvs: uvs, indices: indices };
}
function checker(size, a, b) {
  var t = new Uint8Array(size * size * 4);
  for (var y = 0; y < size; y++)
    for (var x = 0; x < size; x++) {
      var c = ((x >> 2) + (y >> 2)) % 2 ? a : b;
      t.set([c[0], c[1], c[2], 255], 4 * (y * size + x));
    }
  return t;
}
function texture(size, pixels, filter) {
  var t = gl.createTexture();
  gl.bindTexture(gl.TEXTURE_2D, t);
  gl.texImage2D(gl.TEXTURE_2D, 0, gl.RGBA, size, size, 0, gl.RGBA, gl.UNSIGNED_BYTE, pixels);
  gl.texParameteri(gl.TEXTURE_2D, gl.TEXTURE_MIN_FILTER, filter);
  gl.texParameteri(gl.TEXTURE_2D, gl.TEXTURE_MAG_FILTER, filter);
  return t;
}
function clear(r, g, b) {
  gl.clearColor(r, g, b, 1);
  gl.clear(gl.COLOR_BUFFER_BIT | gl.DEPTH_BUFFER_BIT | gl.STENCIL_BUFFER_BIT);
}
var quad = [-1, -1, 1, -1, -1, 1, -1, 1, 1, -1, 1, 1];
var precision = 'precision mediump float;\n';

// Show a texture on the canvas, four texels wide at each edge.
function show() {
  var p = program('attribute vec2 a; varying vec2 v; void main(){ v = a * 0.5 + 0.5; gl_Position = vec4(a, 0.0, 1.0); }',
    precision + 'uniform sampler2D s; varying vec2 v; void main(){ vec4 c = texture2D(s, v); gl_FragColor = vec4(mix(vec3(0.0, 0.3, 0.6), c.rgb, c.a), 1.0); }');
  attribute(p, 'a', quad, 2);
  gl.drawArrays(gl.TRIANGLES, 0, 6);
}
function emptyTexture() {
  var t = gl.createTexture();
  gl.bindTexture(gl.TEXTURE_2D, t);
  gl.texParameteri(gl.TEXTURE_2D, gl.TEXTURE_MIN_FILTER, gl.NEAREST);
  gl.texParameteri(gl.TEXTURE_2D, gl.TEXTURE_MAG_FILTER, gl.NEAREST);
  gl.texParameteri(gl.TEXTURE_2D, gl.TEXTURE_WRAP_S, gl.CLAMP_TO_EDGE);
  gl.texParameteri(gl.TEXTURE_2D, gl.TEXTURE_WRAP_T, gl.CLAMP_TO_EDGE);
  return t;
}
function upload(source) { gl.texImage2D(gl.TEXTURE_2D, 0, gl.RGBA, gl.RGBA, gl.UNSIGNED_BYTE, source); }
