// Helpers of the WebGL 2 programs.
var canvas = document.getElementById('c');
var gl = canvas.getContext('webgl2', { antialias: false, preserveDrawingBuffer: true });
var head = '#version 300 es\n';
var fhead = head + 'precision highp float; precision highp int;\n';
function shader(type, source) {
  var s = gl.createShader(type);
  gl.shaderSource(s, source);
  gl.compileShader(s);
  if (!gl.getShaderParameter(s, gl.COMPILE_STATUS)) throw new Error(gl.getShaderInfoLog(s));
  return s;
}
function program(vs, fs, varyings) {
  var p = gl.createProgram();
  gl.attachShader(p, shader(gl.VERTEX_SHADER, head + vs));
  gl.attachShader(p, shader(gl.FRAGMENT_SHADER, fhead + fs));
  if (varyings) gl.transformFeedbackVaryings(p, varyings, gl.SEPARATE_ATTRIBS);
  gl.linkProgram(p);
  if (!gl.getProgramParameter(p, gl.LINK_STATUS)) throw new Error(gl.getProgramInfoLog(p));
  gl.useProgram(p);
  return p;
}
function buffer(data, target, usage) {
  var b = gl.createBuffer();
  gl.bindBuffer(target || gl.ARRAY_BUFFER, b);
  gl.bufferData(target || gl.ARRAY_BUFFER, data, usage || gl.STATIC_DRAW);
  return b;
}
function attribute(location, data, size) {
  buffer(new Float32Array(data));
  gl.enableVertexAttribArray(location);
  gl.vertexAttribPointer(location, size, gl.FLOAT, false, 0, 0);
}
function uniform(p, name) { return gl.getUniformLocation(p, name); }
function clear(r, g, b) {
  gl.clearColor(r, g, b, 1);
  gl.clear(gl.COLOR_BUFFER_BIT | gl.DEPTH_BUFFER_BIT);
}
var quad = [-1, -1, 1, -1, -1, 1, -1, 1, 1, -1, 1, 1];
// A triangle that covers the canvas, made from gl_VertexID.
var cover = 'out vec2 v; void main(){ vec2 q = vec2(float((gl_VertexID << 1) & 2), float(gl_VertexID & 2)); v = q; gl_Position = vec4(q * 2.0 - 1.0, 0.0, 1.0); }';
function full(fs) {
  var p = program(cover, 'in vec2 v; out vec4 color;\n' + fs);
  return p;
}
function paint() { gl.drawArrays(gl.TRIANGLES, 0, 3); }
function square(n, c) { gl.viewport(n % 4 * canvas.width / 4, Math.floor(n / 4) * canvas.height / 4, canvas.width / 4, canvas.height / 4); }
function nearest(target) {
  gl.texParameteri(target, gl.TEXTURE_MIN_FILTER, gl.NEAREST);
  gl.texParameteri(target, gl.TEXTURE_MAG_FILTER, gl.NEAREST);
}
