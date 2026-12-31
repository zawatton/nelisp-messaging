var ext = gl.getExtension('ANGLE_instanced_arrays');
var p = program('attribute vec2 a; attribute vec2 offset; attribute vec3 c; varying vec3 v; void main(){ v = c; gl_Position = vec4(a * 0.11 + offset, 0.0, 1.0); }',
  precision + 'varying vec3 v; void main(){ gl_FragColor = vec4(v, 1.0); }');
attribute(p, 'a', quad, 2);
var offsets = [], colors = [];
for (var i = 0; i < 16; i++) {
  offsets.push((i % 4) * 0.45 - 0.68, Math.floor(i / 4) * 0.45 - 0.68);
  colors.push(i / 15, 1 - i / 15, (i % 4) / 3);
}
attribute(p, 'offset', offsets, 2);
ext.vertexAttribDivisorANGLE(gl.getAttribLocation(p, 'offset'), 1);
attribute(p, 'c', colors, 3);
ext.vertexAttribDivisorANGLE(gl.getAttribLocation(p, 'c'), 2);
clear(0, 0, 0);
ext.drawArraysInstancedANGLE(gl.TRIANGLES, 0, 6, 16);
