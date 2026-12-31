var p = program('attribute vec2 a; attribute float size; attribute vec3 c; varying vec3 v; void main(){ v = c; gl_PointSize = size; gl_Position = vec4(a, 0.0, 1.0); }',
  precision + 'varying vec3 v; void main(){ vec2 d = gl_PointCoord - 0.5; float r = dot(d, d); if (r > 0.25) discard; gl_FragColor = vec4(v * (1.0 - 2.0 * r), 0.7); }');
var positions = [], sizes = [], colors = [];
for (var i = 0; i < 14; i++) {
  positions.push(Math.cos(i * 0.9) * (0.1 + i * 0.05), Math.sin(i * 0.9) * (0.1 + i * 0.05));
  sizes.push(6 + i);
  colors.push(1, i / 14, 1 - i / 14);
}
attribute(p, 'a', positions, 2);
attribute(p, 'size', sizes, 1);
attribute(p, 'c', colors, 3);
gl.enable(gl.BLEND);
gl.blendFunc(gl.SRC_ALPHA, gl.ONE_MINUS_SRC_ALPHA);
clear(0, 0, 0.1);
gl.drawArrays(gl.POINTS, 0, 14);
