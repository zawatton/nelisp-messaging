var p = program('attribute vec2 a; uniform vec2 offset; void main(){ gl_Position = vec4(a * 0.55 + offset, 0.0, 1.0); }',
  precision + 'uniform vec4 color; void main(){ gl_FragColor = color; }');
attribute(p, 'a', quad, 2);
var offset = uniform(p, 'offset'), color = uniform(p, 'color');
clear(0.2, 0.2, 0.2);
gl.enable(gl.BLEND);
gl.blendFuncSeparate(gl.SRC_ALPHA, gl.ONE_MINUS_SRC_ALPHA, gl.ONE, gl.ZERO);
[[-0.3, -0.2, 1, 0, 0], [0.3, -0.2, 0, 1, 0], [0, 0.3, 0, 0, 1]].forEach(function (s) {
  gl.uniform2f(offset, s[0], s[1]);
  gl.uniform4f(color, s[2], s[3], s[4], 0.5);
  gl.drawArrays(gl.TRIANGLES, 0, 6);
});
