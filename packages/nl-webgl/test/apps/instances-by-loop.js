var p = program('attribute vec2 a; uniform vec2 offset; uniform float angle; void main(){ float c = cos(angle), s = sin(angle);' +
  ' gl_Position = vec4(mat2(c, s, -s, c) * a * 0.09 + offset, 0.0, 1.0); }',
  precision + 'uniform vec3 color; void main(){ gl_FragColor = vec4(color, 1.0); }');
attribute(p, 'a', quad, 2);
var offset = uniform(p, 'offset'), angle = uniform(p, 'angle'), color = uniform(p, 'color');
clear(0, 0, 0);
for (var y = 0; y < 5; y++)
  for (var x = 0; x < 5; x++) {
    gl.uniform2f(offset, -0.72 + x * 0.36, -0.72 + y * 0.36);
    gl.uniform1f(angle, (x + y * 5) * 0.21);
    gl.uniform3fv(color, new Float32Array([x / 4, y / 4, 0.6]));
    gl.drawArrays(gl.TRIANGLES, 0, 6);
  }
