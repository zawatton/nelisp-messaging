var p = program('attribute vec2 a; attribute vec3 c; varying vec3 v; void main(){ v = c; gl_Position = vec4(a, 0.0, 1.0); }',
  precision + 'varying vec3 v; void main(){ gl_FragColor = vec4(v, 1.0); }');
attribute(p, 'a', [-0.8, -0.7, 0.8, -0.6, 0.0, 0.8], 2);
attribute(p, 'c', [1, 0, 0, 0, 1, 0, 0, 0, 1], 3);
clear(0.1, 0.1, 0.2);
gl.drawArrays(gl.TRIANGLES, 0, 3);
