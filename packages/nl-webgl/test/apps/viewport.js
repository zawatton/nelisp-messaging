// Triangles larger than the viewport end at it.
var p = program('attribute vec2 a; void main(){ gl_Position = vec4(a, 0.0, 1.0); }', precision + 'uniform vec3 c; void main(){ gl_FragColor = vec4(c, 1.0); }');
attribute(p, 'a', [-1, -1, 3, -1, -1, 3], 2);
clear(0.1, 0.1, 0.1);
gl.viewport(8, 8, 24, 24);
gl.uniform3f(uniform(p, 'c'), 1, 0.5, 0);
gl.drawArrays(gl.TRIANGLES, 0, 3);
gl.viewport(36, 20, 20, 36);
gl.uniform3f(uniform(p, 'c'), 0, 0.5, 1);
gl.drawArrays(gl.TRIANGLES, 0, 3);
