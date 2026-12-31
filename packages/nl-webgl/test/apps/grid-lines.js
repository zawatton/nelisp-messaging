if (!gl.getExtension('OES_standard_derivatives')) throw new Error('no derivatives');
var p = program('attribute vec3 a; uniform mat4 m; varying vec2 g; void main(){ g = a.xz * 3.0; gl_Position = m * vec4(a, 1.0); }',
  '#extension GL_OES_standard_derivatives : enable\n' + precision +
  'varying vec2 g; void main(){ vec2 d = abs(fract(g - 0.5) - 0.5) / fwidth(g); float line = 1.0 - min(min(d.x, d.y), 1.0); gl_FragColor = vec4(vec3(line), 1.0); }');
attribute(p, 'a', [-2, -1, -2, 2, -1, -2, 2, -1, 2, -2, -1, -2, 2, -1, 2, -2, -1, 2], 3);
gl.uniformMatrix4fv(uniform(p, 'm'), false, multiply(perspective(0.9, 1, 0.1, 30), multiply(translate(0, 0.2, -4), rotateX(0.5))));
clear(0, 0, 0);
gl.drawArrays(gl.TRIANGLES, 0, 6);
