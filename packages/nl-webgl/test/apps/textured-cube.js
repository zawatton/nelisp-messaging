var p = program('attribute vec3 a; attribute vec2 t; uniform mat4 m; varying vec2 v; void main(){ v = t; gl_Position = m * vec4(a, 1.0); }',
  precision + 'varying vec2 v; uniform sampler2D s; void main(){ gl_FragColor = texture2D(s, v); }');
var mesh = cube();
attribute(p, 'a', mesh.positions, 3);
attribute(p, 't', mesh.uvs, 2);
buffer(new Uint16Array(mesh.indices), gl.ELEMENT_ARRAY_BUFFER);
texture(32, checker(32, [230, 180, 40], [40, 60, 160]), gl.LINEAR);
gl.uniform1i(uniform(p, 's'), 0);
gl.enable(gl.DEPTH_TEST);
gl.enable(gl.CULL_FACE);
clear(0.2, 0.3, 0.3);
gl.uniformMatrix4fv(uniform(p, 'm'), false, multiply(perspective(0.8, 1, 0.1, 20), multiply(translate(0, 0, -4.6), multiply(rotateX(0.5), rotateY(0.6)))));
gl.drawElements(gl.TRIANGLES, 36, gl.UNSIGNED_SHORT, 0);
