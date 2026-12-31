var p = program('attribute vec3 a; attribute vec3 n; uniform mat4 m; varying vec3 v; void main(){ v = n; gl_Position = m * vec4(a, 1.0); }',
  precision + 'varying vec3 v; void main(){ gl_FragColor = vec4(v * 0.5 + 0.5, 1.0); }');
var mesh = cube();
attribute(p, 'a', mesh.positions, 3);
attribute(p, 'n', mesh.normals, 3);
buffer(new Uint16Array(mesh.indices), gl.ELEMENT_ARRAY_BUFFER);
var half = gl.drawingBufferWidth / 2;
gl.enable(gl.DEPTH_TEST);
gl.enable(gl.SCISSOR_TEST);
for (var i = 0; i < 4; i++) {
  var x = (i % 2) * half, y = Math.floor(i / 2) * half;
  gl.viewport(x, y, half, half);
  gl.scissor(x + 1, y + 1, half - 2, half - 2);
  clear(i / 4, 0.1, 0.3);
  gl.uniformMatrix4fv(uniform(p, 'm'), false, multiply(perspective(0.8, 1, 0.1, 20), multiply(translate(0, 0, -5), multiply(rotateX(0.3 * i), rotateY(0.5 + 0.4 * i)))));
  gl.drawElements(gl.TRIANGLES, 36, gl.UNSIGNED_SHORT, 0);
}
