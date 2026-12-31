var p = program('attribute vec3 a; attribute vec3 c; uniform mat4 m; varying vec3 v; void main(){ v = c * 0.5 + 0.5; gl_Position = m * vec4(a, 1.0); }',
  precision + 'varying vec3 v; void main(){ gl_FragColor = vec4(v, 1.0); }');
var mesh = cube();
attribute(p, 'a', mesh.positions, 3);
attribute(p, 'c', mesh.normals, 3);
buffer(new Uint16Array(mesh.indices), gl.ELEMENT_ARRAY_BUFFER);
gl.enable(gl.DEPTH_TEST);
var at = uniform(p, 'm');
function frame(time) {
  var m = multiply(perspective(0.8, 1, 0.1, 20), multiply(translate(0, 0, -5), multiply(rotateX(time * 0.7), rotateY(time))));
  clear(0, 0, 0);
  gl.uniformMatrix4fv(at, false, new Float32Array(m));
  gl.drawElements(gl.TRIANGLES, mesh.indices.length, gl.UNSIGNED_SHORT, 0);
}
frame(0.2);
frame(0.9);
