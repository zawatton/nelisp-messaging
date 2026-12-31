var p = program('attribute vec3 a; attribute vec3 n; uniform mat4 m; varying vec3 v; void main(){ v = abs(n); gl_Position = m * vec4(a, 1.0); }',
  precision + 'varying vec3 v; uniform float dim; void main(){ gl_FragColor = vec4(v * dim, 1.0); }');
var floorProgram = program('attribute vec3 a; uniform mat4 m; void main(){ gl_Position = m * vec4(a, 1.0); }',
  precision + 'void main(){ gl_FragColor = vec4(0.5, 0.5, 0.6, 1.0); }');
var view = multiply(perspective(0.9, 1, 0.1, 30), multiply(translate(0, 0, -6), rotateX(0.55)));
var mesh = cube();
gl.enable(gl.DEPTH_TEST);
clear(0, 0, 0);
function floorQuad() {
  gl.useProgram(floorProgram);
  attribute(floorProgram, 'a', [-2.2, -1, -2.2, 2.2, -1, -2.2, 2.2, -1, 2.2, -2.2, -1, -2.2, 2.2, -1, 2.2, -2.2, -1, 2.2], 3);
  gl.uniformMatrix4fv(uniform(floorProgram, 'm'), false, view);
  gl.drawArrays(gl.TRIANGLES, 0, 6);
}
function box(model, dim) {
  gl.useProgram(p);
  attribute(p, 'a', mesh.positions, 3);
  attribute(p, 'n', mesh.normals, 3);
  buffer(new Uint16Array(mesh.indices), gl.ELEMENT_ARRAY_BUFFER);
  gl.uniformMatrix4fv(uniform(p, 'm'), false, multiply(view, model));
  gl.uniform1f(uniform(p, 'dim'), dim);
  gl.drawElements(gl.TRIANGLES, 36, gl.UNSIGNED_SHORT, 0);
}
gl.enable(gl.STENCIL_TEST);
gl.stencilFunc(gl.ALWAYS, 1, 255);
gl.stencilOp(gl.KEEP, gl.KEEP, gl.REPLACE);
gl.depthMask(false);
floorQuad();
gl.depthMask(true);
gl.stencilFunc(gl.EQUAL, 1, 255);
gl.stencilOp(gl.KEEP, gl.KEEP, gl.KEEP);
var model = multiply(translate(0, 0.3, 0), multiply(rotateY(0.6), scale(0.8, 0.8, 0.8)));
box(multiply(translate(0, -2, 0), multiply(scale(1, -1, 1), model)), 0.45);
gl.disable(gl.STENCIL_TEST);
box(model, 1);
