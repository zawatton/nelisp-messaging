// lib: gl-matrix/package/gl-matrix-min.js
var mat4 = glMatrix.mat4, mat3 = glMatrix.mat3, vec3 = glMatrix.vec3;
var p = program('attribute vec3 a; attribute vec3 n; uniform mat4 m; uniform mat3 nm; varying vec3 v; void main(){ float d = max(dot(normalize(nm * n), normalize(vec3(0.4, 0.7, 0.6))), 0.0); v = vec3(0.2) + d * vec3(0.2, 0.7, 0.9); gl_Position = m * vec4(a, 1.0); }',
  precision + 'varying vec3 v; void main(){ gl_FragColor = vec4(v, 1.0); }');
var mesh = cube();
attribute(p, 'a', mesh.positions, 3);
attribute(p, 'n', mesh.normals, 3);
buffer(new Uint16Array(mesh.indices), gl.ELEMENT_ARRAY_BUFFER);
var projection = mat4.create(), view = mat4.create(), model = mat4.create(), out = mat4.create(), normal = mat3.create();
mat4.perspective(projection, 0.8, 1, 0.1, 20);
mat4.lookAt(view, vec3.fromValues(2, 2.5, 4), [0, 0, 0], [0, 1, 0]);
mat4.rotate(model, model, 0.7, [0.3, 1, 0.2]);
mat4.multiply(out, projection, view);
mat4.multiply(out, out, model);
mat3.normalFromMat4(normal, model);
gl.uniformMatrix4fv(uniform(p, 'm'), false, out);
gl.uniformMatrix3fv(uniform(p, 'nm'), false, normal);
gl.enable(gl.DEPTH_TEST);
clear(0.1, 0.1, 0.1);
gl.drawElements(gl.TRIANGLES, 36, gl.UNSIGNED_SHORT, 0);
