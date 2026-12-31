var p = program('attribute vec3 a; attribute vec3 n; uniform mat4 m; uniform mat4 r; uniform vec3 light; uniform vec3 color; varying vec3 v;' +
  'void main(){ vec3 nn = normalize(mat3(r[0].xyz, r[1].xyz, r[2].xyz) * n); v = color * (0.2 + max(dot(nn, normalize(light)), 0.0)); gl_Position = m * vec4(a, 1.0); }',
  precision + 'varying vec3 v; void main(){ gl_FragColor = vec4(v, 1.0); }');
var mesh = cube();
attribute(p, 'a', mesh.positions, 3);
attribute(p, 'n', mesh.normals, 3);
buffer(new Uint16Array(mesh.indices), gl.ELEMENT_ARRAY_BUFFER);
var rotation = multiply(rotateX(0.4), rotateY(0.7));
gl.uniformMatrix4fv(uniform(p, 'r'), false, rotation);
gl.uniformMatrix4fv(uniform(p, 'm'), false, multiply(perspective(0.8, 1, 0.1, 20), multiply(translate(0, 0, -4.6), rotation)));
gl.uniform3fv(uniform(p, 'light'), [0.3, 0.6, 1]);
gl.uniform3f(uniform(p, 'color'), 0.9, 0.5, 0.2);
gl.enable(gl.DEPTH_TEST);
clear(0, 0, 0);
gl.drawElements(gl.TRIANGLES, 36, gl.UNSIGNED_SHORT, 0);
