var ext = gl.getExtension('OES_vertex_array_object');
var ids = gl.getExtension('ANGLE_instanced_arrays');
var p = program('attribute vec2 a; attribute float shift; uniform float y; void main(){ gl_Position = vec4(a.x + shift, a.y + y, 0.0, 1.0); }',
  precision + 'uniform vec3 color; void main(){ gl_FragColor = vec4(color, 1.0); }');
function shape(points, indices, shifts) {
  var vao = ext.createVertexArrayOES();
  ext.bindVertexArrayOES(vao);
  attribute(p, 'a', points, 2);
  attribute(p, 'shift', shifts, 1);
  ids.vertexAttribDivisorANGLE(gl.getAttribLocation(p, 'shift'), 1);
  buffer(new Uint16Array(indices), gl.ELEMENT_ARRAY_BUFFER);
  ext.bindVertexArrayOES(null);
  return vao;
}
var square = shape([-0.15, -0.15, 0.15, -0.15, 0.15, 0.15, -0.15, 0.15], [0, 1, 2, 0, 2, 3], [-0.6, 0.0, 0.6]);
var wedge = shape([-0.2, -0.15, 0.2, -0.15, 0.0, 0.2], [0, 1, 2], [-0.4, 0.4]);
var y = uniform(p, 'y'), color = uniform(p, 'color');
clear(0.1, 0.1, 0.1);
ext.bindVertexArrayOES(square);
gl.uniform1f(y, 0.45);
gl.uniform3f(color, 1, 0.6, 0.1);
ids.drawElementsInstancedANGLE(gl.TRIANGLES, 6, gl.UNSIGNED_SHORT, 0, 3);
ext.bindVertexArrayOES(wedge);
gl.uniform1f(y, -0.35);
gl.uniform3f(color, 0.2, 0.7, 1);
ids.drawElementsInstancedANGLE(gl.TRIANGLES, 3, gl.UNSIGNED_SHORT, 0, 2);
ext.bindVertexArrayOES(null);
