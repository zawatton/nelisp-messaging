// Vertex arrays, instancing, integer attributes, gl_InstanceID.
var p = program('layout(location = 0) in vec2 a; layout(location = 1) in vec2 shift; layout(location = 2) in ivec3 tint;\n' +
  'flat out ivec3 c; void main(){ c = tint; gl_Position = vec4(a + shift + vec2(0.0, float(gl_InstanceID) * 0.1), 0.0, 1.0); }',
  'flat in ivec3 c; out vec4 color; void main(){ color = vec4(vec3(c) / 255.0, 1.0); }');
function make(points, shifts, tints, indices) {
  var vao = gl.createVertexArray();
  gl.bindVertexArray(vao);
  attribute(0, points, 2);
  attribute(1, shifts, 2);
  gl.vertexAttribDivisor(1, 1);
  buffer(new Int32Array(tints));
  gl.enableVertexAttribArray(2);
  gl.vertexAttribIPointer(2, 3, gl.INT, 0, 0);
  gl.vertexAttribDivisor(2, 1);
  if (indices) buffer(new Uint16Array(indices), gl.ELEMENT_ARRAY_BUFFER);
  gl.bindVertexArray(null);
  return vao;
}
var one = make([-0.2, -0.2, 0.2, -0.2, 0.2, 0.2, -0.2, 0.2], [-0.6, -0.2, 0, -0.2, 0.6, -0.2], [255, 80, 0, 0, 200, 90, 40, 60, 255], [0, 1, 2, 0, 2, 3]);
var two = make([-0.25, -0.2, 0.25, -0.2, 0, 0.2], [-0.4, 0.45, 0.4, 0.45], [230, 230, 0, 0, 230, 230]);
clear(0.1, 0.1, 0.1);
gl.bindVertexArray(one);
gl.drawElementsInstanced(gl.TRIANGLES, 6, gl.UNSIGNED_SHORT, 0, 3);
gl.bindVertexArray(two);
gl.drawArraysInstanced(gl.TRIANGLES, 0, 3, 2);
