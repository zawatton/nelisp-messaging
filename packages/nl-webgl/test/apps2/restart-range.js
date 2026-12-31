// Primitive restart, drawRangeElements, gl.getBufferSubData and copyBufferSubData.
var p = program('layout(location = 0) in vec2 a; void main(){ gl_Position = vec4(a, 0.0, 1.0); }', 'uniform vec3 c; out vec4 color; void main(){ color = vec4(c, 1.0); }');
attribute(0, [-0.9, -0.9, -0.3, -0.9, -0.9, -0.3, -0.3, -0.3, 0.3, 0.3, 0.9, 0.3, 0.3, 0.9, 0.9, 0.9], 2);
// Plain data cannot be copied into an index buffer; indices can.
var other = buffer(new Uint16Array(9), gl.COPY_READ_BUFFER);
var source = buffer(new Uint16Array([0, 1, 2, 3, 65535, 4, 5, 6, 7]), gl.ELEMENT_ARRAY_BUFFER);
gl.bindBuffer(gl.COPY_READ_BUFFER, other);
buffer(18, gl.ELEMENT_ARRAY_BUFFER);
gl.copyBufferSubData(gl.COPY_READ_BUFFER, gl.ELEMENT_ARRAY_BUFFER, 0, 0, 18);
var refused = gl.getError() === gl.INVALID_OPERATION;
gl.bindBuffer(gl.COPY_READ_BUFFER, source);
gl.copyBufferSubData(gl.COPY_READ_BUFFER, gl.ELEMENT_ARRAY_BUFFER, 0, 0, 18);
var back = new Uint16Array(9);
gl.getBufferSubData(gl.ELEMENT_ARRAY_BUFFER, 0, back);
clear(0, 0, 0);
gl.uniform3f(uniform(p, 'c'), back[5] / 8, back[4] === 65535 ? 0.8 : 0.1, refused ? 0.6 : 0.2);
gl.drawRangeElements(gl.TRIANGLE_STRIP, 0, 7, 9, gl.UNSIGNED_SHORT, 0);
