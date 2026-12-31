// Capture positions and colours with transform feedback, then draw them.
var p = program('out vec4 place; out vec3 tint; void main(){ int i = gl_VertexID; float a = float(i) * 0.7854;\n' +
  '  place = vec4(cos(a) * 0.7, sin(a) * 0.7, 0.0, 1.0); tint = vec3(float(i) / 8.0, 1.0 - float(i) / 8.0, 0.5); }',
  'out vec4 color; void main(){ color = vec4(1.0); }', ['place', 'tint']);
var places = buffer(8 * 16, gl.ARRAY_BUFFER, gl.DYNAMIC_COPY), tints = buffer(8 * 12, gl.ARRAY_BUFFER, gl.DYNAMIC_COPY);
gl.bindBuffer(gl.ARRAY_BUFFER, null);
var tf = gl.createTransformFeedback();
gl.bindTransformFeedback(gl.TRANSFORM_FEEDBACK, tf);
gl.bindBufferBase(gl.TRANSFORM_FEEDBACK_BUFFER, 0, places);
gl.bindBufferBase(gl.TRANSFORM_FEEDBACK_BUFFER, 1, tints);
gl.enable(gl.RASTERIZER_DISCARD);
gl.beginTransformFeedback(gl.POINTS);
gl.drawArrays(gl.POINTS, 0, 8);
gl.endTransformFeedback();
gl.disable(gl.RASTERIZER_DISCARD);
gl.bindTransformFeedback(gl.TRANSFORM_FEEDBACK, null);
program('layout(location = 0) in vec4 a; layout(location = 1) in vec3 c; out vec3 v; void main(){ v = c; gl_Position = a; gl_PointSize = 9.0; }',
  'in vec3 v; out vec4 color; void main(){ color = vec4(v, 1.0); }');
gl.bindBuffer(gl.ARRAY_BUFFER, places);
gl.enableVertexAttribArray(0);
gl.vertexAttribPointer(0, 4, gl.FLOAT, false, 0, 0);
gl.bindBuffer(gl.ARRAY_BUFFER, tints);
gl.enableVertexAttribArray(1);
gl.vertexAttribPointer(1, 3, gl.FLOAT, false, 0, 0);
clear(0, 0, 0);
gl.drawArrays(gl.POINTS, 0, 8);
