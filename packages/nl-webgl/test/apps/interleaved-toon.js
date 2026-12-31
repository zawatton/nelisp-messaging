var p = program('attribute vec2 a; attribute vec3 c; varying vec3 v; void main(){ v = c; gl_Position = vec4(a, 0.0, 1.0); }',
  precision + 'varying vec3 v; void main(){ gl_FragColor = vec4(floor(v * 4.0) / 3.0, 1.0); }');
var data = [0, 0, 1, 1, 1];
for (var i = 0; i <= 12; i++) {
  var f = i / 12 * 2 * Math.PI;
  data.push(Math.cos(f) * 0.9, Math.sin(f) * 0.9, 0.5 + 0.5 * Math.cos(f), 0.5 + 0.5 * Math.sin(f), 0.2);
}
buffer(new Float32Array(data));
var a = gl.getAttribLocation(p, 'a'), c = gl.getAttribLocation(p, 'c');
gl.enableVertexAttribArray(a);
gl.enableVertexAttribArray(c);
gl.vertexAttribPointer(a, 2, gl.FLOAT, false, 20, 0);
gl.vertexAttribPointer(c, 3, gl.FLOAT, false, 20, 8);
clear(0, 0, 0);
gl.drawArrays(gl.TRIANGLE_FAN, 0, 14);
