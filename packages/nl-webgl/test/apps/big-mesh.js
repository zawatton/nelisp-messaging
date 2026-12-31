if (!gl.getExtension('OES_element_index_uint')) throw new Error('no uint indices');
var p = program('attribute vec2 a; varying float h; void main(){ h = 0.5 + 0.5 * sin(a.x * 9.0) * cos(a.y * 7.0); gl_Position = vec4(a * 0.9, 0.0, 1.0); }',
  precision + 'varying float h; void main(){ gl_FragColor = vec4(h, 0.3, 1.0 - h, 1.0); }');
var positions = [], indices = [], n = 20;
for (var i = 0; i <= n; i++)
  for (var j = 0; j <= n; j++) positions.push(j / n * 2 - 1, i / n * 2 - 1);
for (i = 0; i < n; i++)
  for (j = 0; j < n; j++) {
    var k = i * (n + 1) + j;
    indices.push(k, k + 1, k + n + 1, k + 1, k + n + 2, k + n + 1);
  }
attribute(p, 'a', positions, 2);
buffer(new Uint32Array(indices), gl.ELEMENT_ARRAY_BUFFER);
clear(0, 0, 0);
gl.drawElements(gl.TRIANGLES, indices.length, gl.UNSIGNED_INT, 0);
