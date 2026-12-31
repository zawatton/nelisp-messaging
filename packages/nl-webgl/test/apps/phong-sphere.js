var p = program('attribute vec3 a; uniform mat4 m; varying vec3 n; varying vec3 w; void main(){ n = a; w = a; gl_Position = m * vec4(a, 1.0); }',
  precision + 'struct Light { vec3 position; vec3 color; }; uniform Light lights[2]; varying vec3 n; varying vec3 w;' +
  'void main(){ vec3 N = normalize(n); vec3 sum = vec3(0.08);' +
  ' for (int i = 0; i < 2; i++) { vec3 L = normalize(lights[i].position - w); float d = max(dot(N, L), 0.0);' +
  ' vec3 h = normalize(L + vec3(0.0, 0.0, 1.0)); sum += lights[i].color * (d * 0.7 + pow(max(dot(N, h), 0.0), 16.0) * 0.5); }' +
  ' gl_FragColor = vec4(sum, 1.0); }');
var positions = [], indices = [], rows = 12, cols = 18;
for (var i = 0; i <= rows; i++)
  for (var j = 0; j <= cols; j++) {
    var t = Math.PI * i / rows, f = 2 * Math.PI * j / cols;
    positions.push(Math.sin(t) * Math.cos(f), Math.cos(t), Math.sin(t) * Math.sin(f));
  }
for (i = 0; i < rows; i++)
  for (j = 0; j < cols; j++) {
    var k = i * (cols + 1) + j;
    indices.push(k, k + 1, k + cols + 1, k + 1, k + cols + 2, k + cols + 1);
  }
attribute(p, 'a', positions, 3);
buffer(new Uint16Array(indices), gl.ELEMENT_ARRAY_BUFFER);
gl.uniformMatrix4fv(uniform(p, 'm'), false, multiply(perspective(0.8, 1, 0.1, 20), translate(0, 0, -3)));
gl.uniform3f(uniform(p, 'lights[0].position'), 3, 2, 3);
gl.uniform3f(uniform(p, 'lights[0].color'), 0.9, 0.4, 0.3);
gl.uniform3f(uniform(p, 'lights[1].position'), -3, -1, 2);
gl.uniform3f(uniform(p, 'lights[1].color'), 0.2, 0.5, 0.8);
gl.enable(gl.DEPTH_TEST);
clear(0, 0, 0);
gl.drawElements(gl.TRIANGLES, indices.length, gl.UNSIGNED_SHORT, 0);
