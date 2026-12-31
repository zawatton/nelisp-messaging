// Integers, bit operations, switch, arrays, flat varyings, non-square matrices.
var p = program('layout(location = 2) in vec2 a; flat out uint bits; flat out int k; out mat2x3 m;\n' +
  'void main(){ int i = gl_VertexID; bits = (uint(i) * 37u) ^ (1u << uint(i % 7)); k = i * 5 - 7;\n' +
  '  m = mat2x3(a.x, a.y, 0.5, a.y, a.x, 0.25); gl_Position = vec4(a, 0.0, 1.0); }',
  'flat in uint bits; flat in int k; in mat2x3 m; uniform uvec2 u; uniform mat3x2 t; out vec4 color;\n' +
  'float total(float[3] w){ float s = 0.0; for (int i = 0; i < w.length(); i++) s += w[i]; return s; }\n' +
  'void main(){ float w[3] = float[3](0.1, 0.2, 0.3); float c = 0.0;\n' +
  '  switch (k & 3) { case 0: c = 0.2; break; case 1: c = 0.4; case 2: c += 0.3; break; default: c = 0.9; }\n' +
  '  float whole; float part = modf(c * 7.0, whole); c = part * 0.5 + whole * 0.05;\n' +
  '  uint x = (bits >> 2) % 251u + u.x / u.y; vec3 r = (m * (t * m[0])) * 0.5 + 0.5;\n' +
  '  color = vec4(float(x & 255u) / 255.0, c + total(w) * 0.1, r.x, 1.0); }');
attribute(2, [-0.9, -0.9, 0.9, -0.8, -0.8, 0.9, -0.6, 0.9, 0.9, -0.6, 0.9, 0.9], 2);
gl.uniform2ui(uniform(p, 'u'), 100, 3);
gl.uniformMatrix3x2fv(uniform(p, 't'), false, [0.5, 0.1, 0.2, 0.6, 0.3, 0.4]);
clear(0, 0, 0);
gl.drawArrays(gl.TRIANGLES, 0, 6);
