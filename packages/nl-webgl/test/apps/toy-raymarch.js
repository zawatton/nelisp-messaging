var p = program('attribute vec2 a; varying vec2 uv; void main(){ uv = a; gl_Position = vec4(a, 0.0, 1.0); }',
  precision + 'varying vec2 uv;\n' +
  'float scene(vec3 q){ return min(length(q) - 0.8, q.y + 0.8); }\n' +
  'void main(){ vec3 ro = vec3(0.0, 0.0, 2.5); vec3 rd = normalize(vec3(uv, -1.5)); float t = 0.0;' +
  ' for (int i = 0; i < 32; i++) { float d = scene(ro + rd * t); if (d < 0.005) break; t += d; if (t > 8.0) break; }' +
  ' if (t > 8.0) { gl_FragColor = vec4(0.1, 0.2, 0.35, 1.0); return; }' +
  ' vec3 q = ro + rd * t; vec2 e = vec2(0.01, 0.0);' +
  ' vec3 n = normalize(vec3(scene(q + e.xyy) - scene(q - e.xyy), scene(q + e.yxy) - scene(q - e.yxy), scene(q + e.yyx) - scene(q - e.yyx)));' +
  ' float l = max(dot(n, normalize(vec3(0.6, 0.8, 0.4))), 0.0); gl_FragColor = vec4(vec3(0.15 + 0.8 * l), 1.0); }');
attribute(p, 'a', quad, 2);
gl.drawArrays(gl.TRIANGLES, 0, 6);
