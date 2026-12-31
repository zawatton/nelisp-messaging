var p = program('attribute vec2 a; varying vec2 c; void main(){ c = a * 1.4 - vec2(0.5, 0.0); gl_Position = vec4(a, 0.0, 1.0); }',
  precision + 'varying vec2 c; void main(){ vec2 z = vec2(0.0); float n = 0.0;' +
  ' for (int i = 0; i < 24; i++) { z = vec2(z.x * z.x - z.y * z.y, 2.0 * z.x * z.y) + c; if (dot(z, z) > 4.0) break; n += 1.0; }' +
  ' float f = n / 24.0; gl_FragColor = vec4(f, f * f, fract(f * 4.0), 1.0); }');
attribute(p, 'a', quad, 2);
gl.drawArrays(gl.TRIANGLES, 0, 6);
