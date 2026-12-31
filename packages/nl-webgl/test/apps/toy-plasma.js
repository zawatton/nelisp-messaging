var p = program('attribute vec2 a; void main(){ gl_Position = vec4(a, 0.0, 1.0); }',
  precision + 'uniform vec2 resolution; uniform float time; void main(){ vec2 uv = gl_FragCoord.xy / resolution;' +
  ' float v = sin(uv.x * 10.0 + time) + sin(uv.y * 7.0 - time) + sin((uv.x + uv.y) * 5.0) + sin(length(uv - 0.5) * 20.0);' +
  ' gl_FragColor = vec4(0.5 + 0.5 * cos(v + vec3(0.0, 2.0, 4.0)), 1.0); }');
attribute(p, 'a', quad, 2);
gl.uniform2f(uniform(p, 'resolution'), gl.drawingBufferWidth, gl.drawingBufferHeight);
gl.uniform1f(uniform(p, 'time'), 1.7);
gl.drawArrays(gl.TRIANGLES, 0, 6);
