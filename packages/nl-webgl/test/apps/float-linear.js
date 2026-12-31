if (!gl.getExtension('OES_texture_float')) throw new Error('no float textures');
var linear = gl.getExtension('OES_texture_float_linear');
var p = program('attribute vec2 a; varying vec2 v; void main(){ v = a * 0.7 + 0.5; gl_Position = vec4(a, 0.0, 1.0); }',
  precision + 'uniform sampler2D s; varying vec2 v; void main(){ vec4 d = texture2D(s, v); gl_FragColor = vec4(d.x / 4.0, d.y + 0.5, d.z * d.w, 1.0); }');
var data = new Float32Array(8 * 8 * 4);
for (var i = 0; i < 64; i++) data.set([((i * 7) % 16) / 4, ((i * 3) % 8) / 16 - 0.25, (i >> 3) / 7, 1.0], i * 4);
var t = gl.createTexture();
gl.bindTexture(gl.TEXTURE_2D, t);
gl.texImage2D(gl.TEXTURE_2D, 0, gl.RGBA, 8, 8, 0, gl.RGBA, gl.FLOAT, data);
gl.texParameteri(gl.TEXTURE_2D, gl.TEXTURE_MIN_FILTER, gl.LINEAR);
gl.texParameteri(gl.TEXTURE_2D, gl.TEXTURE_MAG_FILTER, linear ? gl.LINEAR : gl.NEAREST);
attribute(p, 'a', quad, 2);
gl.drawArrays(gl.TRIANGLES, 0, 6);
