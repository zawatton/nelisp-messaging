// Unsigned and signed integer textures.
var u = gl.createTexture();
gl.bindTexture(gl.TEXTURE_2D, u);
gl.texImage2D(gl.TEXTURE_2D, 0, gl.RGBA8UI, 2, 2, 0, gl.RGBA_INTEGER, gl.UNSIGNED_BYTE, new Uint8Array([1, 2, 3, 4, 200, 100, 50, 25, 9, 90, 190, 1, 255, 128, 64, 32]));
nearest(gl.TEXTURE_2D);
gl.activeTexture(gl.TEXTURE1);
var s = gl.createTexture();
gl.bindTexture(gl.TEXTURE_2D, s);
gl.texImage2D(gl.TEXTURE_2D, 0, gl.R32I, 2, 2, 0, gl.RED_INTEGER, gl.INT, new Int32Array([-100, 250000, 7, -1]));
nearest(gl.TEXTURE_2D);
var p = full('precision highp usampler2D; precision highp isampler2D; uniform usampler2D u; uniform isampler2D s;\n' +
  'void main(){ uvec4 a = texture(u, v); int b = texelFetch(s, ivec2(v * 1.99), 0).r;\n' +
  '  color = vec4(float(a.r + a.g) / 512.0, float(a.b) / 255.0, float((b >> 4) & 255) / 255.0, 1.0); }');
gl.uniform1i(uniform(p, 'u'), 0);
gl.uniform1i(uniform(p, 's'), 1);
paint();
