// Sized formats, immutable storage, sampler objects, textureSize and texelFetch, mip levels.
var bytes = new Uint8Array([200, 40, 10, 255, 10, 180, 60, 128, 30, 60, 220, 255, 250, 250, 40, 64]);
function make(format, levels, fmt, type, data) {
  var t = gl.createTexture();
  gl.bindTexture(gl.TEXTURE_2D, t);
  gl.texStorage2D(gl.TEXTURE_2D, levels, format, 2, 2);
  gl.texSubImage2D(gl.TEXTURE_2D, 0, 0, 0, 2, 2, fmt, type, data);
  nearest(gl.TEXTURE_2D);
  return t;
}
var floats = new Float32Array([0.1, 0.5, 0.9, 1.0, 2.0, 0.25, 0.0, 0.5, 0.7, 0.7, 0.1, 1.0, 0.3, 0.0, 0.6, 1.0]);
var list = [
  make(gl.RGBA8, 1, gl.RGBA, gl.UNSIGNED_BYTE, bytes),
  make(gl.R8, 1, gl.RED, gl.UNSIGNED_BYTE, new Uint8Array([60, 120, 0, 0, 180, 240, 0, 0])),
  make(gl.RG8, 1, gl.RG, gl.UNSIGNED_BYTE, new Uint8Array([60, 200, 120, 90, 180, 30, 240, 160])),
  make(gl.RGB565, 1, gl.RGB, gl.UNSIGNED_SHORT_5_6_5, new Uint16Array([0xf800, 0x07e0, 0x001f, 0x8410])),
  make(gl.SRGB8_ALPHA8, 1, gl.RGBA, gl.UNSIGNED_BYTE, bytes),
  make(gl.RGBA16F, 1, gl.RGBA, gl.FLOAT, floats),
  make(gl.RGBA32F, 1, gl.RGBA, gl.FLOAT, floats),
  make(gl.R32F, 1, gl.RED, gl.FLOAT, new Float32Array([0.2, 0.4, 0.6, 0.8]))];
var p = full('uniform sampler2D s; void main(){ vec4 c = texture(s, v); ivec2 n = textureSize(s, 0);\n' +
  '  vec4 t = texelFetch(s, ivec2(1, 0), 0); color = vec4(v.y < 0.5 ? c.rgb : t.rgb + float(n.x - 2), 1.0); }');
clear(0, 0, 0);
list.forEach(function (t, i) { gl.bindTexture(gl.TEXTURE_2D, t); square(i); paint(); });
// Mip levels chosen by textureLod, and a sampler object over the texture's own parameters.
var m = make(gl.RGBA8, 2, gl.RGBA, gl.UNSIGNED_BYTE, bytes);
gl.texSubImage2D(gl.TEXTURE_2D, 1, 0, 0, 1, 1, gl.RGBA, gl.UNSIGNED_BYTE, new Uint8Array([255, 0, 255, 255]));
var q = full('uniform sampler2D s; uniform float lod; void main(){ color = textureLod(s, v * 2.0, lod); }');
var sampler = gl.createSampler();
gl.samplerParameteri(sampler, gl.TEXTURE_MIN_FILTER, gl.NEAREST_MIPMAP_NEAREST);
gl.samplerParameteri(sampler, gl.TEXTURE_MAG_FILTER, gl.NEAREST);
gl.samplerParameteri(sampler, gl.TEXTURE_WRAP_S, gl.MIRRORED_REPEAT);
gl.samplerParameteri(sampler, gl.TEXTURE_WRAP_T, gl.CLAMP_TO_EDGE);
gl.bindSampler(0, sampler);
[0, 1].forEach(function (lod, i) { gl.uniform1f(uniform(q, 'lod'), lod); square(8 + i); paint(); });
gl.bindSampler(0, null);
square(10); gl.uniform1f(uniform(q, 'lod'), 0); paint();
