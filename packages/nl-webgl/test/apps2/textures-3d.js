// 3D textures and array textures, their mipmaps, unpack parameters.
function slice(r, g, b) { var a = []; for (var i = 0; i < 16; i++) a.push(i % 3 ? r : 255 - r, g, i % 5 ? b : 90, 255); return a; }
var data = new Uint8Array([].concat(slice(200, 30, 40), slice(20, 180, 60), slice(40, 50, 220), slice(240, 240, 80)));
var t3 = gl.createTexture();
gl.bindTexture(gl.TEXTURE_3D, t3);
gl.texImage3D(gl.TEXTURE_3D, 0, gl.RGBA8, 4, 4, 4, 0, gl.RGBA, gl.UNSIGNED_BYTE, data);
gl.texParameteri(gl.TEXTURE_3D, gl.TEXTURE_MIN_FILTER, gl.LINEAR);
gl.texParameteri(gl.TEXTURE_3D, gl.TEXTURE_MAG_FILTER, gl.LINEAR);
gl.texParameteri(gl.TEXTURE_3D, gl.TEXTURE_WRAP_R, gl.CLAMP_TO_EDGE);
gl.activeTexture(gl.TEXTURE1);
var ta = gl.createTexture();
gl.bindTexture(gl.TEXTURE_2D_ARRAY, ta);
gl.texStorage3D(gl.TEXTURE_2D_ARRAY, 3, gl.RGBA8, 4, 4, 4);
gl.texSubImage3D(gl.TEXTURE_2D_ARRAY, 0, 0, 0, 0, 4, 4, 4, gl.RGBA, gl.UNSIGNED_BYTE, data);
gl.generateMipmap(gl.TEXTURE_2D_ARRAY);
gl.texParameteri(gl.TEXTURE_2D_ARRAY, gl.TEXTURE_MIN_FILTER, gl.NEAREST_MIPMAP_NEAREST);
gl.texParameteri(gl.TEXTURE_2D_ARRAY, gl.TEXTURE_MAG_FILTER, gl.NEAREST);
var p = full('precision highp sampler3D; precision highp sampler2DArray; uniform sampler3D d; uniform sampler2DArray a; uniform float z; uniform int mode;\n' +
  'void main(){ if (mode == 0) color = texture(d, vec3(v, z)); else if (mode == 1) color = texture(a, vec3(v, z * 4.0));\n' +
  '  else if (mode == 2) color = textureLod(a, vec3(v, 1.0), 2.0); else color = texelFetch(d, ivec3(v * 3.9, 2), 0); }');
gl.uniform1i(uniform(p, 'd'), 0);
gl.uniform1i(uniform(p, 'a'), 1);
[[0, 0.125], [0, 0.5], [0, 0.9], [1, 0.2], [1, 0.6], [1, 0.8], [2, 0], [3, 0]].forEach(function (c, i) {
  gl.uniform1i(uniform(p, 'mode'), c[0]); gl.uniform1f(uniform(p, 'z'), c[1]); square(i); paint();
});
