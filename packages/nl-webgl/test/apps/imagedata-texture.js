var data = new ImageData(16, 16);
for (var y = 0; y < 16; y++)
  for (var x = 0; x < 16; x++) data.data.set([x * 17, y * 17, 200, x < 8 ? 255 : 90], 4 * (y * 16 + x));
emptyTexture();
upload(data);
var patch = new ImageData(new Uint8ClampedArray([255, 255, 255, 128, 255, 0, 0, 255, 0, 255, 0, 255, 0, 0, 0, 40]), 2, 2);
gl.pixelStorei(gl.UNPACK_FLIP_Y_WEBGL, true);
gl.pixelStorei(gl.UNPACK_PREMULTIPLY_ALPHA_WEBGL, true);
gl.texSubImage2D(gl.TEXTURE_2D, 0, 3, 5, gl.RGBA, gl.UNSIGNED_BYTE, patch);
show();
