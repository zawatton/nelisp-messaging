var image = new Image();
image.addEventListener('load', function () {
  emptyTexture();
  gl.pixelStorei(gl.UNPACK_PREMULTIPLY_ALPHA_WEBGL, true);
  upload(image);
  gl.pixelStorei(gl.UNPACK_FLIP_Y_WEBGL, true);
  gl.texSubImage2D(gl.TEXTURE_2D, 0, 0, 0, gl.RGBA, gl.UNSIGNED_BYTE, image);
  show();
});
image.src = 'data:image/png;base64,iVBORw0KGgoAAAANSUhEUgAAAAgAAAAICAYAAADED76LAAAAfUlEQVR42hXNMRVEMQgF0UiJlEih+CJSIgUpSMHJ7k0xZ6bgPNZa99vr/g5CJxdaD6+172/j7PsFJ0o3z34Hx8G53+FA6uLG6LXCi7CA0MmF1hNvIS3gpBecKN08+Q7KQXnBgdTFjan3or1oCwidXGg9/RbGAs54wYnSzYM/VkSJCiHdKHQAAAAASUVORK5CYII=';
