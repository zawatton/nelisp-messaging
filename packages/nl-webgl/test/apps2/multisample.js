// A multisampled renderbuffer with depth, resolved by blitFramebuffer.
var w = canvas.width, h = canvas.height;
function samples(format, attachment) {
  var r = gl.createRenderbuffer();
  gl.bindRenderbuffer(gl.RENDERBUFFER, r);
  gl.renderbufferStorageMultisample(gl.RENDERBUFFER, 4, format, w, h);
  gl.framebufferRenderbuffer(gl.FRAMEBUFFER, attachment, gl.RENDERBUFFER, r);
}
var fb = gl.createFramebuffer();
gl.bindFramebuffer(gl.FRAMEBUFFER, fb);
samples(gl.RGBA8, gl.COLOR_ATTACHMENT0);
samples(gl.DEPTH_COMPONENT24, gl.DEPTH_ATTACHMENT);
program('layout(location = 0) in vec3 a; layout(location = 1) in vec3 c; out vec3 v; void main(){ v = c; gl_Position = vec4(a, 1.0); }',
  'in vec3 v; out vec4 color; void main(){ color = vec4(v, 1.0); }');
attribute(0, [-0.9, -0.7, 0, 0.8, -0.9, 0, 0.1, 0.9, 0, -0.8, 0.6, 0.5, 0.9, 0.4, -0.5, -0.2, -0.9, 0.5], 3);
attribute(1, [1, 0.3, 0, 1, 0.3, 0, 1, 0.3, 0, 0, 0.6, 1, 0, 0.6, 1, 0, 0.6, 1], 3);
gl.enable(gl.DEPTH_TEST);
clear(0.1, 0.1, 0.1);
gl.drawArrays(gl.TRIANGLES, 0, 6);
gl.bindFramebuffer(gl.READ_FRAMEBUFFER, fb);
gl.bindFramebuffer(gl.DRAW_FRAMEBUFFER, null);
gl.blitFramebuffer(0, 0, w, h, 0, 0, w, h, gl.COLOR_BUFFER_BIT, gl.NEAREST);
gl.bindFramebuffer(gl.FRAMEBUFFER, null);
