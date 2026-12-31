// Two colour attachments of one draw, clearBuffer, readBuffer through a blit.
function target(format) {
  var t = gl.createRenderbuffer();
  gl.bindRenderbuffer(gl.RENDERBUFFER, t);
  gl.renderbufferStorage(gl.RENDERBUFFER, format, canvas.width, canvas.height);
  return t;
}
var fb = gl.createFramebuffer();
gl.bindFramebuffer(gl.FRAMEBUFFER, fb);
gl.framebufferRenderbuffer(gl.FRAMEBUFFER, gl.COLOR_ATTACHMENT0, gl.RENDERBUFFER, target(gl.RGBA8));
gl.framebufferRenderbuffer(gl.FRAMEBUFFER, gl.COLOR_ATTACHMENT1, gl.RENDERBUFFER, target(gl.RGBA8));
gl.drawBuffers([gl.COLOR_ATTACHMENT0, gl.COLOR_ATTACHMENT1]);
if (gl.checkFramebufferStatus(gl.FRAMEBUFFER) !== gl.FRAMEBUFFER_COMPLETE) throw new Error('incomplete');
gl.clearBufferfv(gl.COLOR, 0, [0.2, 0.0, 0.0, 1.0]);
gl.clearBufferfv(gl.COLOR, 1, [0.0, 0.3, 0.0, 1.0]);
program('layout(location = 0) in vec2 a; out vec2 v; void main(){ v = a; gl_Position = vec4(a, 0.0, 1.0); }',
  'in vec2 v; layout(location = 0) out vec4 first; layout(location = 1) out vec4 second;\n' +
  'void main(){ first = vec4(v * 0.5 + 0.5, 0.0, 1.0); second = vec4(0.0, v * 0.5 + 0.5, 1.0); }');
attribute(0, [-0.9, -0.9, 0.9, -0.5, 0.0, 0.9], 2);
gl.drawArrays(gl.TRIANGLES, 0, 3);
gl.bindFramebuffer(gl.READ_FRAMEBUFFER, fb);
gl.bindFramebuffer(gl.DRAW_FRAMEBUFFER, null);
var w = canvas.width, h = canvas.height;
gl.readBuffer(gl.COLOR_ATTACHMENT0);
gl.blitFramebuffer(0, 0, w, h, 0, 0, w / 2, h, gl.COLOR_BUFFER_BIT, gl.NEAREST);
gl.readBuffer(gl.COLOR_ATTACHMENT1);
gl.blitFramebuffer(0, 0, w, h, w / 2, 0, w, h, gl.COLOR_BUFFER_BIT, gl.NEAREST);
gl.bindFramebuffer(gl.FRAMEBUFFER, null);
