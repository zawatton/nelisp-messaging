var scene = program('attribute vec2 a; void main(){ gl_Position = vec4(a, 0.0, 1.0); }',
  precision + 'uniform vec4 color; void main(){ gl_FragColor = color; }');
var shown = program('attribute vec2 a; varying vec2 v; void main(){ v = a * 0.5 + 0.5; gl_Position = vec4(a * 0.85, 0.0, 1.0); }',
  precision + 'uniform sampler2D s; varying vec2 v; void main(){ vec3 c = texture2D(s, v).rgb; gl_FragColor = vec4(1.0 - c, 1.0); }');
var target = texture(32, null, gl.NEAREST);
gl.texParameteri(gl.TEXTURE_2D, gl.TEXTURE_WRAP_S, gl.CLAMP_TO_EDGE);
gl.texParameteri(gl.TEXTURE_2D, gl.TEXTURE_WRAP_T, gl.CLAMP_TO_EDGE);
var fb = gl.createFramebuffer();
gl.bindFramebuffer(gl.FRAMEBUFFER, fb);
gl.framebufferTexture2D(gl.FRAMEBUFFER, gl.COLOR_ATTACHMENT0, gl.TEXTURE_2D, target, 0);
if (gl.checkFramebufferStatus(gl.FRAMEBUFFER) !== gl.FRAMEBUFFER_COMPLETE) throw new Error('incomplete');
gl.viewport(0, 0, 32, 32);
gl.useProgram(scene);
attribute(scene, 'a', [-0.9, -0.9, 0.9, -0.5, 0.0, 0.9], 2);
gl.clearColor(0.2, 0.2, 0.2, 1);
gl.clear(gl.COLOR_BUFFER_BIT);
gl.uniform4f(uniform(scene, 'color'), 0.9, 0.3, 0.1, 1);
gl.drawArrays(gl.TRIANGLES, 0, 3);
gl.bindFramebuffer(gl.FRAMEBUFFER, null);
gl.viewport(0, 0, gl.drawingBufferWidth, gl.drawingBufferHeight);
gl.useProgram(shown);
attribute(shown, 'a', quad, 2);
clear(0, 0.4, 0);
gl.drawArrays(gl.TRIANGLES, 0, 6);
