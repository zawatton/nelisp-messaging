// lib: twgl.js/package/dist/5.x/twgl-full.js
var vs = 'attribute vec2 position; varying vec2 v; void main(){ v = position * 0.5 + 0.5; gl_Position = vec4(position, 0.0, 1.0); }';
var rings = twgl.createProgramInfo(gl, [vs, precision + 'uniform vec2 u_center; varying vec2 v; void main(){ float r = length(v - u_center); gl_FragColor = vec4(fract(r * 6.0), v.x, v.y, 1.0); }']);
var post = twgl.createProgramInfo(gl, [vs, precision + 'uniform sampler2D u_scene; varying vec2 v; void main(){ vec3 c = texture2D(u_scene, vec2(1.0 - v.x, v.y)).rgb; gl_FragColor = vec4(c.bgr, 1.0); }']);
var full = twgl.createBufferInfoFromArrays(gl, { position: { numComponents: 2, data: quad } });
var target = twgl.createFramebufferInfo(gl, [{ min: gl.NEAREST, mag: gl.NEAREST, wrap: gl.CLAMP_TO_EDGE }], 64, 64);
twgl.bindFramebufferInfo(gl, target);
gl.useProgram(rings.program);
twgl.setBuffersAndAttributes(gl, rings, full);
twgl.setUniforms(rings, { u_center: [0.3, 0.6] });
twgl.drawBufferInfo(gl, full);
twgl.bindFramebufferInfo(gl, null);
gl.useProgram(post.program);
twgl.setBuffersAndAttributes(gl, post, full);
twgl.setUniforms(post, { u_scene: target.attachments[0] });
twgl.drawBufferInfo(gl, full);
