// lib: twgl.js/package/dist/5.x/twgl-full.js
var m4 = twgl.m4;
var info = twgl.createProgramInfo(gl, [
  'attribute vec4 position; attribute vec3 normal; attribute vec2 texcoord; uniform mat4 u_wvp; uniform mat4 u_wit; varying vec3 n; varying vec2 t;' +
  'void main(){ n = (u_wit * vec4(normal, 0.0)).xyz; t = texcoord; gl_Position = u_wvp * position; }',
  precision + 'uniform sampler2D u_tex; uniform vec3 u_light; varying vec3 n; varying vec2 t; void main(){' +
  ' float d = max(dot(normalize(n), normalize(u_light)), 0.0); gl_FragColor = vec4(texture2D(u_tex, t).rgb * (0.25 + 0.75 * d), 1.0); }']);
var sphere = twgl.primitives.createSphereBufferInfo(gl, 1, 16, 10);
var box = twgl.primitives.createCubeBufferInfo(gl, 1.4);
var tex = twgl.createTexture(gl, { min: gl.NEAREST, mag: gl.NEAREST, src: [255, 220, 90, 255, 60, 90, 200, 255, 60, 90, 200, 255, 255, 220, 90, 255] });
gl.enable(gl.DEPTH_TEST);
clear(0, 0, 0);
var projection = m4.perspective(0.8, 1, 0.5, 20);
var camera = m4.lookAt([0, 1.5, 5], [0, 0, 0], [0, 1, 0]);
var vp = m4.multiply(projection, m4.inverse(camera));
gl.useProgram(info.program);
[[sphere, -0.9, 0.3], [box, 1.0, 0.8]].forEach(function (o) {
  var world = m4.rotateY(m4.translation([o[1], 0, 0]), o[2]);
  twgl.setBuffersAndAttributes(gl, info, o[0]);
  twgl.setUniforms(info, { u_wvp: m4.multiply(vp, world), u_wit: m4.transpose(m4.inverse(world)), u_tex: tex, u_light: [0.5, 0.8, 0.6] });
  twgl.drawBufferInfo(gl, o[0]);
});
