// Occlusion and primitive queries and a sync object; results are drawn later.
var p = program('layout(location = 0) in vec3 a; void main(){ gl_Position = vec4(a, 1.0); }', 'uniform vec3 c; out vec4 color; void main(){ color = vec4(c, 1.0); }');
attribute(0, [-1, -1, 0, 1, -1, 0, -1, 1, 0, -0.9, -0.9, 0.5, -0.5, -0.9, 0.5, -0.9, -0.5, 0.5], 3);
gl.enable(gl.DEPTH_TEST);
clear(0, 0, 0);
gl.drawArrays(gl.TRIANGLES, 0, 3);
var hidden = gl.createQuery(), seen = gl.createQuery();
gl.beginQuery(gl.ANY_SAMPLES_PASSED, hidden);
gl.drawArrays(gl.TRIANGLES, 3, 3);
gl.endQuery(gl.ANY_SAMPLES_PASSED);
gl.disable(gl.DEPTH_TEST);
gl.beginQuery(gl.ANY_SAMPLES_PASSED, seen);
gl.drawArrays(gl.TRIANGLES, 3, 3);
gl.endQuery(gl.ANY_SAMPLES_PASSED);
var sync = gl.fenceSync(gl.SYNC_GPU_COMMANDS_COMPLETE, 0);
gl.flush();
setTimeout(function () {
  var ready = gl.getQueryParameter(seen, gl.QUERY_RESULT_AVAILABLE) && gl.getSyncParameter(sync, gl.SYNC_STATUS) === gl.SIGNALED;
  gl.uniform3f(uniform(p, 'c'), ready ? 1 : 0, gl.getQueryParameter(hidden, gl.QUERY_RESULT) ? 1 : 0.25, gl.getQueryParameter(seen, gl.QUERY_RESULT) ? 1 : 0.25);
  gl.drawArrays(gl.TRIANGLES, 3, 3);
}, 30);
