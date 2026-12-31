var p = program('attribute vec2 a; varying vec3 d; void main(){ d = vec3(a * 1.2, -1.0); gl_Position = vec4(a, 0.0, 1.0); }',
  precision + 'uniform samplerCube sky; uniform mat4 turn; varying vec3 d; void main(){ vec3 r = (turn * vec4(d, 0.0)).xyz; gl_FragColor = textureCube(sky, r); }');
var t = gl.createTexture();
gl.bindTexture(gl.TEXTURE_CUBE_MAP, t);
var colors = [[220, 60, 60], [60, 220, 60], [60, 60, 220], [220, 220, 60], [220, 60, 220], [60, 220, 220]];
for (var f = 0; f < 6; f++)
  gl.texImage2D(gl.TEXTURE_CUBE_MAP_POSITIVE_X + f, 0, gl.RGBA, 16, 16, 0, gl.RGBA, gl.UNSIGNED_BYTE, checker(16, colors[f], [30, 30, 30]));
gl.texParameteri(gl.TEXTURE_CUBE_MAP, gl.TEXTURE_MIN_FILTER, gl.NEAREST);
gl.texParameteri(gl.TEXTURE_CUBE_MAP, gl.TEXTURE_MAG_FILTER, gl.NEAREST);
attribute(p, 'a', quad, 2);
gl.uniform1i(uniform(p, 'sky'), 0);
gl.uniformMatrix4fv(uniform(p, 'turn'), false, multiply(rotateY(0.8), rotateX(0.4)));
gl.drawArrays(gl.TRIANGLES, 0, 6);
