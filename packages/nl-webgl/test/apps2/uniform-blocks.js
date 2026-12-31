// std140 uniform blocks: offsets, arrays, matrices, a structure, bindBufferRange.
var p = full('struct L { vec3 c; float k; };\n' +
  'layout(std140) uniform A { float f; vec3 q; float w[3]; mat3 m; L lights[2]; int n; uint u; };\n' +
  'layout(std140) uniform B { vec4 tint; } b;\n' +
  'void main(){ int i = int(v.x * 2.9); vec3 c = m * vec3(v.x, v.y, 0.5);\n' +
  '  c += q + lights[i > 1 ? 1 : 0].c * lights[1].k + w[i] + f * 0.1;\n' +
  '  color = vec4(c.r, c.g + float(n) / 64.0, c.b + float(u) / 255.0, 1.0) * b.tint; }');
var index = gl.getUniformBlockIndex(p, 'A');
var size = gl.getActiveUniformBlockParameter(p, index, gl.UNIFORM_BLOCK_DATA_SIZE);
var data = new ArrayBuffer(size), f = new Float32Array(data), i32 = new Int32Array(data);
var names = ['f', 'q', 'w[0]', 'm', 'lights[0].c', 'lights[0].k', 'lights[1].c', 'lights[1].k', 'n', 'u'];
var offsets = gl.getActiveUniforms(p, gl.getUniformIndices(p, names), gl.UNIFORM_OFFSET);
function at(n) { return offsets[names.indexOf(n)] / 4; }
f[at('f')] = 0.5;
f.set([0.1, 0.2, 0.3], at('q'));
for (var j = 0; j < 3; j++) { f[at('w[0]') + j * 4] = 0.05 * (j + 1); for (var r = 0; r < 3; r++) f[at('m') + j * 4 + r] = j === r ? 0.4 : 0.1; }
f.set([0.2, 0.0, 0.1], at('lights[0].c'));
f.set([0.0, 0.2, 0.3], at('lights[1].c'));
f[at('lights[1].k')] = 0.6;
i32[at('n')] = 9;
i32[at('u')] = 40;
var ua = buffer(new Uint8Array(data), gl.UNIFORM_BUFFER);
gl.bindBufferBase(gl.UNIFORM_BUFFER, 2, ua);
gl.uniformBlockBinding(p, index, 2);
var align = gl.getParameter(gl.UNIFORM_BUFFER_OFFSET_ALIGNMENT);
var tints = new Float32Array(align / 4 + 4);
tints.set([0.9, 1.0, 0.8, 1.0], align / 4);
var ub = buffer(tints, gl.UNIFORM_BUFFER);
gl.bindBufferRange(gl.UNIFORM_BUFFER, 0, ub, align, 16);
gl.uniformBlockBinding(p, gl.getUniformBlockIndex(p, 'B'), 0);
paint();
