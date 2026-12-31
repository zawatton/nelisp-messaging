// typed mix
const buf = new ArrayBuffer(16), view = new DataView(buf), bytes = new Uint8Array(buf);
view.setUint16(0, 0x1234); view.setInt32(2, -5, true); view.setFloat32(6, 1.5); view.setFloat64(8, Math.PI, true);
console.log(bytes.join());
const i16 = new Int16Array(buf), u32 = new Uint32Array(buf);
console.log(i16.join(), u32[0], u32[1].toString(16));
i16[0] = -2; u32[2] += 1; bytes[15] = 0x40; console.log(bytes.join(), view.getFloat64(8, true), i16.length);
const f = new Float64Array(4); f[0] = 1; f[1] = -0; f[2] = 1 / 0; f[3] = NaN; console.log(Array.from(f).join(), Object.is(f[1], -0), f.length);
const i8 = Int8Array.from([127, 128, 255, -129]); console.log(i8.join(), i8.subarray(1, 3).join(), new Int32Array([1.9, -1.9, 2**32 + 5]).join());
