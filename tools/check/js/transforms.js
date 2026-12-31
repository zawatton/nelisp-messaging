// transforms
class Matrix {
  constructor(a = 1, b = 0, c = 0, d = 1, e = 0, f = 0) { Object.assign(this, {a, b, c, d, e, f}); }
  mul({a, b, c, d, e, f}) { return new Matrix(this.a*a + this.c*b, this.b*a + this.d*b, this.a*c + this.c*d, this.b*c + this.d*d, this.a*e + this.c*f + this.e, this.b*e + this.d*f + this.f); }
  static rotate(r) { return new Matrix(Math.cos(r), Math.sin(r), -Math.sin(r), Math.cos(r)); }
  static translate(x, y) { return new Matrix(1, 0, 0, 1, x, y); }
  apply([x, y]) { return [this.a*x + this.c*y + this.e, this.b*x + this.d*y + this.f]; }
}
const stack = []; let m = new Matrix();
const square = [[-1,-1],[1,-1],[1,1],[-1,1]];
for (let i = 0; i < 6; i++) { stack.push(m); m = m.mul(Matrix.translate(10 * i, 5)).mul(Matrix.rotate(i * Math.PI / 6)); console.log(square.map(p => m.apply(p).map(v => v.toFixed(2)).join(',')).join(' ')); if (i % 2) m = stack.pop(); }
console.log(stack.length);
