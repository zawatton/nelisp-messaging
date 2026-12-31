// pong
class Ball { constructor() { this.x = 100; this.y = 50; this.vx = 4; this.vy = 3; }
  step(w, h) { this.x += this.vx; this.y += this.vy; if (this.y < 0 || this.y > h) this.vy *= -1; return this.x < 0 ? 1 : this.x > w ? 2 : 0; } }
const paddle = {left: 40, right: 60}; const score = [0, 0]; let ball = new Ball(); let bounces = 0;
for (let f = 0; f < 600; f++) {
  paddle.left += Math.sign(ball.y - paddle.left) * Math.min(3, Math.abs(ball.y - paddle.left));
  paddle.right += Math.sign(ball.y - paddle.right) * 1.5;
  for (const [side, x] of [['left', 5], ['right', 195]]) {
    if (Math.abs(ball.x - x) < 4 && Math.abs(ball.y - paddle[side]) < 12) { ball.vx = -ball.vx * 1.02; bounces++; ball.x = x + Math.sign(ball.vx) * 5; }
  }
  const out = ball.step(200, 100);
  if (out) { score[out === 1 ? 1 : 0]++; ball = new Ball(); if (out === 2) ball.vx = -4; }
}
console.log(score.join(':'), bounces, ball.x.toFixed(3), ball.y.toFixed(3));
