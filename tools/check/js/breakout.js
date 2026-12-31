// breakout
const bricks = [];
for (let r = 0; r < 5; r++) for (let c = 0; c < 10; c++) bricks.push({x: c * 32, y: 20 + r * 12, w: 30, h: 10, hp: r < 2 ? 2 : 1, color: ['red','orange','yellow','green','blue'][r]});
let ball = {x: 160, y: 150, vx: 2.5, vy: -3}, points = 0, frames = 0;
while (frames < 1500 && bricks.some(b => b.hp > 0)) {
  frames++;
  ball.x += ball.vx; ball.y += ball.vy;
  if (ball.x <= 0 || ball.x >= 320) ball.vx = -ball.vx;
  if (ball.y <= 0) ball.vy = -ball.vy;
  if (ball.y >= 200) { ball.vy = -Math.abs(ball.vy); ball.vx += (frames % 7 - 3) * 0.1; }
  const hit = bricks.find(b => b.hp > 0 && ball.x >= b.x && ball.x <= b.x + b.w && ball.y >= b.y && ball.y <= b.y + b.h);
  if (hit) { hit.hp--; ball.vy = -ball.vy; points += hit.hp ? 1 : 5; }
}
const left = bricks.filter(b => b.hp > 0).reduce((m, b) => (m[b.color] = (m[b.color] || 0) + 1, m), {});
console.log(points, frames, JSON.stringify(left));
