// snake
let seed = 42; const rand = (n) => { seed = (seed * 16807) % 2147483647; return seed % n; };
const W = 12, H = 8;
let snake = [{x: 3, y: 4}, {x: 2, y: 4}], dir = [1, 0], food = {x: 6, y: 4}, score = 0, alive = true;
const turns = {3: [0, 1], 6: [-1, 0], 8: [0, -1], 11: [1, 0]};
for (let t = 0; t < 40 && alive; t++) {
  dir = turns[t] ?? dir;
  const head = {x: snake[0].x + dir[0], y: snake[0].y + dir[1]};
  if (head.x < 0 || head.y < 0 || head.x >= W || head.y >= H || snake.some(s => s.x === head.x && s.y === head.y)) { alive = false; break; }
  snake.unshift(head);
  if (head.x === food.x && head.y === food.y) { score += 10; food = {x: rand(W), y: rand(H)}; } else snake.pop();
}
for (let y = 0; y < H; y++) {
  let row = '';
  for (let x = 0; x < W; x++) row += snake.some(s => s.x === x && s.y === y) ? '#' : (food.x === x && food.y === y ? '*' : '.');
  console.log(row);
}
console.log(`score=${score} alive=${alive} len=${snake.length}`);
