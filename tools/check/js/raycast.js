// raycast
const world = ['########', '#......#', '#..##..#', '#......#', '#.#....#', '########'];
const px = 1.5, py = 1.5, columns = 40, fov = Math.PI / 3;
for (const heading of [0, Math.PI / 4]) {
  const heights = [];
  for (let c = 0; c < columns; c++) {
    const a = heading - fov / 2 + fov * c / columns, dx = Math.cos(a), dy = Math.sin(a);
    let d = 0;
    while (world[Math.floor(py + dy * d)][Math.floor(px + dx * d)] !== '#' && d < 20) d += 0.02;
    heights.push(Math.min(9, Math.round(8 / (d * Math.cos(a - heading)))));
  }
  console.log(heights.join(''));
}
