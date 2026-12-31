// tictactoe
const lines = [[0,1,2],[3,4,5],[6,7,8],[0,3,6],[1,4,7],[2,5,8],[0,4,8],[2,4,6]];
const winner = b => { for (const [a, c, d] of lines) if (b[a] && b[a] === b[c] && b[a] === b[d]) return b[a]; return b.includes('') ? null : 'draw'; };
let nodes = 0;
function minimax(b, p, alpha, beta) {
  const w = winner(b); nodes++;
  if (w) return {score: w === 'X' ? 1 : w === 'O' ? -1 : 0};
  let best = null;
  for (let i = 0; i < 9; i++) if (!b[i]) {
    b[i] = p; const {score} = minimax(b, p === 'X' ? 'O' : 'X', alpha, beta); b[i] = '';
    if (!best || (p === 'X' ? score > best.score : score < best.score)) best = {score, move: i};
    if (p === 'X') alpha = Math.max(alpha, score); else beta = Math.min(beta, score);
    if (beta <= alpha) break;
  }
  return best;
}
const board = ['X','','', '','O','', '','',''];
let turn = 'X';
while (!winner(board)) { const m = minimax(board, turn, -2, 2); board[m.move] = turn; turn = turn === 'X' ? 'O' : 'X'; console.log(board.map(c => c || '.').join(''), m.score); }
console.log(winner(board), nodes);
