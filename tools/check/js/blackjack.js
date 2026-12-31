// blackjack
let seed = 42; const rand = (n) => { seed = (seed * 16807) % 2147483647; return seed % n; };
const suits = ['♠', '♥', '♦', '♣'], ranks = ['A','2','3','4','5','6','7','8','9','10','J','Q','K'];
const deck = suits.flatMap(s => ranks.map(r => ({r, s})));
for (let i = deck.length - 1; i > 0; i--) { const j = rand(i + 1); [deck[i], deck[j]] = [deck[j], deck[i]]; }
const value = hand => { let v = 0, aces = 0; for (const {r} of hand) { v += r === 'A' ? 11 : Math.min(10, parseInt(r, 10) || 10); if (r === 'A') aces++; } while (v > 21 && aces--) v -= 10; return v; };
let wins = 0, losses = 0;
for (let round = 0; round < 8; round++) {
  const player = deck.splice(0, 2), dealer = deck.splice(0, 2);
  while (value(player) < 16) player.push(deck.shift());
  while (value(dealer) < 17) dealer.push(deck.shift());
  const p = value(player), d = value(dealer);
  const res = p > 21 ? 'bust' : d > 21 || p > d ? 'win' : p === d ? 'push' : 'lose';
  if (res === 'win') wins++; else if (res !== 'push') losses++;
  console.log(player.map(c => c.r + c.s).join(' '), p, '|', d, res);
  if (deck.length < 10) break;
}
console.log(wins, losses, deck.length);
