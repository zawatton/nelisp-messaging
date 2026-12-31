// tween
const ease = { linear: t => t, inQuad: t => t * t, outBack: t => 1 + 2.70158 * Math.pow(t - 1, 3) + 1.70158 * Math.pow(t - 1, 2), bounce: t => { const n = 7.5625, d = 2.75; if (t < 1/d) return n*t*t; if (t < 2/d) return n*(t -= 1.5/d)*t + .75; if (t < 2.5/d) return n*(t -= 2.25/d)*t + .9375; return n*(t -= 2.625/d)*t + .984375; } };
for (const [name, f] of Object.entries(ease)) console.log(name.padStart(8), [0, 1, 2, 3, 4, 5, 6, 7, 8].map(i => Math.round(f(i / 8) * 100)).join(' '));
