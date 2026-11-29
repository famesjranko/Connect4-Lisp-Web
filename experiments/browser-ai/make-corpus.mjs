import {writeFileSync} from 'node:fs';
import {fixtures} from './fixtures.mjs';

// Independent fixture generator: row-major board and explicit directional wins.
let seed = 0xc04;
function random() {
  seed ^= seed << 13; seed ^= seed >>> 17; seed ^= seed << 5;
  return (seed >>> 0) / 4294967296;
}
const corpus = [...fixtures];
for (let sample = 0; sample < 40; sample++) {
  const board = Array.from({length: 6}, () => Array(7).fill(0));
  const heights = Array(7).fill(0);
  const moves = [];
  const target = 1 + sample % 32;
  for (let ply = 0; ply < target; ply++) {
    const legal = heights.flatMap((h, c) => h < 6 ? [c] : []);
    if (!legal.length) break;
    const c = legal[Math.floor(random() * legal.length)];
    const r = heights[c]++;
    const player = 1 + ply % 2;
    board[r][c] = player;
    moves.push(c);
    let won = false;
    for (const [dx, dy] of [[1, 0], [0, 1], [1, 1], [1, -1]]) {
      for (let offset = -3; offset <= 0; offset++) {
        let count = 0;
        for (let k = 0; k < 4; k++) {
          const x = c + (offset + k) * dx;
          const y = r + (offset + k) * dy;
          if (board[y]?.[x] === player) count++;
        }
        if (count === 4) won = true;
      }
    }
    // Keep corpus nonterminal; terminal contracts are tested by each engine.
    if (won) { moves.pop(); break; }
  }
  corpus.push({name: `seeded-${sample}`, moves});
}
writeFileSync(new URL('./results/corpus.json', import.meta.url), JSON.stringify(corpus, null, 2) + '\n');
writeFileSync(new URL('./results/corpus.lisp', import.meta.url),
  `(setf *fixtures* '(${corpus.map(f => `(${JSON.stringify(f.name)} (${f.moves.join(' ')}))`).join('\n')}))\n`);
