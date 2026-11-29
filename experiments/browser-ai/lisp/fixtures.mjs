export const depths = [2, 4, 6];

// The expected scores and columns come from native-reference.lisp on SBCL 2.5.2.
// Evaluation counts also matched the deterministic JSCL table on these fixtures.
export const fixtures = [
  { name: "empty", moves: [], scores: [0, 0], searches: [
    [3, 0, 13], [3, 1, 105], [3, 1, 828],
  ] },
  { name: "opening", moves: [3, 2, 3, 4], scores: [7.7300004959106445, -5], searches: [
    [2, 4.7300004959106445, 20], [3, 6.7300004959106445, 119], [3, 18.920001983642578, 655],
  ] },
  { name: "midgame", moves: [3, 2, 4, 3, 2, 4, 1, 5], scores: [-3.2699995040893555, 14.190000534057617], searches: [
    [3, 4.190000534057617, 13], [3, 7.190000534057617, 151], [3, 10.190000534057617, 1499],
  ] },
  { name: "win", moves: [0, 6, 1, 6, 2, 5], scores: [186.00001525878906, -89.54000091552734], searches: [
    [3, 50000, 7], [3, 50000, 28], [3, 50000, 105],
  ] },
  { name: "block", moves: [6, 0, 6, 1, 5, 2], scores: [-89.54000091552734, 186.00001525878906], searches: [
    [3, 5.7300004959106445, 13], [3, 9.460000991821289, 85], [3, 9.920001983642578, 771],
  ] },
];
