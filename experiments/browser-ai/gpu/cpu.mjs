import { buildTree, reduceTree, scoreLeaf } from "./core.mjs";

export function search(moves, depth) {
  const tree = buildTree(moves, depth);
  return tree.terminal ?? reduceTree(tree, index => scoreLeaf(tree.leaves, index));
}
