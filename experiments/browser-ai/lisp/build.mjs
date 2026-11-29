import { mkdirSync, readFileSync, writeFileSync, copyFileSync } from "node:fs";
import { createRequire } from "node:module";
import { fileURLToPath } from "node:url";

const require = createRequire(import.meta.url);
const read = path => readFileSync(new URL(path, import.meta.url), "utf8");
const runtime = require("jscl");
const dist = new URL("./dist/", import.meta.url);

function editOnce(source, before, after) {
  const index = source.indexOf(before);
  if (index === -1 || source.indexOf(before, index + before.length) !== -1) {
    throw new Error("Expected one compatibility match for " + before);
  }
  return source.slice(0, index) + after + source.slice(index + before.length);
}

let board = read("../../../src/connect-4.lisp");
const keys = board.match(/\(defparameter \*zobrist-keys\*\n[\s\S]*?\n(?=\n\(defun piece-index)/);
if (!keys) throw new Error("Missing Zobrist initializer");
board = editOnce(board, keys[0], "(defparameter *zobrist-keys* (browser-zobrist-keys))\n");
board = editOnce(board, "(logxor h (aref", "(xor-board-hash h (aref");
board = editOnce(board, "(logxor hash (aref", "(xor-board-hash hash (aref");

let heuristic = read("../../../src/heuristic.lisp");
heuristic = editOnce(heuristic,
  `(- (+ (* *defensive-weight* (board-value board player playable))
          (strategy board player))
       (+ (board-value board (opposite player) playable)
          (strategy board (opposite player))))`,
  `(funcall *round-single*
      (- (funcall *round-single*
           (+ (funcall *round-single*
                (* (funcall *round-single* *defensive-weight*)
                   (board-value board player playable)))
              (strategy board player)))
         (+ (board-value board (opposite player) playable)
            (strategy board (opposite player)))))`);

let minimax = read("../../../src/minimax.lisp");
// This JSCL release fails to compile the TT defstruct, even without slot types.
minimax = editOnce(minimax,
  "(defstruct tt-entry\n  (hash 0 :type fixnum)\n  (depth 0 :type fixnum)\n  (score 0)\n  (flag :exact :type (member :exact :lower :upper)))",
  `(defun make-tt-entry (&key hash depth score flag) (vector hash depth score flag))
(defun tt-entry-hash (entry) (svref entry 0))
(defun tt-entry-depth (entry) (svref entry 1))
(defun tt-entry-score (entry) (svref entry 2))
(defun tt-entry-flag (entry) (svref entry 3))`);
// FILL is a stub in this JSCL release. Each root search needs an empty table.
minimax = editOnce(minimax, "(defvar *tt* (make-array +tt-size+ :initial-element nil))",
  "(defvar *tt* nil)");
minimax = editOnce(minimax, "(fill *tt* nil)",
  "(setq *tt* (make-array +tt-size+ :initial-element nil))");
const parallelRoot = minimax.match(/\(defun minimax-a-b-parallel \([\s\S]*?\n(?=\n;; Function PLAY)/);
if (!parallelRoot) throw new Error("Missing lparallel root function");
minimax = editOnce(minimax, parallelRoot[0], "; Parallel root omitted for JSCL.\n");

mkdirSync(dist, { recursive: true });
const source = new URL("connect4.lisp", dist);
const compiled = new URL("connect4.js", dist);
writeFileSync(source, [
  read("compatibility.lisp"), board, heuristic, minimax, read("adapter.lisp"),
].join("\n"));
runtime.evaluateString(`(compile-file ${JSON.stringify(fileURLToPath(source))}
  :output-file ${JSON.stringify(fileURLToPath(compiled))})`);

let generated = readFileSync(compiled, "utf8");
generated = editOnce(generated,
  "if (typeof importScripts !== 'undefined') importScripts('./jscl.js');\n", "");
generated = editOnce(generated, `})( typeof require !== 'undefined'? require('./jscl'):
typeof window !== 'undefined'? window.jscl: self.jscl )`, "})(jscl);");

// Bind JSCL to this module. Its browser branch needs a root object for FFI.
const jscl = readFileSync(require.resolve("jscl"), "utf8");
writeFileSync(new URL("engine.mjs", dist), `const jscl = (function (self, window, module) {
${jscl}
return self.jscl;
})({ Math });
${generated}
${read("facade.mjs")}`);
copyFileSync(new URL("./node_modules/jscl/COPYING", import.meta.url), new URL("JSCL-COPYING", dist));
