// What "MicroHs: Run" runs.  These functions do not use VS Code, so they can be tested with node.
'use strict';
const path = require('path');

// The line (counting from 0) for the Run link: the type signature of the
// top level main, or else its first equation.  -1 if there is no main.
function mainLine(text) {
  const lines = text.split(/\r?\n/);
  let eqn = -1;
  for (let i = 0; i < lines.length; i++) {
    if (/^main\s*::/.test(lines[i])) return i;
    if (eqn < 0 && /^main(\s|=|$)/.test(lines[i])) eqn = i;
  }
  return eqn;
}

// The module name in the header, or Main if there is no header.
function moduleName(text) {
  const code = text.replace(/\{-[\s\S]*?-\}/g, ' ').replace(/--.*$/gm, '');
  const m = /^\s*module\s+([A-Z][\w']*(?:\.[A-Z][\w']*)*)/m.exec(code);
  return m ? m[1] : 'Main';
}

// Where to run mhs, and the file to give it: the source root of the module,
// e.g., /x/y for module A.B.C in /x/y/A/B/C.hs, and the file relative to it.
// mhs is given the file rather than the module name, since a module
// without a header is called Main whatever the file is called.
function runTarget(file, text) {
  const quals = moduleName(text).split('.').slice(0, -1);
  let cwd = path.dirname(file);
  const dirs = cwd.split(path.sep);
  const n = quals.length;
  if (n > 0 && n < dirs.length && quals.every((q, i) => dirs[dirs.length - n + i] === q)) {
    cwd = dirs.slice(0, dirs.length - n).join(path.sep) || path.sep;
  }
  return { cwd, file: path.relative(cwd, file) };
}

module.exports = { mainLine, moduleName, runTarget };
