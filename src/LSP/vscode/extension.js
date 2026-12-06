// The VS Code client for mhs-lsp, the MicroHs language server (see ../README.md).
// It starts mhs-lsp for Haskell files and restarts it when the settings change.
// It also runs programs with "mhs -r", from a command and a Run link above main.
'use strict';
const fs = require('fs');
const os = require('os');
const path = require('path');
const vscode = require('vscode');
const { LanguageClient } = require('vscode-languageclient/node');
const { mainLine, runTarget } = require('./run');

let client;

function expandHome(file) {
  return file.replace(/^~(?=$|[\\/])/, os.homedir());
}

// A program given by a setting, or else the installed one in ~/.mcabal/bin,
// or else the one in the PATH.
function findProgram(setting, name) {
  const exe = process.platform === 'win32' ? name + '.exe' : name;
  if (setting) {
    return expandHome(setting);
  }
  const installed = path.join(os.homedir(), '.mcabal', 'bin', exe);
  return fs.existsSync(installed) ? installed : exe;
}

// The server program and arguments, from the settings.
function serverCommand() {
  const cfg = vscode.workspace.getConfiguration('mhs-lsp');
  const command = findProgram(cfg.get('path', ''), 'mhs-lsp');
  const args = [...cfg.get('arguments', [])];
  for (const dir of cfg.get('librarySources', [])) {
    args.push('--lib-source=' + expandHome(dir));
  }
  if (cfg.get('checkOnChange', false) && !args.includes('--on-change')) {
    args.push('--on-change');
  }
  return { command, args };
}

async function start() {
  const { command, args } = serverCommand();
  // No transport is given: the default is stdio, without adding a --stdio argument.
  const serverOptions = { command, args };
  const clientOptions = {
    documentSelector: [{ scheme: 'file', language: 'haskell' }],
  };
  client = new LanguageClient('mhs-lsp', 'MicroHs Language Server', serverOptions, clientOptions);
  try {
    await client.start();
  } catch (e) {
    const c = client;
    client = undefined;
    // The client has already shown an error; say what to do about it.
    vscode.window.showErrorMessage(
      `Could not start ${command}: ${e && e.message ? e.message : e}. ` +
      'Install it with "make install" in MicroHs, or set "mhs-lsp.path".');
    try { await c.dispose(); } catch (_) { /* it never started */ }
  }
}

async function stop() {
  if (client) {
    const c = client;
    client = undefined;
    try { await c.stop(); } catch (_) { /* it was not running */ }
  }
}

async function restart() {
  await stop();
  await start();
}

// Run a file, or the file in the active editor, with "mhs -r" in a task terminal.
// The terminal stays open when the program is done, and the program can read input from it.
async function run(uri) {
  const doc = uri instanceof vscode.Uri
    ? await vscode.workspace.openTextDocument(uri)
    : vscode.window.activeTextEditor && vscode.window.activeTextEditor.document;
  if (!doc || doc.languageId !== 'haskell' || doc.uri.scheme !== 'file') {
    vscode.window.showErrorMessage('MicroHs: Run needs a Haskell file.');
    return;
  }
  // mhs reads the file from disk.
  if (doc.isDirty && !(await doc.save())) {
    return;
  }
  const { cwd, file } = runTarget(doc.uri.fsPath, doc.getText());
  const mhs = findProgram(vscode.workspace.getConfiguration('mhs-lsp').get('compilerPath', ''), 'mhs');
  const task = new vscode.Task(
    { type: 'mhs', file },
    vscode.workspace.getWorkspaceFolder(doc.uri) || vscode.TaskScope.Workspace,
    'run ' + file, 'MicroHs',
    new vscode.ProcessExecution(mhs, ['-r', file], { cwd }));
  task.presentationOptions = {
    reveal: vscode.TaskRevealKind.Always, focus: true,
    panel: vscode.TaskPanelKind.Dedicated, clear: true,
  };
  try {
    await vscode.tasks.executeTask(task);
  } catch (e) {
    vscode.window.showErrorMessage(`MicroHs: cannot run ${file}: ${e && e.message ? e.message : e}`);
  }
}

// A Run link above main.
const runLenses = {
  provideCodeLenses(doc) {
    const line = mainLine(doc.getText());
    if (line < 0) {
      return [];
    }
    return [new vscode.CodeLens(new vscode.Range(line, 0, line, 0),
                                { title: '$(play) Run', command: 'mhs-lsp.run', arguments: [doc.uri] })];
  },
};

async function activate(context) {
  context.subscriptions.push(
    vscode.commands.registerCommand('mhs-lsp.restart', restart),
    vscode.commands.registerCommand('mhs-lsp.run', run),
    vscode.languages.registerCodeLensProvider({ scheme: 'file', language: 'haskell' }, runLenses),
    vscode.workspace.onDidChangeConfiguration(e => {
      if (['path', 'arguments', 'checkOnChange', 'librarySources'].some(k => e.affectsConfiguration('mhs-lsp.' + k))) {
        restart();
      }
    }));
  await start();
}

function deactivate() {
  return stop();
}

module.exports = { activate, deactivate };
