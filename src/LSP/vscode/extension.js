// The VS Code client for mhs-lsp, the MicroHs language server (see ../README.md).
// It starts mhs-lsp for Haskell files and restarts it when the settings change.
'use strict';
const fs = require('fs');
const os = require('os');
const path = require('path');
const vscode = require('vscode');
const { LanguageClient } = require('vscode-languageclient/node');

let client;

// The program and arguments, from the settings.
function serverCommand() {
  const cfg = vscode.workspace.getConfiguration('mhs-lsp');
  const exe = process.platform === 'win32' ? 'mhs-lsp.exe' : 'mhs-lsp';
  let command = cfg.get('path', '');
  if (command) {
    command = command.replace(/^~(?=$|[\\/])/, os.homedir());
  } else {
    const installed = path.join(os.homedir(), '.mcabal', 'bin', exe);
    command = fs.existsSync(installed) ? installed : exe;   // otherwise from the PATH
  }
  const args = [...cfg.get('arguments', [])];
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

async function activate(context) {
  context.subscriptions.push(
    vscode.commands.registerCommand('mhs-lsp.restart', restart),
    vscode.workspace.onDidChangeConfiguration(e => {
      if (['path', 'arguments', 'checkOnChange'].some(k => e.affectsConfiguration('mhs-lsp.' + k))) {
        restart();
      }
    }));
  await start();
}

function deactivate() {
  return stop();
}

module.exports = { activate, deactivate };
