# MicroHs for VS Code

This extension starts `mhs-lsp`, the MicroHs language server, for Haskell
files.  It gives diagnostics, hover, go to definition, and completion.
See `src/LSP/README.md` in MicroHs for what the server does and does not do.

## Installing

You need `mhs-lsp`.  `make install` in MicroHs installs it as `~/.mcabal/bin/mhs-lsp`.

Build and install the extension with Node.js:

    cd src/LSP/vscode
    npm install
    npm run package
    code --install-extension mhs-lsp-0.1.0.vsix

Open a folder with Haskell files.  Errors show up when a file is opened or saved.
The folder must be trusted: in Restricted Mode VS Code does not start the
extension, since it runs a program.

The extension does not do syntax highlighting.  "Haskell Syntax Highlighting"
(`code --install-extension haskell.language-haskell`) does.  Do not also use
the "Haskell" extension (`haskell.haskell`): it starts another language
server, HLS, and both servers will report errors.

## Settings

| Setting | |
|---|---|
| `mhs-lsp.path` | the server program; default `~/.mcabal/bin/mhs-lsp` if it exists, else `mhs-lsp` from the `PATH` |
| `mhs-lsp.checkOnChange` | check after every edit, not only on open and save |
| `mhs-lsp.arguments` | more arguments, e.g., `["-isrc"]`, or `["-v"]` to log checks |
| `mhs-lsp.trace.server` | show the LSP messages in the output channel |

The server restarts when these change.  **MicroHs: Restart Language Server**
restarts it by hand.  Its output is in the **MicroHs Language Server**
output channel.
