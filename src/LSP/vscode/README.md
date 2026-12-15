# MicroHs for VS Code

This extension starts `mhs-lsp`, the MicroHs language server, for Haskell
files.  It gives diagnostics, hover, go to definition, and completion.
See `src/LSP/README.md` in MicroHs for what the server does and does not do.
It also runs programs with `mhs`.

## Installing

You need `mhs-lsp` and `mhs`.  `make install` in MicroHs installs them in `~/.mcabal/bin`.

Build and install the extension with Node.js:

    cd src/LSP/vscode
    npm install
    npm run package
    code --install-extension mhs-lsp-*.vsix

Open a folder with Haskell files.  Errors show up when a file is opened or saved.
The folder must be trusted: in Restricted Mode VS Code does not start the
extension, since it runs a program.

The extension does not do syntax highlighting.  "Haskell Syntax Highlighting"
(`code --install-extension haskell.language-haskell`) does.  Do not also use
the "Haskell" extension (`haskell.haskell`): it starts another language
server, HLS, and both servers will report errors.

## Running programs

There is a **Run** link above `main`.  It saves the file and runs it with
`mhs -r` in a terminal, where the program can also read input.  The terminal
stays open when the program is done.  **MicroHs: Run** in the command palette
does the same for the file in the editor.

`mhs` runs in the source directory of the module: for module `A.B.C` in
`/x/y/A/B/C.hs` that is `/x/y`, so the modules it imports are found there.

## Settings

| Setting | |
|---|---|
| `mhs-lsp.path` | the server program; default `~/.mcabal/bin/mhs-lsp` if it exists, else `mhs-lsp` from the `PATH` |
| `mhs-lsp.compilerPath` | the `mhs` program for running; default `~/.mcabal/bin/mhs` if it exists, else `mhs` from the `PATH` |
| `mhs-lsp.checkOnChange` | check after every edit, not only on open and save |
| `mhs-lsp.librarySources` | directories with library sources, for go to definition of library names, e.g., `["~/MicroHs/lib"]` for `base` (a checkout of the same version) |
| `mhs-lsp.arguments` | more arguments, e.g., `["-isrc"]`, or `["-v"]` to log checks |
| `mhs-lsp.trace.server` | show the LSP messages in the output channel |

The server restarts when its settings change.  **MicroHs: Restart Language Server**
restarts it by hand.  Its output is in the **MicroHs Language Server**
output channel.
