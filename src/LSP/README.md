# mhs-lsp: a minimal language server for MicroHs

A sketch of a Language Server Protocol server built on the compiler's own
modules.  It speaks LSP over stdin/stdout and logs on stderr.

What it does:

* **Diagnostics** when a file is opened or saved, and also after every edit
  with `--on-change`.  The compiler stops at the first error, so a check
  gives at most one error.  An error in an imported module is shown in
  that module and at the `import` line.
* **Hover** shows the type and the definition site of a top level name in
  scope (`area`, `L.sortOn`, `|>`, `Shape`).
* **Go to definition** for the same names, also into the libraries when
  their sources can be found (see `--lib-source` below).
* **Completion** of top level names in scope, with their types.

Local variables are not known to hover, definition, or completion; see below.

## Files

| File | |
|---|---|
| `Main.hs` | the server: message loop, document store, LSP requests |
| `Check.hs` | the compiler interface: check a buffer, look up names |
| `Cabal.hs` | the source directories in a `.cabal` file |
| `Position.hs` | SLoc columns to/from LSP positions, identifier under cursor, file URIs |
| `Transport.hs` | `Content-Length` framing |
| `JSON.hs` | a small JSON parser and printer |

## Building and installing

`make install` builds `mhs-lsp` from `generated/mhs-lsp.c` and installs it
as `~/.mcabal/bin/mhs-lsp`, next to `mhs`.  `make preparedist` makes
`generated/mhs-lsp.c`.

To build it directly from the top of the repository:

    bin/mhs -i -imhs -isrc -ilib -ilib/libmhs LSP.Main -omhs-lsp

With GHC, `cabal build exe:mhs-lsp` builds it.  In a GHC build MD5
checksums are dummies, so the server does not notice when an imported
module changes on disk.

## Finding the libraries

The server finds `Prelude` etc. the same way `mhs` does:

* `MHSDIR` set: the sources in `$MHSDIR/lib`.  The first check compiles
  them, which takes a few seconds; after that they are cached in memory.
* The binary is in `<repo>/bin`: the sources in `<repo>/lib`, like an in-place `mhs`.
* The binary is in `~/.mcabal/bin`: the installed packages (or `$MHSPKG`).
  The packages must have been built by the same compiler version as the
  server (`src/MicroHs/Version.hs`).

`mhs.conf` is not read, so its `packageDbPath` is ignored.

Each open file adds its own source root to the search path: for module
`A.B.C` in `/x/y/A/B/C.hs` that is `/x/y`.

It also adds the `hs-source-dirs` of its package.  They are read from the
nearest `.cabal` file, in the directory of the file or above it, and they
are the ones `mhs` gets: `impl(mhs)` is true and `impl(ghc)` is false, a
flag has its default value, and `os(...)` is tested.  Of a conditional on
something else, e.g., `arch(...)`, both branches are used.  The directories
of all the components (libraries, executables, tests) are used, so a test
can import the modules of the library.  For MicroHs itself this
gives `mhs` and `src`, and not `ghc` or `hugs`.

Flags:

    --on-change   check after every edit, not only on open and save
    -v            log checks and timings on stderr
    -iPATH        add to the module search path (-i clears it)
    -aPATH        add to the package search path (-a clears it)
    -CR[PATH]     start from a saved compilation cache (.mhscache)
    --lib-source=PATH
                  add to the directories with package sources (may be repeated)
    --stdio       ignored; many clients pass it

The installed packages have no sources, so go to definition of a library
name needs `--lib-source`.  A package records each module's file relative to
the directory it was built in, e.g., `./Data/List.hs` for `base`, which is
built in `lib`.  The server looks for that file in the package's own
`packages/NAME-VERSION/src` directory, if there is one, and then in each
`--lib-source` directory.  For `base`, give the `lib` directory of a MicroHs
checkout of the same version.  For a package from Hackage, give the directory
of its `.cabal` file.

## Editors

Neovim (0.11 and later):

```lua
vim.lsp.config('mhs', { cmd = { 'mhs-lsp' }, filetypes = { 'haskell' }, root_markers = { '.git' } })
vim.lsp.enable('mhs')
```

Helix (`languages.toml`):

```toml
[language-server.mhs-lsp]
command = "mhs-lsp"

[[language]]
name = "haskell"
language-servers = ["mhs-lsp"]
```

Emacs (eglot):

```elisp
(add-to-list 'eglot-server-programs '(haskell-mode . ("mhs-lsp")))
```

VS Code: the extension in `vscode/`; see `vscode/README.md`.

## How it works

The server keeps one compilation `Cache` for its whole life, the way mhsi does.
To check a buffer, `Check.checkModule` does this:

1. It parses the text with `parse pTop`.
2. It drops any copy of the module from the cache, and everything that
   imports it.  A copy is there if some other module imported it from disk,
   and its instances would clash with the ones in the buffer.
3. It compiles the imports with `compileModuleCached`, one at a time, so the
   ones that succeed stay in the cache.
4. It type checks the buffer with `compileModuleP` and forces the result with
   `compileToCombinators`, since type errors are thrown lazily.  The
   resulting cache is thrown away, so the buffer is never cached.
5. It catches the exception and turns its `SLoc` into an LSP range.  The range
   ends at the end of the token.  Columns are converted from lexer columns
   (TAB stops at 1, 9, 17, ...) to UTF-16 code units.

On `didSave` it runs `validateCache`, which drops modules whose files
changed, and checks every open file again.

Hover, definition, and completion look names up in the `Symbols` (type and
value tables) from the last successful check of the file.  These are the same
tables that `:type` and `:find` use in mhsi.  The definition site is the
`SLoc` of the qualified identifier in the symbol table entry.  For a name from
a package, the package is found from the module name, and the file is looked
for in the package's sources, as described for `--lib-source`.

## Limitations

* At most one error per check: errors are exceptions.
* There are no warnings, since MicroHs has none.
* Checks run one at a time and block everything else.  `hReady` always
  returns `False` in MicroHs, so there is no way to skip checks while more
  edits are waiting.  That is why `--on-change` is off by default.
* An imported module is read from disk, even when it is open with unsaved
  changes.
* CPP, `.lhs`, and `-F` preprocessing are not applied to the buffer.  Imported
  modules get them as usual.
* Only `hs-source-dirs` is read from a `.cabal` file, and sections in braces
  are not understood.
* Hover, definition, and completion know nothing about local variables.
  Qualified names are completed as if they were unqualified.
* Ranges cover a single token.  An `SLoc` has no end position.
* File URIs are Unix style only, so it does not work on Windows yet.
  It is built and installed there, but it has not been tried.

## Next steps

* Locals and the type at a use site: record (use `SLoc`, resolved
  identifier, type) in `tLookupV` in `TypeCheck.hs`.  That is where a use
  and its definition meet.  It would serve hover, definition, and
  references.
* Document symbols (outline) from the parsed `EModule`; this is easy.
* More than one error: recover per top level binding group in the type
  checker.
* Debouncing: check in a separate thread, or implement `hReady`.
