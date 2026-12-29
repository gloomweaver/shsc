# Editors

`shsc lsp` is a language server. It gives VS Code, Neovim and other editors:

- the type of anything on hover, with its documentation and where it comes from: for the
  library, for packages, for your own `-- |` comments and for functions of C headers
- type hints in the text for definitions without a signature, `<-` and lambdas
- errors while you type; the rest of the file keeps working while a part is broken
- go to definition and to the type's definition, also into the library
- from a name of `import C` to its Haskell type and comment, and from there to the C code; see [c.md](c.md)
- uses, rename across files, outline, search for names in the project
- completion, with documentation, which also offers what is not imported yet and imports it; see [Imports](#imports)
- the types of a function's arguments while you write a call
- the advice of `shsc lint` while you type, with quick fixes
- formatting in the style of `shsc fmt` (the one of Ormolu), also on every save if you want
- all of this also for C headers, see [c.md](c.md)
- quick fixes: add a type signature, import a name, correct a spelling

Modules are looked for next to the file, in the folder its module name implies, in
the `hs-source-dirs` of the nearest `.cabal` file, and in folders given with `-iDIR`.
In a project with a `shsc.yaml` also in its packages, once `shsc install` has fetched them.

A file belongs to the project of the nearest `shsc.yaml` above it. This does not depend on
what the editor has open: it may be the project, a folder in it, or one with several projects.
Changes to other files on disk are noticed after a second.

## Imports

A name that is not in scope is offered while you type, and accepting it adds the import.
For a name that is there already, the quick fix does the same: `Import forM_ from
Control.Monad`, one for each module that has it, the most likely one first.

- Names come from the standard library, your own modules and the packages in `shsc.yaml`.
  A module that imports the file you are in is left out, as that would be a circle.
- `Map.lookup`, `L.sortOn` or `T.pack` without the import gives `import Data.Map qualified
  as Map`, or `import qualified` if that is how the file does it.
- `RL.initWindow` gives `import C "raylib.h" as RL`, if the project has a C library whose
  header is called something like that. This is only a quick fix.
- An import of the same module gets the name added to its list. Everything goes where
  `shsc fmt` would put it.

## Setup

The editor starts `shsc lsp`, so install shsc first: see the [README](../README.md#install).
Install the extension or plugin again when shsc gets a new version.

### VS Code

Download `shsc.vsix` from the
[latest release](https://github.com/gloomweaver/shsc/releases/latest), then:

```bash
code --install-extension shsc.vsix
```

When shsc is on another machine, such as a VM, open the folder there with Microsoft's
"Remote - SSH" extension, and install `shsc.vsix` from a terminal in that window.

The setting `shsc.path` names another `shsc`. "shsc: Restart Language Server" starts
it again after an update.

To format whenever a file is saved, add this to the settings. A file with a syntax
error stays as it is; the log of the language server says why.

```json
"[haskell]": { "editor.formatOnSave": true }
```

`editors/vscode/test/links.js` tries the mouse on names in a real VS Code; the usage is at
its top.

`editors/vscode/pack.sh` builds the extension from a checkout; it needs Node, pnpm and
Python 3.11. The compiler itself needs none of them. Where there is no `shsc`, the extension says how to install it.

### Neovim

It needs version 0.11 or later and no plugins. Copy `editors/nvim/shsc.lua` to
`~/.config/nvim/plugin/`. It is in the archive of each release as
`nvim/shsc.lua`, and Homebrew puts it here:

```bash
mkdir -p ~/.config/nvim/plugin && cp "$(brew --prefix)/share/shsc/nvim/shsc.lua" ~/.config/nvim/plugin/
```

| Keys | |
| --- | --- |
| `K` | type and comment |
| `gd`, `grr` | definition, uses |
| `gD`, `gri` | for C: the header, the code of the function |
| `grn`, `gra` | rename, quick fix |
| `gO` | outline |
| `<C-n>`, `<C-y>` | select and accept a completion |
| `<leader>f` | format the file |
| `<leader>h` | type hints on or off |
| `<C-s>` | while typing: the types of a function's arguments |
| `grx` | add the signature shown above a definition (Neovim 0.12) |

It does what the extension for VS Code does. Settings go in `init.lua`: `vim.g.shsc_path`
names another `shsc`, and `vim.g.shsc_source_dirs = { "gen" }` more folders with modules.

To format whenever a file is saved, put `vim.g.shsc_format_on_save = true` in `init.lua`.

### Others

Start `shsc lsp` for Haskell files; it speaks over stdin and stdout.
