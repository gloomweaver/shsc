# Editors

`shsc lsp` is a language server. It gives VS Code, Neovim and other editors:

- the type of anything on hover, with its documentation and where it comes from: for the
  library, for packages, for your own `-- |` comments and for functions of C headers
- type hints in the text for definitions without a signature, `<-` and lambdas
- errors while you type; the rest of the file keeps working while a part is broken
- go to definition and to the type's definition, also into the library
- from a name of `import C` to its Haskell type and comment, and from there to the C code; see [c.md](c.md)
- uses, rename across files, outline, search for names in the project
- completion, which also adds missing imports
- the types of a function's arguments while you write a call
- the advice of `shsc lint` while you type, with quick fixes
- formatting in the style of `shsc fmt` (the one of Ormolu), also on every save if you want
- all of this also for C headers, see [c.md](c.md)
- quick fixes: add a type signature, import a name, correct a spelling

Modules are looked for next to the file, in the folder its module name implies, in
the `hs-source-dirs` of the nearest `.cabal` file, and in folders given with `-iDIR`.
In a project with a `shsc.yaml` also in its packages, once `shsc install` has fetched them.

## Where to edit

The compiler runs in the `haskell2-dev` VM and nothing runs on the Mac. So let the
editor work on files inside the VM; then the paths in both places are the same.

### VS Code

1. On the Mac, install Microsoft's "Remote - SSH" extension.
2. Choose "Remote-SSH: Connect to Host..." and enter `haskell2-dev@orb`.
3. Open a folder of the VM, such as `~/ghs`.
4. In that window open a terminal and install the extension into the VM:

   ```bash
   code --install-extension ~/shsc.vsix
   ```

The setting `shsc.path` names another `shsc`. "shsc: Restart Language Server" starts
it again after an update.

To format whenever a file is saved, add this to the settings. A file with a syntax
error stays as it is; the log of the language server says why.

```json
"[haskell]": { "editor.formatOnSave": true }
```

`editors/vscode/test/links.js` tries the mouse on names in a real VS Code; the usage is at
its top.

Each release on GitHub has the extension as `shsc.vsix`. `editors/vscode/pack.sh`
builds it from a checkout; it needs Node, pnpm and Python 3.11. The compiler itself
needs none of them. Where there is no `shsc`, the extension says how to install it.

### Neovim

Neovim runs in the VM, in any terminal on the Mac:

```bash
orb -m haskell2-dev nvim
```

It needs version 0.11 or later and no plugins. Copy `editors/nvim/shsc.lua` to
`~/.config/nvim/plugin/` in the VM.

| Keys | |
| --- | --- |
| `K` | type and comment |
| `gd`, `grr` | definition, uses |
| `gD`, `gri` | for C: the header, the code of the function |
| `grn`, `gra` | rename, quick fix |
| `gO` | outline |
| `<C-y>` | accept a completion |
| `<leader>f` | format the file |
| `<leader>h` | type hints on or off |

To format whenever a file is saved, put `vim.g.shsc_format_on_save = true` in `init.lua`.

### Others

Start `shsc lsp` for Haskell files; it speaks over stdin and stdout.
