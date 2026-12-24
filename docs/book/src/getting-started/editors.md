# Editors

`klassic lsp` serves editors through the Language Server Protocol. An editor
that speaks it can

- show errors and warnings while you type, the same ones `klassic check`
  prints,
- show the type of a name and the comment above its declaration,
- show the parameters of a function while you write a call, and the types of
  variables that are written without one,
- go to the declaration of a name, also in another file or in the standard
  library,
- find every use of a name in the folder, and give it another name,
- complete names, imports, and what can follow a `.`; a name of a module that is
  not imported yet brings its import along,
- offer a fix for some errors and warnings: a missing import, a misspelled name,
  the cases a `match` lacks, an import or a variable that nothing uses,
- list what a file declares, or look for a declaration in the whole folder, and
- lay the file out like `klassic fmt`.

The editor starts the server itself. It needs to know the command,
`klassic lsp`, and that `.kl` files are Klassic.

Neovim 0.11 or later, in `init.lua`:

```lua
vim.filetype.add({ extension = { kl = "klassic" } })
vim.lsp.config("klassic", { cmd = { "klassic", "lsp" }, filetypes = { "klassic" } })
vim.lsp.enable("klassic")
```

Helix, in `languages.toml`:

```toml
[language-server.klassic]
command = "klassic"
args = ["lsp"]

[[language]]
name = "klassic"
scope = "source.klassic"
file-types = ["kl"]
comment-token = "//"
language-servers = ["klassic"]
```

For Visual Studio Code there is an extension, which also colors the source and
adds a button that runs the file. Each
[release](https://github.com/klassic/klassic/releases) after v0.10.0 has it as
`klassic-vscode.vsix`:

```sh
code --install-extension klassic-vscode.vsix
```

To make it from the source, run `npm ci && npm run package` in
`editors/vscode`. If `klassic` is not in your `PATH`, set `klassic.path`.

## Changing a name

A name is changed in every `.kl` file of the open folder that means the same
thing by it: the declaration, its uses, imports, named arguments, `p.copy(x = 1)`
and the methods of instances. Another field or variable that is spelled alike
stays as it is.

Before anything is written, the server compiles the files as they would be. It
refuses the change, and says where, if a file would no longer compile or if a
name would mean something else, for example because a parameter of the new name
is in between. It also refuses if it cannot tell what a use belongs to, as `p.x`
in `def f(p) = p.x`. A type for `p` helps.

Constructors and records print their names, so a program that prints one shows
the new name.
