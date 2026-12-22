# Editors

`klassic lsp` serves editors through the Language Server Protocol. An editor
that speaks it can

- show errors and warnings while you type, the same ones `klassic check`
  prints,
- show the type of a name and the comment above its declaration,
- go to the declaration of a name, also in another file of the program,
- complete names, imports, and what can follow a `.`,
- list what a file declares, and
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

Modules are read from disk, so a change to one shows up in the files that
import it once it is saved.
