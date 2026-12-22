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

Visual Studio Code only starts language servers through an extension, and
there is none for Klassic yet.

Modules are read from disk, so a change to one shows up in the files that
import it once it is saved.
