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

## Visual Studio Code

Search for "Klassic" among the extensions, or install it from the
[Marketplace](https://marketplace.visualstudio.com/items?itemName=klassic.klassic).
It keeps itself up to date, and offers to install the compiler if there is none.

From a terminal,

```sh
klassic vscode
```

installs the extension of the same release into Visual Studio Code, VSCodium,
Cursor, Windsurf and Antigravity, whichever are there. For another editor made
from Visual Studio Code, name its command: `klassic vscode /opt/editor/bin/code`.
Run it again after `klassic upgrade`.

Besides what the server offers, the extension colors the source, has buttons
that run, debug and profile the file, and shows the `@test` functions of open
files in the view of tests. If it finds no compiler, it offers to install one. It
looks for `klassic` in your `PATH` and then in `~/.klassic/bin`; the setting
`klassic.path` names another place.

To make it from the source, run `npm ci && npm run package` in
`editors/vscode`.

## Debugging

`klassic dap` lets an editor stop a program, step through it and show its
variables, through the Debug Adapter Protocol. It builds the `.kl` file that the
editor names and runs it in `gdb` 14 or later with Python, or in `lldb-dap`,
which comes with LLVM and Xcode. `klassic dap --with lldb` chooses. A run-time
error stops the program as well; the call below `klassic.error` is where it
happened. [Debugging](../native/building.md#debugging) says what a debugger does
not show.

In Visual Studio Code, F5 debugs the file in the editor. A `launch.json` of the
type `klassic` can set `program`, `args`, `cwd` and `debugger`.

Neovim with `nvim-dap`:

```lua
local dap = require("dap")
dap.adapters.klassic = { type = "executable", command = "klassic", args = { "dap" } }
dap.configurations.klassic = {
  { type = "klassic", request = "launch", name = "Debug file", program = "${file}" },
}
```

Helix, in `languages.toml` under `[[language]]`:

```toml
[language.debugger]
name = "klassic"
transport = "stdio"
command = "klassic"
args = ["dap"]

[[language.debugger.templates]]
name = "file"
request = "launch"
completion = [{ name = "file", completion = "filename" }]
args = { program = "{0}" }
```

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
