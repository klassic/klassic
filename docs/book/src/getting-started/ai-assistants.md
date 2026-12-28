# AI Assistants

An assistant that writes Klassic needs to know the language as it is now, and to
find its own mistakes. The `klassic` command gives it both. There are plugins for
Claude Code, Codex and Antigravity; every other assistant can use the commands
below, or the server `klassic mcp`.

[Install Klassic](./install.md) first: the plugins run the `klassic` of your
`PATH`.

## Claude Code

```bash
claude plugin marketplace add klassic/klassic
claude plugin install klassic@klassic
```

Besides the tools, Claude Code sees the mistakes in a `.kl` file right after each
edit, from the [language server](./editors.md).

## Codex

```bash
codex plugin marketplace add klassic/klassic
codex plugin add klassic@klassic
```

## Antigravity

```bash
git clone --depth 1 https://github.com/klassic/klassic
agy plugin install ./klassic/plugins/klassic
```

## Other assistants

`klassic mcp` is a server for the Model Context Protocol, over standard input and
output. Most assistants take it in this form:

```json
{
  "mcpServers": {
    "klassic": { "command": "klassic", "args": ["mcp"] }
  }
}
```

| Tool | What it does |
| --- | --- |
| `docs` | shows the guide or a module, or searches the library |
| `check` | reports mistakes in files or in a piece of source, and how to fix them |
| `fix` | makes the changes that leave no doubt, lays the files out, reports the rest |
| `run` | builds and runs a file or a piece of source, with a limit of time |
| `test` | runs `@test` functions |
| `rename` | changes a name in the whole project |

`run` and `test` execute programs with your rights, like a command in the terminal
does. An assistant that asks before it uses a tool should ask before these.

Without a server, a few lines in the file that your assistant reads, such as
`AGENTS.md`, do as well:

```text
This project is written in Klassic (.kl). Run `klassic guide` before writing any.
Look functions up with `klassic doc --search "words"` and `klassic doc --brief
std.list`. After each edit run `klassic check --fix FILE`, then `klassic test`.
```

## Without Klassic at hand

An assistant that can read web pages but not run `klassic` finds the language on one page at
[llms.txt](https://klassic.github.io/klassic/llms.txt), with links to the declarations of
each module of the library. They describe the newest state of the sources.

## The commands behind it

They are of use to people and scripts as well.

| Command | |
| --- | --- |
| `klassic guide` | the language in one page, for those who know others |
| `klassic doc` | the modules of the standard library |
| `klassic doc --brief std.list` | the declarations of a module with their types, one on a line |
| `klassic doc --brief builtins` | what needs no import, with a sentence about each |
| `klassic doc --search "sort by"` | the declarations and modules that fit the words best; `unique elements` finds `distinct` |
| `klassic check --fix src` | adds missing imports, corrects misspelled names, reports the rest |
| `klassic check --json src` | problems as data |
| `klassic rename main.kl:3 old new` | gives what `old` means in line 3 another name everywhere |

They come out of the compiler itself, so they describe the version that is
installed.

`check --json` prints one object. Lines and columns count from 1:

```json
{"files":1,"problems":[{"file":"a.kl","line":2,"column":9,"endLine":2,"endColumn":14,
"severity":"error","message":"undefined variable `totla`; did you mean `total`?",
"excerpt":"...","fixes":[{"title":"Change it to `total`","sure":true,
"edits":[{"line":2,"column":9,"endLine":2,"endColumn":14,"text":"total"}]}]}]}
```

A fix is `sure` if `--fix` would make it. Its edits belong together.
