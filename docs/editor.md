# Editors

`termacy-elm language-server` speaks the Language Server Protocol over standard input and output, for editors and for coding
agents that use one. It works on the project around the first file opened: the nearest folder with an `elm.json`. Give
`--project DIR` to choose, and `--library DIR` for each library with a .NET side.

| It does | Notes |
| --- | --- |
| Errors while typing | For every file of the project. A module that imports a broken one is told nothing until that one is right. |
| Hover | The type and the documentation. Away from a name, the type of the whole expression. |
| Go to definition | Into the libraries too. |
| References | In the application's own files. |
| Outlines, and search in the project | |
| Rename | Values, types, constructors and local names. It is refused when another name would come to mean something else. |
| Completion | What is in scope, what a module offers after its dot, and a record's fields, also in an unfinished file. |

It does not format, because the compiler does not keep the layout of a file. It does not rename fields or modules.

Messages are handled one at a time, so an answer is about the latest text and never about a mix of two versions. What is open
in the editor counts, not what is saved.

## Neovim (0.11 or later)

```lua
vim.filetype.add({ extension = { elm = "elm" } })
vim.lsp.config("termacy-elm", { cmd = { "termacy-elm", "language-server" }, filetypes = { "elm" }, root_markers = { "elm.json" } })
vim.lsp.enable("termacy-elm")
```

## Helix

In `languages.toml`:

```toml
[language-server.termacy-elm]
command = "termacy-elm"
args = ["language-server"]

[[language]]
name = "elm"
language-servers = ["termacy-elm"]
```

## VS Code

VS Code starts language servers only from extensions, and there is none for this compiler yet.
