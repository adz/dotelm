# Formatting

`dotelm format` gives every Elm file the one standard layout. Ordinary Elm gets the layout of elm-format 0.8.8, which
people and models already know. `do`, holes, texts with values, `needs`, conditions and foreign modules have a layout
too. There are no style options, and nothing to install.

| Command | What it does |
| --- | --- |
| `dotelm format --project DIR` | formats `src/`, `checks/` and `tests/` |
| `dotelm format FILE or DIR ...` | formats these. In a folder, `elm-stuff` and `node_modules` are left alone |
| with `--check` | changes nothing, names the files that differ and exits 1 |
| `dotelm format --stdin` | reads one file and writes it to standard output, for editors and agents |

What stands on one line stays on one line, and what is divided gets a line for each part. So a new line after the first
item of a list is enough to divide the list.

A new text is written only when it means the same as the old one:

- the same definitions
- every comment
- each documentation comment still at the same definition

Otherwise the file stays as it is, and the command says why. That happens when a comment stands at a rare place, such as
between two parameters. A file that does not parse stays untouched too, and gets the compiler's own error.

In documentation comments, only the empty lines round headings and `@docs` change. elm-format also rewrites their
Markdown and the code in them; `dotelm format` leaves those as they were written.

## Conditions and standard Elm

Conditions can be turned into comments, so that other Elm tools can read the file:

| Command | What it does |
| --- | --- |
| `dotelm convert --to-comments` | puts `--@ ` before every line of a condition |
| `dotelm convert --from-comments` | gives back exactly the text there was |

- Both take files, `--project`, `--stdin` and `--check`, as `format` does.
- **Conditions in comments are not checked.** Every command gives a notice for such a file (N001), which says how to
  turn them back.

## In other tools

- An editor formats with the request `textDocument/formatting` ([editor.md](editor.md)).
- An agent uses the MCP tool `format`, with a `text` or with `files` ([inspect.md](inspect.md)).

## Formatting the repository

`mise run format` formats every language in dotelm's own repository, apart from `vendor/` and what a build makes:

| Language | Tool |
| --- | --- |
| Elm | `dotelm format` |
| F# | Fantomas |
| C# | CSharpier |
| Python | ruff |
| Shell | shfmt |

`scripts/format.sh --check` writes nothing, and exits 1 when a file is not formatted. `mise run check` runs it too. The
versions and licences of the tools are in `THIRD_PARTY_NOTICES.md`.
