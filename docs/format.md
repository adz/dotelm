# Formatting

`dotelm format` gives every Elm file the one standard layout. Ordinary Elm gets the layout of elm-format 0.8.8, which
people and models already know. `do`, holes, texts with values, `needs`, conditions and foreign modules have a layout too.
There are no style options, and nothing to install.

- `dotelm format --project DIR` formats `src/`, `checks/` and `tests/`. Give files or folders as arguments
  instead. In a folder, `elm-stuff` and `node_modules` are left alone.
- `--check` changes nothing, names the files that differ and exits 1.
- `--stdin` reads one file and writes it to standard output, for editors and agents.

What stands on one line stays on one line, and what is divided gets a line for each part. So a new line after the first
item of a list is enough to divide the list.

A new text is written only when it means the same as the old one: the same definitions, every comment, and each
documentation comment still at the same definition. Otherwise the file stays as it is, and the command says why. That
happens when a comment stands at a rare place, such as between two parameters. A file that does not parse stays untouched
too, and gets the compiler's own error.

In documentation comments, only the empty lines round headings and `@docs` change. elm-format also rewrites their
Markdown and the code in them; `dotelm format` leaves those as they were written.

## Conditions and standard Elm

`dotelm convert --to-comments` and `--from-comments` take the same files, `--project`, `--stdin` and `--check` arguments.
Conversion prefixes every physical condition line with `--@ `, including its original indentation and line ending; reversing
it restores the exact text. The comment form is standard Elm, not checked syntax. Compilation, proving and editor tools give
one notice per file explaining how to restore checked conditions.

Formatting in the language server is the `textDocument/formatting` request, and the MCP `format` tool is the same work with
a `text` or a `files` argument.

## Formatting the repository

`mise run format` formats every language in the repository with pinned tools, `vendor/` and build output excluded: Elm
(`dotelm format`), F# (Fantomas), C# (CSharpier), Python (ruff) and shell (shfmt). `scripts/format.sh --check` does the
same without writing and exits 1 when a file is not formatted; `mise run check` runs that check. The tool versions and
licences are in `THIRD_PARTY_NOTICES.md`.
