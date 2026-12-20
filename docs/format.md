# Formatting with elm-format

`termacy-elm format` runs the pinned elm-format 0.8.8, so every Elm file has the layout people and models already know.
There are no style options.

- `termacy-elm format --project DIR` formats `src/`, `checks/` and `tests/`. Give single files as arguments instead.
- `--check` changes nothing, names the files that differ and exits 1.
- `--stdin` reads one file and writes it to standard output, for editors and agents.

The program is found the same way as z3: the `TERMACY_ELM_FORMAT` environment variable, the repository's
`tools/elm-format/`, the copy a publish places beside the tool, then `PATH`. Missing it says to run
`scripts/restore-elm-format.sh`.

A `foreign module`, or a file with a comment inside the module header's `exposing (..)`, is left as it is: elm-format cannot
read the former and elm-format 0.8.8 drops the latter comment.
A file that does not parse stays untouched and reports the compiler's own error. elm-format rewrites a file only when it
changes, so a file already in the layout is not touched.

## Conditions and standard Elm

`termacy-elm convert --to-comments` and `--from-comments` take the same files, `--project`, `--stdin` and `--check` arguments.
Conversion prefixes every physical condition line with `--@ `, including its original indentation and line ending; reversing
it restores the exact text. The comment form is standard Elm, not checked syntax. Compilation, proving and editor tools give
one notice per file explaining how to restore checked conditions.

Formatting protects each condition with a unique line-comment placeholder, runs elm-format, then restores the condition at
the formatted body's indentation. Its expression text is otherwise unchanged. Tests establish that elm-format 0.8.8 indents
body comments and inserts blank lines after custom types, so the public comment form is not used as an internal placeholder.
The restored file must keep the same meaning, compared with exposing and import order normalised, floating literals by
value, and each documentation comment still attached to the same definition; otherwise formatting leaves the original
untouched and says why.

Formatting in the language server is the `textDocument/formatting` request, and the MCP `format` tool is the same work with
a `text` or a `files` argument.

## Formatting the repository

`mise run format` formats every language in the repository with pinned tools, `vendor/` and build output excluded: Elm
(elm-format, above), F# (Fantomas), C# (CSharpier), Python (ruff) and shell (shfmt). `scripts/format.sh --check` does the
same without writing and exits 1 when a file is not formatted; `mise run check` runs that check. The tool versions and
licences are in `THIRD_PARTY_NOTICES.md`.
