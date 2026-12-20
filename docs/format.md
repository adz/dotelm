# Formatting with elm-format

`termacy-elm format` runs the pinned elm-format 0.8.8, so every Elm file has the layout people and models already know.
There are no style options.

- `termacy-elm format --project DIR` formats `src/`, `checks/` and `tests/`. Give single files as arguments instead.
- `--check` changes nothing, names the files that differ and exits 1.
- `--stdin` reads one file and writes it to standard output, for editors and agents.

The program is found the same way as z3: the `TERMACY_ELM_FORMAT` environment variable, the repository's
`tools/elm-format/`, the copy a publish places beside the tool, then `PATH`. Missing it says to run
`scripts/restore-elm-format.sh`.

Two kinds of file are never given to elm-format, and are left as they are: a `foreign module` (our addition, which
elm-format cannot read), and a file with a comment inside the module header's `exposing (..)` (which elm-format 0.8.8 drops).
A file that does not parse stays untouched and reports the compiler's own error. elm-format rewrites a file only when it
changes, so a file already in the layout is not touched.

Formatting in the language server is the `textDocument/formatting` request, and the MCP `format` tool is the same work with
a `text` or a `files` argument.
