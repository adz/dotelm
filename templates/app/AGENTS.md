# Instructions for coding agents

This is Elm, compiled by dotelm to .NET. There is no browser.

- Run `dotelm test --project .` after every change. The work is done when it compiles and every test passes.
- Before you finish, run `dotelm test --project . --fix`. It writes the signatures and the `needs` lines that are missing.
  `needs FileSystem` says what a function can do to the world outside; `docs/language.md` has the details.
- Before you write a program, read `docs/programs.md`.
- Before you use a library, see what it has and which package it is in: `dotelm docs FileSystem`. A module can only be
  imported when `elm.json` lists its package, which `dotelm install dotelm/filesystem` does.
- For settings, let `main` take a record: `main : Settings -> Task String ()`. `dotelm run` fills it from
  `settings.json`, or from environment variables such as `SETTING_TCP_PORT` for `tcpPort`.
- Put decisions in modules that only calculate, and keep `Task` in `Main`. Tests are in `tests/`.
- Never remove or weaken a test to make it pass. If one looks wrong, say so and stop.

## Documentation

All of it is in `docs/`, for reading and searching:

- `docs/programs.md`: a whole program, with input, files, tests and settings.
- `docs/web.md`: pages, forms and JSON over HTTP.
- `docs/library/`: a page for each module that you can use, with every type, description and example, such as
  `docs/library/Dict.md`. `docs/library/README.md` lists them.
- `docs/language.md`: what the language accepts and exactly what it means, such as how large an `Int` gets.
- `docs/deriving.md`: code that a library writes for a type, such as reading and writing it as JSON.
- `docs/grammar.md`: the whole syntax as a grammar, for when a file doesn't parse.
- `docs/test.md`: tests, also with random values and snapshots.
- `docs/checks.md`: rules, with `requires`, `ensures` and `invariant`.
- `docs/codes.md`: what each error code means. `docs/mutate.md`: finding what no test notices.

From the command line, `dotelm docs` lists the modules, `dotelm docs Dict` gives the names and types of one,
`dotelm docs Dict.update` all about one name, and `dotelm docs --search "String -> Maybe Int"` finds one. The project's
own modules are there too. Look before you use a name: those of newer or older Elm packages may not exist here.
