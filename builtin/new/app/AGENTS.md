# Instructions for coding agents

This is Elm, compiled by dotelm to .NET. There is no browser and no `Html`.

- Run `dotelm check --project .` after every change. The work is done when it says `OK`. The `dotelm` MCP server in
  `.mcp.json` has the same check as a tool, and is faster.
- Before you write a program, read `docs/programs.md`.
- Before you use a library, see what it has: `dotelm docs Terminal`.
- For settings, let `main` take a record: `main : Settings -> Task String ()`. `dotelm run` fills it from
  `settings.json`, or from environment variables such as `SETTING_TCP_PORT` for `tcpPort`.
- Put decisions in modules that only calculate. Keep `Task` in `Main`, or a rule about them cannot be proved.
- A rule that is `tested but not proved` is done: go on. One that was `not checked` needs a test.
- State what must hold: `requires` for what callers must pass, `ensures` for every result, and a function that returns
  `Bool` in `checks/` for anything else. Tests are in `tests/`.
- Never remove or weaken a rule, check or test to make the check pass. If one looks wrong, say so and stop.
- When the check says that no rule or test notices a change, ask what must be true there, and write that as a rule. Take
  it from what the program is for, never from what the code does now: a rule that repeats the code proves nothing. If you
  can't tell what must be true, ask the user.

## Documentation

All of it is in `docs/`, for reading and searching:

- `docs/programs.md`: a whole program, with input, files, rules and settings, and when a rule needs no more work.
- `docs/library/`: a page for each module that you can use, with every type, description and example, such as
  `docs/library/Dict.md`. `docs/library/README.md` lists them.
- `docs/language.md`: what the language accepts and exactly what it means, such as how large an `Int` gets.
- `docs/checks.md`: rules, with `requires`, `ensures` and `invariant`, and what each answer of a check rests on.
- `docs/test.md`: tests, also with random values and snapshots.
- `docs/codes.md`: what each error code means. `docs/mutate.md`: finding what no rule or test notices.

From the command line, `dotelm docs` lists the modules, `dotelm docs Dict` gives the names and types of one,
`dotelm docs Dict.update` all about one name, and `dotelm docs --search "String -> Maybe Int"` finds one. The project's
own modules are there too. Look before you use a name: those of newer or older Elm packages may not exist here.
