# Instructions for coding agents

This is Elm, compiled by dotelm to .NET. There is no browser.

- Run `dotelm check --project .` after every change. When it says `OK`, run it once more: it then tells which rules
  are missing. The `dotelm` MCP server in `.mcp.json` has the same check as a tool.
- Add `--fix` when it tells of missing lines (L001, L002). It writes the signatures and the `needs` lines, such as
  `needs Control`, which say what a function can do to the world outside.
- Before you use a library, see what it has and which package it is in: `dotelm docs Modbus`. A module can only be
  imported when `elm.json` lists its package, which `dotelm install dotelm/modbus` does.
- For settings, let `main` take a record: `main : Settings -> Task String ()`. `dotelm run` fills it from
  `settings.json`, or from environment variables such as `SETTING_TCP_PORT` for `tcpPort`.
- Put decisions in modules that only calculate. Keep `Task` in `Main`, or a rule about them cannot be proved.
- State what must hold: `requires` for what callers must pass, `ensures` for every result, and a function that returns
  `Bool` in `checks/` for anything else. Tests are in `tests/`.
- Never remove or weaken a rule, check or test to make the check pass. If one looks wrong, say so and stop.
- When the check says that no rule or test notices a change, ask what must be true there, and write that as a rule. Take
  it from what the program is for, never from what the code does now: a rule that repeats the code proves nothing. If you
  can't tell what must be true, ask the user.

## This is a control program

- `src/Tank.elm` is the logic: from the inputs and the remembered state to the outputs, once every scan.
- `docs/control.md` is the guide: read it before the first change to `src/Main.elm`. `docs/modbus.md` is about devices.
- For equipment of your own, choose `limit` from its slowest normal answer. The 50 ms of the example suit a pretend tank.
- Do not change `Tank.safe`, `every` or `limit` in `src/Main.elm`, or a rule about safety, unless a person asked for it.
- Give each state machine a module of its own that knows nothing of the others. A root module gives them commands and
  reads how they are, in one scan. A rule about several machines belongs in the root.
- Start with one loop. Ask a slow device from the logic with `Control.ask`. `Jobs` is for more loops and work beside them.
- The computer can lose its power after any scan, and the equipment may keep the last outputs. Ask of every combination of
  outputs: is it still safe if nobody changes it any more? If not, forbid it with an `ensures`, for example that a tank
  is never heated and drained together.
- `plant/` is the .NET code that talks to the equipment. It has no decisions in it.

## Documentation

All of it is in `docs/`, for reading and searching:

- `docs/control.md`: the guide to control programs. `docs/modbus.md`: devices that speak Modbus.
- `docs/messages.md`: a grammar for the messages of another protocol.
- `docs/library/`: a page for each module that you can use, with every type, description and example, such as
  `docs/library/Dict.md`. `docs/library/README.md` lists them.
- `docs/language.md`: what the language accepts and exactly what it means, such as how large an `Int` gets.
- `docs/deriving.md`: code that a library writes for a type, such as reading and writing it as JSON.
- `docs/grammar.md`: the whole syntax as a grammar, for when a file doesn't parse.
- `docs/checks.md`: rules, with `requires`, `ensures` and `invariant`, and what each answer of a check rests on.
- `docs/test.md`: tests, also with random values and snapshots.
- `docs/codes.md`: what each error code means. `docs/mutate.md`: finding what no rule or test notices.

From the command line, `dotelm docs` lists the modules, `dotelm docs Dict` gives the names and types of one,
`dotelm docs Dict.update` all about one name, and `dotelm docs --search "String -> Maybe Int"` finds one. The project's
own modules are there too. Look before you use a name: those of newer or older Elm packages may not exist here.
