# Instructions for coding agents

This is Elm, compiled by dotelm to .NET. There is no browser and no `Html`.

- Run `dotelm check --project .` after every change. The work is done when it says `OK`. The `dotelm` MCP server in
  `.mcp.json` has the same check as a tool, and is faster.
- Before you write a program, read `docs/programs.md`. It shows a whole one, with input, files, rules and settings, and
  says when a rule needs no more work. There is no other documentation on this computer to look for.
- Before using a library, see what it has: `dotelm inspect --project . look '{"module":"Terminal"}'`, or the `look` tool.
  Without a module it lists them all. Names from newer or older Elm packages may not exist here.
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
