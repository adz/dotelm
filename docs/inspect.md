# Looking inside and running parts of a project

Use `inspect` to find declarations, ask who uses them, or evaluate Elm expressions without running effects.
For example, from this repository:

```bash
dotelm inspect --project examples/contracts run '{"module":"Counter","expressions":["increment 4"]}'
```

The answer includes the value `5` with type `Int`. Private names in the selected module are available too.

## Choose a tool

| Tool | Arguments | Answers |
| --- | --- | --- |
| `look` | `module`, or `query` and `by`, or none | Modules, also those of libraries; declarations, types, docs and invariants; search |
| `uses` | `module`, `name`, and `to` (optional), or none | What a function uses, who uses it, and what a change would affect ([below](#before-changing-a-function)) |
| `run` | `module`, `expressions` | Expressions evaluated in the module's scope and shown as Elm values |
| `check` | none | Whether the program is right: types, rules and tests in one report, and what no rule or test would notice |
| `prove` | `rule`, or none | One Bool rule as text, or all exposed Bool rules under `checks/` and `tests/` |
| `test` | `test`, `count`, `seed` (optional) | Whether the Elm tests passed, and what did not ([test.md](test.md)) |
| `mutate` | `count`, `seed`, `full` (optional) | Code changes caught by conditions, missed changes and prover bugs |
| `format` | `text`, or `files` | Formatted text, or files formatted in place with the changed paths |

## Before changing a function

`uses` with a `module` and a `name` tells, for the code as it is now:

- `type`, `path` and `line`, and in `references` every place that names it, as
  `src/Main.elm:14:28`;
- `conditions`: what it `requires` and `ensures`, if it says so;
- `uses` and `usedBy`: the functions it uses itself, and those that use it, with their types;
- `affects`: every function that can behave differently when it changes, also through others;
- `effects`: what it can do to the world outside, also through others;
- `rules` and `tests`: those that get to it. Whether they would notice a mistake is another question, which `mutate`
  answers.

With `to`, such as `"to":"Main.openValve"`, it gives the shortest way from the first function to the other, or `null`
if there is none. Without arguments, it lists the functions that no rule and no test gets to.

Every list has its real `count` and at most 40 `items`. While the code has errors, `incomplete` says so instead of
giving an answer about older code.

## Searches and other programs

For `look` searches, `by` is `name` or `type`.
The one-shot command takes the tool name and its JSON arguments. The optional `--format` selects `text` or `json`.
To let an agent call these tools repeatedly, start `dotelm mcp --project DIR`. It serves
MCP over standard input and output: one UTF-8 JSON-RPC message per line, with nothing else on the output.
Both interfaces use the same tools and JSON arguments.

## Effects and limits

`run` is pure. Effects come back as descriptions and are never performed. Nothing is written to the project and no
state stays between calls. An invalid expression gets an ordinary compiler error with positions in that expression,
not in generated code. A large answer is cut with its real size.

`format` with `files` formats those files in place. With `text`, it formats in memory and writes nothing.

Evaluation has time, memory and output limits and runs without your environment. An endless loop, deep recursion or
huge list gets a diagnostic and leaves the server working. `prove` uses the same protected checker as the CLI, so a
project cannot hang or kill the server. Only compiled Elm and libraries selected at startup can run. A library's .NET
side is trusted and may escape these protections; do not load an untrusted one.

Host implementation details are in [dev-docs/inspect.md](../dev-docs/inspect.md).
