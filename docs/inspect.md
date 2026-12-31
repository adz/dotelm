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
| `prove` | `rule`, or `why`, or none | One Bool rule as text; [why the rules of a definition are not proved](checks.md#why-a-rule-is-not-proved); or all exposed Bool rules under `checks/` and `tests/` |
| `test` | `test`, `count`, `seed` (optional) | Whether the Elm tests passed, and what did not ([test.md](test.md)) |
| `mutate` | `count`, `seed` (optional) | Code changes caught by conditions, and missed changes |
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

| Way | For |
| --- | --- |
| `dotelm inspect --project DIR TOOL ARGUMENTS` | one question; `--format` is `text` or `json` |
| `dotelm mcp --project DIR` | an agent that asks again and again: MCP over standard input and output, with one JSON-RPC message on each line |

Both have the same tools and JSON arguments. In a search with `look`, `by` is `name` or `type`.

## Effects and limits

- **`run` does nothing to the world.** A `Task` comes back as a description and is not carried out. Nothing is written
  to the project, and nothing stays between two calls.
- **A mistake in an expression** gets an ordinary compiler error, with its place in that expression.
- **A large answer** is cut, and says how large it was.
- **`format` with `files`** changes those files. With `text` it writes nothing.
- **Time, memory and output are limited,** and an expression cannot see your environment. An endless loop, deep
  recursion or a huge list gives an error, and the server goes on. The same holds for `prove`.
- **The .NET side of a library is trusted,** and can get around these limits. Do not load one that you don't trust.

Host implementation details are in [dev-docs/inspect.md](../dev-docs/inspect.md).
