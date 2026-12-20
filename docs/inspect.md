# Looking inside and running parts of a project

`termacy-elm mcp --project DIR` serves the tools below as an MCP server over standard input and output: one JSON-RPC
message per line, UTF-8, nothing else on the output. `termacy-elm inspect --project DIR [--format text|json] TOOL [JSON]`
runs one tool as a command, with the same JSON arguments the MCP tools take. Both use one implementation.

The tools are few, and their descriptions are short, because each costs an agent tokens in every session:

| Tool | Arguments | Answers |
| --- | --- | --- |
| `look` | `module`, or `query` with `by` `name`/`type`, or none | Modules; one module's declarations with types, docs and which are `Rule` invariants; search by name or type |
| `uses` | `module`, `name` | Who uses a declaration, what its module imports and uses, and what a change to it would affect |
| `run` | `module`, `expressions` | Each expression evaluated in the module's scope, private names included, shown as Elm shows it |
| `check` | none | The compiler's errors now |
| `prove` | `rule`, or none | One Bool rule given as text, or every exposed Bool rule under `checks/` and `tests/`. Runs in the same protected checker as the CLI, so no project can hang or kill the server |
| `format` | `text`, or `files` | One Elm text formatted with elm-format; or the project's files formatted in place, with the changed paths |

`run` is pure. Effects come back as a description and are never performed. Nothing is written to the project, and no state
stays between calls. A wrong expression is an ordinary compiler error, with positions inside the expression and never a
generated name. A large answer is cut with its real size. `format` is the one tool that writes: a `files` argument formats
those files in place, while a `text` argument formats in memory and writes nothing.

Evaluation happens in a separate process with a limit on time, memory and output, and without the user's environment. An
endless loop, deep recursion or huge list ends with a clear message and leaves the server working. Only code compiled from
Elm, and the libraries the project was started with, can run. Text that comes from the project is data; a library's .NET
side is trusted and may escape.
