# Inspection host

The user-facing tools and safety limits are in [inspect.md](../docs/inspect.md).

MCP and the one-shot CLI use one implementation. Tool descriptions are short because each description costs an agent
tokens in every session. Standard input and output carry one UTF-8 JSON-RPC message per line, with no other output.

Evaluation happens in a separate process with limits on time, memory and output, without the user's environment.
An endless loop, deep recursion or huge list ends with a diagnostic and leaves the server working. Only code compiled
from Elm, and libraries selected when the project started, can run. Project text is data; a library's .NET side is
trusted and may escape. This is not a sandbox for untrusted .NET libraries.

`run` performs no effects, writes nothing and retains no state between calls. It returns descriptions of effects.
Expression diagnostics refer to positions in the submitted expression, never a generated name. Large answers are cut
with their real size. `format` with `files` writes project files; `format` with `text` works in memory only.
