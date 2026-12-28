# Debugging Elm source

Set breakpoints in your Elm files with a .NET debugger, and read Elm source locations when a program faults.
For example, open [the shop solution](../examples/shop), set a breakpoint in an Elm function called by its C# or F#
project, and launch that project under the debugger. Use the whole path of the Elm file when setting the breakpoint.

## Keep the sources available

- **The debug symbols are in the assembly itself,** in every kind of build. There is no PDB file to copy.
- **The Elm sources have to stay** at the paths that are recorded in the assembly.
- **Whole paths are recorded,** which editors need for breakpoints. With `--short-paths`, equal sources give equal bytes
  in any folder instead. The MSBuild targets do that when `ContinuousIntegrationBuild` is true.
- **A source that you changed after the build** no longer fits: its checksum is that of the text that was compiled.

## Breakpoints and stepping

- **A breakpoint** can stand at every expression. Set by the file's whole path, it was tried with netcoredbg.
- **Arguments and names** of the source are shown with their values. What the compiler made for itself has no name.
- **Code stays optimised,** also while you debug. So a step can skip lines, a small function may be missing from the
  stack, and a name that .NET has optimised away has no value.

## Faults

`dotelm run` and finished programs say a fault in one line, with its place and the functions that led there, and end
with exit code 3. With a debugger attached the exception itself is thrown. The rest of this section is for a host of
your own, which gets the exception.

An `ElmFault` names its exact origin before the ordinary .NET stack trace: the path, line and definition in Elm.
This origin is not an extra stack frame. Surviving frames also have source locations, including callbacks called from
C# or from the task interpreter. Other exception types show only surviving physical frames, as in optimised C#.

Symbol generation and compatibility tests are described in [dev-docs/debugging.md](../dev-docs/debugging.md).
