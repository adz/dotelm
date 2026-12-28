# Debugging Elm source

Set breakpoints in your Elm files with a .NET debugger, and read Elm source locations when a program faults.
For example, open [the shop solution](../examples/shop), set a breakpoint in an Elm function called by its C# or F#
project, and launch that project under the debugger. Use the whole path of the Elm file when setting the breakpoint.

## Keep the sources available

Assemblies include their portable debug symbols; there is no separate PDB file to copy. Copying or loading an assembly
keeps its symbols. Release builds, development builds and the MSBuild targets all include them.

Keep the original Elm sources at the paths recorded in the assembly. The CLI and MSBuild targets normally record whole
paths, which editors use for breakpoints. The build option `--short-paths` instead makes equal sources produce equal
bytes in different folders. The MSBuild targets select it when `ContinuousIntegrationBuild` is true. Source checksums
refer to the source snapshot that was compiled, not a later edit on disk.

## Breakpoints and stepping

Executable expressions have source locations. Arguments, source bindings and closure arguments have names; generated
temporaries do not. A breakpoint set by a file's whole path has been checked with netcoredbg and shows arguments.

Code stays optimised. Stepping can skip lines, an inlined function may have no stack frame, and a local removed by the
JIT has no value to show. Debugging does not disable inlining.

## Faults

`dotelm run` and finished programs say a fault in one line, with its place and the functions that led there, and end
with exit code 3. With a debugger attached the exception itself is thrown. The rest of this section is for a host of your
own, which gets the exception.

An `ElmFault` names its exact origin before the ordinary .NET stack trace: the path, line and definition in Elm.
This origin is not an extra stack frame. Surviving frames also have source locations, including callbacks called from
C# or from the task interpreter. Other exception types show only surviving physical frames, as in optimised C#.

Symbol generation and compatibility tests are described in [dev-docs/debugging.md](../dev-docs/debugging.md).
