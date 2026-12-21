# MSBuild and linked images

The public interop guide is [dotnet.md](../docs/dotnet.md); it lists generated names and callable representations.

`build/DotElm.targets` recompiles Elm only when a source, a library or the compiler changes.
The assembly name comes from the `ElmProject` folder's name. Elm errors are MSBuild errors.
The .NET side of each library is an ordinary project or assembly reference.

With `ElmMain` set, the targets compile a runnable image. The host calls `Host.Run(new Image(), services)` directly, so
the linker sees generated code and foreign-library calls. The compiler must be built in the same configuration before
publishing the host. `ElmDotnet` can select a different dotnet executable, including a resource-limiting wrapper.

`Host.Load(Stream)` and compiler/editor hot loading require managed .NET. Native publishing must link the Elm assembly
ahead of time. Native faults keep their explicit source location; inlining can shorten optional diagnostic stack names.
