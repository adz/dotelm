# 06a. Foreign modules, services and `main`

**Done.** [boundary.md](../../docs/boundary.md) describes it. `foreign module` is checked by the resolver (R010, R016), `Bootstrap.add` reads a library's folder,
`Library.load` its assembly, and `Build.run` makes a program with a `main`. `BoundaryTests.fs` has the cases, with a library written in F#
(`Things.fs`) that uses only public parts.

The earlier design generated contract assemblies, keys and resolvers. Attributes and one comparison of types do the same job with
far less, so it was dropped.
