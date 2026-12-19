# 06c. A web app with SQLite

**Done.** [examples/web](../../examples/web/README.md) has the libraries, the app, a host and the tests. The tests use only public parts of the
compiler and the libraries, and the compiler did not change for them, apart from `Build.program`, which the command line uses as well.

- One path value matches `/customers/42` and makes it; wrong links and handlers do not compile.
- Requests run against a list and against a real address, with rows in a real SQLite file.
- A missing database is reported before anything listens.
- Equal runs give equal answers and rows. `BoundaryTests.fs` does the same for a task, a program with messages and a fixed cycle.
