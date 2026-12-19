# 06c. SQLite web app and determinism proof

**Needs:** 06b. **Read:** `AGENTS.md`, `docs/boundary.md`, `docs/plan.md`; public boundary examples only, not compiler
internals. **Own:** `examples/` web/library projects and public-boundary integration proofs. Tests first; check before commit.
No server, routing, HTML or database code belongs in compiler/runtime projects.

Implement ordinary Elm bidirectional paths with the documented two-parameter matcher/continuation builder, named `slash`,
and opaque uniform routes. Supply typed integer/string segments, escaping, full-path matching and link generation. Implement
Elm HTML escaping, a small Elm page app with at least two heterogeneous routes, a database mutation and subsequent read.
Generate and implement the SQLite foreign module and a third root family's WebServer handler/runner in F# over ASP.NET Core.
Parameterise SQL, bind only loopback, use temporary databases, and dispose listeners/connections/readers on every exit.

The host only preflights, supplies context and hands the root value to its interpreter. Include the F# registration and
ordinary Elm app from `boundary.md` as executable examples. The web app, its libraries, and a separate determinism-proof
project reference only public boundary APIs. Do not teach the compiler route argument positions or program record fields.

**Tests first / done**

- A single path value both matches `/customers/42` and builds that link; include a two-argument route in the same plain list.
  Full negative compile tests: wrong argument type, missing argument **at an href String use**, wrong handler arity/result.
  A partially applied link bound as a function is positively tested: banning it would weaken Elm compatibility.
- Match/build round trips including negative Int, encoded slash/space/Unicode, malformed escapes, extra segments, duplicate
  route priority and the chosen trailing-slash policy. HTML input containing quotes/angle brackets cannot inject markup.
- Actual loopback requests execute compiled Elm handlers and parameterised SQLite work; assert status, headers, response
  bytes and persisted rows. Missing customer/database errors become the specified Elm responses; cancellation disposes work.
- Remove SQLite or server handler even when reached only after a request: preflight fails before a socket bind or database
  open. Opaque route erasure must preserve handler types without reflection or unsafe runtime arity dispatch.
- Dedicated public-boundary determinism project runs one Task, message-program, cycle and web program twice with fresh equal
  contexts/scripts/seeds. Reset database contents between runs; compare output bytes, rows, random draws and ordered reports.
  Inject different native completion timing while preserving logical inputs. Also retain the real listener test.
- All five plan proofs pass, compiler name/reflection guards pass, and the original vendored checksums/core suite still pass.
  No new compiler/runtime source changes for this task; if needed, stop and correct the boundary design rather than add names.
