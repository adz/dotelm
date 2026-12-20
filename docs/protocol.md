# Talking to a running compiler

`termacy-elm serve --project DIR --pipe NAME` keeps a compiler running. It answers on a named pipe: one JSON request on a
line, one JSON reply on a line, in UTF-8. `termacy-elm check --pipe` and `termacy-elm build --pipe`, and the native client that
speaks for them, send one `check` or `buildProject` request; the compiler reads the project, finds what changed and returns the
finished text. The `edit` and `build` operations below are the wire form behind them, and what other tools use.

Below, `>` is a request and `<` its reply. The tests run this conversation from the top and compare every reply in full.

A new compiler has checked the libraries and has no sources:

```text
> {"protocol":1,"op":"status"}
< {"protocol":1,"version":0,"sources":[]}
```

An edit gives the next version number and whole files. The first edit gives every file of the application. `reloadCatalog`
also reads the libraries again. The reply has every error in the project, not only new ones. Each diagnostic carries the
offending source line as `source`, so a reader does not have to look the range up. `types` covers the modules this
edit reached, and `work` names the modules each stage ran on:

```text
> {"protocol":1,"op":"edit","version":1,"reloadCatalog":false,"edits":[{"op":"replace","package":"app","module":"Prices","path":"src/Prices.elm","text":"module Prices exposing (..)\ntotal = List.sum\n"},{"op":"replace","package":"app","module":"Main","path":"src/Main.elm","text":"module Main exposing (..)\nimport Prices\nshown = Prices.total [ 1, 2.5 ]\n"}]}
< {"protocol":1,"version":1,"diagnostics":[],"types":["Main.shown : Float","Prices.total : List number -> number"],"work":{"parsed":["Main","Prices"],"resolved":["Main","Prices"],"inferred":["Main","Prices"],"coverage":["Main","Prices"]}}
```

An edit that breaks something:

```text
> {"protocol":1,"op":"edit","version":2,"reloadCatalog":false,"edits":[{"op":"replace","package":"app","module":"Main","path":"src/Main.elm","text":"module Main exposing (..)\nimport Prices\nshown = Prices.total \"12\"\n"}]}
< {"protocol":1,"version":2,"diagnostics":[{"id":"src/Main.elm:61:T001:0","code":"T001","path":"src/Main.elm","range":{"start":{"offset":61,"line":3,"column":22},"end":{"offset":65,"line":3,"column":26}},"expected":"List number","found":"String","hint":"Change this expression to match the expected type.","related":[{"path":"src/Prices.elm","range":{"start":{"offset":28,"line":2,"column":1},"end":{"offset":33,"line":2,"column":6}},"message":"Value declared here."}],"source":"shown = Prices.total \"12\""}],"types":[],"work":{"parsed":["Main"],"resolved":["Main"],"inferred":["Main"],"coverage":["Main"]}}
```

The version must be one more than the compiler's. If it is not, another client has edited since: ask for the status again and
send the difference. A refused request changes nothing:

```text
> {"protocol":1,"op":"edit","version":2,"reloadCatalog":false,"edits":[]}
< {"protocol":1,"requestError":{"code":"Q003","message":"Stale version."}}
```

`Q001` is invalid JSON or a missing field, `Q002` an unsupported protocol version, `Q003` a stale version, `Q004` a library
that does not load, and `Q005` a project whose files cannot be read or that has none.

`check` asks for the project as it is on disk. Its request carries only `project`; the compiler reads `src/*.elm` itself, reads
only the files whose size or last-write time changed, and replies with `diagnostics`, `types`, `work` and the finished `text`
(what `termacy-elm` prints for `--format text`). `buildProject` does the same, then builds and loads a development image like
`build`; it also takes `name`, `main` and `roots`. Neither carries a `version`: the compiler owns the difference between its
sources and the files, so it cannot be stale.

Removing a module:

```text
> {"protocol":1,"op":"edit","version":3,"reloadCatalog":false,"edits":[{"op":"remove","package":"app","module":"Main"}]}
< {"protocol":1,"version":3,"diagnostics":[],"types":[],"work":{"parsed":[],"resolved":[],"inferred":[],"coverage":[]}}
> {"protocol":1,"op":"status"}
< {"protocol":1,"version":3,"sources":[{"package":"app","module":"Prices","path":"src/Prices.elm","digest":"53ce5a8f30b3c13dabd60baa4d54e1eb2063cc21bd9bead915bd8c15dc298c9f"}]}
```

A build checks the sources, makes a development image, loads it and starts it before replying. It takes the same `edits` as
`edit`, plus `name` (the entry assembly), `main` (a value to run, or null for a library image) and `roots` (the exposed values
other .NET code calls, or null for every application value). The reply adds `lowered` and `compiled` to `work`, and a `build`
object:

```text
{"protocol":1,"op":"build","version":4,"reloadCatalog":false,"edits":[],"name":"Program","main":null,"roots":["Prices.total"]}
{"protocol":1,"version":4,"diagnostics":[],"types":[],"work":{"parsed":[],"resolved":[],"inferred":[],"coverage":[],"lowered":["..."],"compiled":["..."]},"build":{"loaded":true,"errors":[]}}
```

The first build lowers and compiles every module the roots reach; after that, `lowered` and `compiled` name only the modules the
edit changed. When the code has errors, or the new image cannot start, `loaded` is false and the last good image stays in place.
