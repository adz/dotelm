# Resident compiler wire protocol

For starting a resident compiler and checking a project, see [protocol.md](../docs/protocol.md).

The named pipe carries one UTF-8 JSON request per line and one JSON reply per line. The native client behind the CLI
sends `check` or `buildProject`; `edit` and `build` expose the underlying operations to other tools.
The tests run the edit conversation below from the top and compare every reply in full.

The objects below are wrapped for reading. Compact each object onto one line before sending it.

## Status and edits

A new compiler has checked its libraries and has no sources. Request:

```json
{"protocol":1,"op":"status"}
```

Reply:

```json
{"protocol":1,"version":0,"sources":[]}
```

An edit supplies the next version and whole files. The first edit gives every application file. `reloadCatalog` also
reads the libraries again. Request:

```json
{
  "protocol":1,"op":"edit","version":1,"reloadCatalog":false,
  "edits":[
    {"op":"replace","package":"app","module":"Prices","path":"src/Prices.elm",
     "text":"module Prices exposing (..)\ntotal = List.sum\n"},
    {"op":"replace","package":"app","module":"Main","path":"src/Main.elm",
     "text":"module Main exposing (..)\nimport Prices\nshown = Prices.total [ 1, 2.5 ]\n"}
  ]
}
```

Reply:

```json
{
  "protocol":1,"version":1,"diagnostics":[],
  "types":["Main.shown : Float","Prices.total : List number -> number"],
  "work":{"parsed":["Main","Prices"],"resolved":["Main","Prices"],
          "inferred":["Main","Prices"],"coverage":["Main","Prices"]}
}
```

The reply has every project error, not only new ones. `source` carries the offending line so readers need not look up
its range. `types` covers reached modules; `work` names the modules each stage ran on. An edit that breaks a type:

```json
{
  "protocol":1,"op":"edit","version":2,"reloadCatalog":false,
  "edits":[{"op":"replace","package":"app","module":"Main","path":"src/Main.elm",
            "text":"module Main exposing (..)\nimport Prices\nshown = Prices.total \"12\"\n"}]
}
```

Reply:

```json
{
  "protocol":1,"version":2,
  "diagnostics":[{
    "id":"src/Main.elm:61:T001:0","code":"T001","path":"src/Main.elm",
    "range":{"start":{"offset":61,"line":3,"column":22},"end":{"offset":65,"line":3,"column":26}},
    "expected":"List number","found":"String","hint":"Change this expression to match the expected type.",
    "related":[{"path":"src/Prices.elm",
                "range":{"start":{"offset":28,"line":2,"column":1},"end":{"offset":33,"line":2,"column":6}},
                "message":"Value declared here."}],
    "source":"shown = Prices.total \"12\""
  }],
  "types":[],"work":{"parsed":["Main"],"resolved":["Main"],"inferred":["Main"],"coverage":["Main"]}
}
```

The version must be one more than the compiler's. On a stale version, ask for status and resend the difference.
A refused request changes nothing. Request:

```json
{"protocol":1,"op":"edit","version":2,"reloadCatalog":false,"edits":[]}
```

Reply:

```json
{"protocol":1,"requestError":{"code":"S003","message":"Stale version."}}
```

Request errors use `S` codes; see [codes.md](../docs/codes.md).

## Removing a module

Request:

```json
{
  "protocol":1,"op":"edit","version":3,"reloadCatalog":false,
  "edits":[{"op":"remove","package":"app","module":"Main"}]
}
```

Reply:

```json
{
  "protocol":1,"version":3,"diagnostics":[],"types":[],
  "work":{"parsed":[],"resolved":[],"inferred":[],"coverage":[]}
}
```

The status afterwards. Request:

```json
{"protocol":1,"op":"status"}
```

Reply:

```json
{"protocol":1,"version":3,"sources":[{"package":"app","module":"Prices","path":"src/Prices.elm"}]}
```

## Disk-backed requests

`check` takes only `project`, a full path made absolute in the client's folder. The compiler reads `src/*.elm`, reading
only files whose size or last-write time changed. It returns `diagnostics`, `types`, `work` and finished `text`,
as printed by the CLI's text format. `buildProject` does the same, then builds and loads a development image.
It also takes `name`, `main` and `roots`. Neither request carries `version`.
The compiler owns the difference between disk and its sources, so it cannot be stale.

## Development images

`build` takes the same edits as `edit`, plus `name` (entry assembly), `main` (value to run, or null for a library) and
`roots` (exposed values called by .NET, or null for every application value). For example, after version 3 an empty edit
at version 4 could use assembly name `Program`, null `main` and the root `Prices.total`.

It checks sources, makes a development image, loads and starts it before replying. The reply adds `lowered` and
`compiled` module arrays to `work`, plus a `build` object with `loaded` and `errors`. A successful build reports
`loaded` true and an empty error array. The first build lowers and compiles every module reached by the roots; later
builds list only modules changed by the edit. Source errors or an image that cannot start set `loaded` false and leave
the last good image in place.
