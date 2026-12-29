---
id: decision-1
title: Names and scope of derived code
date: '2026-12-29T13:50:04Z'
status: proposed
---
## Context

<!-- SECTION:CONTEXT:BEGIN -->
A line `deriving Json` makes new functions in a module, and nothing in the source shows their names. Haskell, Rust and Scala fill in a function of a type class or trait, whose name is known already. Elm has no type classes, so new names have to appear, as with ppx_deriving in OCaml.

What happens today, tried in a project:

| Case | Today |
| --- | --- |
| the module has a function `lineToJson` of its own | refused, R004, with both places |
| the module has a constructor `Ok` of its own | the derived code means that one, and is refused with T001 |
| the module uses `Json.Decode`, which only the derived code imports | accepted: the import leaks into the module |
| `import Json as J` and `deriving J` | refused, D001: the line needs the full name |
<!-- SECTION:CONTEXT:END -->

## Decision

<!-- SECTION:DECISION:BEGIN -->
Proposed, not agreed:

1. **Names show where they come from.** Every derived name begins with the type and ends with the library: `lineFromJson`, `lineToJson`, `lineProblemsJson`. The compiler refuses a library that writes another name, and says which form it expected.
2. **A name that exists is refused,** as today. Derived code never replaces a function silently, and a function never replaces derived code silently. Whoever wants a version of their own writes it and leaves the library out of the line.
3. **Derived code has a scope of its own.** It sees its own imports, the type with its fields and cases, and what is derived for other types. It does not see the names of the module, so a constructor `Ok` there changes nothing.
4. **Nothing leaks.** The module gets the derived names and no imports.
5. **The editor leads there.** Go to definition on `lineFromJson` opens the derived code, and pointing at `Json` in the line lists the names.
<!-- SECTION:DECISION:END -->

## Consequences

<!-- SECTION:CONSEQUENCES:BEGIN -->
- `lineFrom`, which makes a value of a type with a rule, is not about JSON. It needs another home.
- `lineProblems` becomes `lineProblemsJson`.
- An error in derived code can no longer come from a name in the module.
- Still to settle: two libraries that write the same name (the ending makes that rare, but not two libraries with the same last word), a handwritten `lineToJson` used by the derived code of a type that contains a `Line`, and that renaming a field changes the JSON without a warning.
<!-- SECTION:CONSEQUENCES:END -->

## Alternatives

<!-- SECTION:ALTERNATIVES:BEGIN -->
- **Name the functions in the line:** `deriving Json (lineFromJson, lineToJson)`. Easy to search for, and more to write for each type.
- **A namespace for each type,** `Line.fromJson`. It is new syntax, and `Line.` already means a module in Elm.
- **Type classes,** as in Haskell. A large addition to the language, and no longer Elm.
<!-- SECTION:ALTERNATIVES:END -->

