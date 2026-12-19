# Checker acceptance corpus

Tasks 04a–04j share these tests. Builders add edge cases, not replace these with tests generated from the checker.

## Independent oracle and notation

Pin the official **Elm 0.19.1** executable by version and executable checksum in the fixture tooling. In isolated temporary
projects, use the vendored package **sources**, unchanged, with their pinned dependencies. Save acceptance/rejection and the
reference compiler's error output; query unannotated exported values in `elm repl` to obtain inferred schemes. Normalize only
alpha names, qualified nominal identities, alias expansion and field order using an independent fixture normalizer. A
handwritten expected scheme must agree with that observation. Do not obtain goldens from `Infer`, its printer or its cache.
Ordinary tests consume checked-in fixture/oracle data and need neither Elm nor the network. A separate command reproduces
the oracle observations. Custom-operator fixtures run as an authorised elm/* test package, not as application code.

Our English errors intentionally differ from Elm's. The **language verdict and principal scheme** come from Elm; exact
Termacy diagnostic fields come from the specifications below. Elm reporting only its first error does not limit our error
count: run each independent bad obligation separately as well as combined. Package/kernel catalog diagnostics and target
representations are Termacy rules, not claims about the reference compiler.

`«text»` marks the primary range, after removing the guillemets. It denotes the entire marked text, exclusive end. Multiple
marks are numbered `«1:text»`, `«2:text»`. A fixture helper calculates expected UTF-16 offsets and code-point columns directly
from this marked string, independently of the compiler. Unless specified: file `M.elm`, header
`module M exposing (..)\n`, ordinary application context, LF, final LF. Table fragments use normal Elm layout (multiline
`let` / `case`), not semicolons. Bare expressions in a table become the body of `value = ...`. Each negative test asserts the
**entire** ordered diagnostic list, with no extra diagnostics, both text and JSON; positive tests assert no diagnostics **and** the exact schemes / identities below.

### Rendering contract

`TypeText` expands aliases, sorts record fields ordinally, prints arrows right-associatively and parentheses minimally.
Primitive types and `List` use their ordinary spellings; other nominal types use `Module.Type` (including `Maybe.Maybe` and
`Result.Result`). Ordinary variables are `a`, `b`, … in first-use order (skipping `r`, `s`, `t`); row-only variables are
`r`, `s`, `t`, then `r1`, `s1`, `t1`, …; constrained variables are `number`, `number1`, … (and likewise other constraints).
Extend ordinary names with numeric suffixes after the alphabet, never reusing an allocated name. Separate annotations do not
share variables. No solver-allocation numbers leak. Show a recursive equation with the cyclic variable named first.

Text, one line per diagnostic, final LF (empty list is empty string):

```text
M.elm:3:7: T001: expected Int; found Bool. Change this expression to match the expected type.
```

Append related locations as `  <path>:<line>:<column>: <message>\n`, in source order. Diagnostics sort by ordinal path,
start offset, code, then stable creation index at that location. The ID is `<path>:<start-offset>:<code>:<same-code-index>`,
with zero-based index local to that location. JSON is compact UTF-8 text, final LF, this exact property order:

```json
{"version":1,"diagnostics":[{"id":"M.elm:39:T001:0","code":"T001","path":"M.elm","range":{"start":{"offset":39,"line":3,"column":7},"end":{"offset":43,"line":3,"column":11}},"expected":"Int","found":"Bool","hint":"Change this expression to match the expected type.","related":[]}]}
```

The example range/ID describes `module M exposing (..)\nbad : Int\nbad = True\n`. Related JSON entries contain
`path`, `range`, `message` in that order. Unless specified, corpus errors have no related entries. For an imported-signature
mismatch, include one `Value declared here.` entry at that value's annotation/name, keyed internally by its value origin;
this is the origin-relocation fixture in S. JSON escaping is standard (no culture-sensitive numbers or optional null fields).
Empty JSON is `{"version":1,"diagnostics":[]}\n`.

Codes used here have these fixed hints:

| Code | Hint |
| --- | --- |
| R001 | Define the name or import it explicitly. |
| R002 | Expose the member from its defining module, or use its public API. |
| R003 | Qualify this name with its module. |
| R004 | Rename or remove the duplicate binding. |
| R005 | Supply the declared number of type arguments. |
| R006 | Use a custom type to break the alias cycle. |
| R007 | Put the annotation immediately before its matching definition. |
| R008 | Match every constructor argument. |
| R009 | Add parentheses to choose the grouping. |
| R010 | Move this declaration to an authorised library. |
| R011 | Use a supported port shape with a closed serialisable payload. |
| R012 | Use a record pattern instead. |
| R013 | Expose the alias name without (..). |
| R014 | Use a record for more than three values. |
| R015 | Remove the type variable, or use it in the alias. |
| R016 | Give only a type's name or a signature here, with records only as whole arguments. Elm code goes in an ordinary module beside this one. |
| T001 | Change this expression to match the expected type. |
| T002 | Break the self-application or use a custom recursive type. |
| T003 | Add the field or correct its name. |
| T004 | Use a smaller whole number, or a Float. |
| C001 | Add a branch for the missing pattern. |
| C002 | Remove this branch or make its pattern more specific. |
| G001 | Remove an import to break the module cycle. |
| G003 | Rename the module, or move its file. |
| G002 | Delay the recursive reference inside a function. |
| K001 | Add a reviewed signature for this authorised kernel reference. |
| K002 | Correct the signature catalog before checking sources. |

## A. Contracts and oracle seeds (04a)

- The complete `bad : Int; bad = «True»` fixture has exactly `T001`, expected `Int`, found `Bool`, no related entries; the
  JSON above is its complete golden. Positive counterpart `bad : Int; bad = 1` has exact scheme `Int`.
- `ident x = x` has `a -> a`. `one = 1` has `number`, not `Int`. `decimal = 1e0` has `Float`.
- Renderer-only tests cover Unicode before an error (`"😀"` occupies two UTF-16 units, one column), multiple paths, related
  origins, escaped field text, empty lists and two identical-looking but independently scoped type variables.
- Oracle probes also lock import collisions/default replacement, constrained-variable prefixes, annotated polymorphic
  recursion, delayed value recursion and record-update restrictions **before** implementing them. A disagreement with a
  language assertion here is a design defect: show the reference evidence and correct the assertion, never bless our output.

## R. Resolution, declarations and operators (04b)

Accepted:

| Program / setup | Exact assertion |
| --- | --- |
| `import List as L exposing (map)`; `f = L.map identity` | same canonical global as exposed `map`; after inference `(List a -> List a)` |
| import the same module with/without exposing twice | the same canonical value is not ambiguous |
| A and B expose different `x`; use `A.x`, `B.x`, or a local `x` | qualified identities, local wins; unused unqualified collision allowed |
| `type Box a = Box a`; `unbox (Box x) = x` | constructor scheme `a -> M.Box a`; later `unbox : M.Box a -> a` |
| `type alias User = { name : String, age : Int }` | value constructor `String -> Int -> { age : Int, name : String }`, **not** sorted argument order |
| `type alias Link = { next : Node }`; `type Node = Node (Maybe Link)` | legal alias/nominal recursion; no infinite alias expansion |
| `.x { y = "ok", x = True }` | later `Bool`; labels are not value lookups |
| `2 ^ 3 ^ 4`, `8 // 2 // 2`, `1 :: [] ++ []` | exact resolved trees: `2 ^ (3 ^ 4)`, `(8 // 2) // 2`, `1 :: ([] ++ [])` |
| import `(</>)`, `s`, `int` from `Url.Parser`; `route = s "customers" </> int` | `Url.Parser.Parser (Int -> a) a` after inference |

Rejected (fields are **Expected / Found**; hints from the code table):

| Fixture | Code | Expected / Found |
| --- | --- | --- |
| `bad = «missing»` | R001 | `value in scope` / `unknown value 'missing'` |
| after `import List as L`, `bad = «List.map» identity []` | R001 | `module qualifier in scope` / `unknown qualifier 'List'` |
| A exports opaque `Token`; `bad = «A.Token»` in a value expression | R002 | `exposed value` / `unexposed value 'A.Token'` |
| A exports opaque `Token`; `import A exposing («Token(..)»)` | R002 | `exposed constructors` / `opaque type 'A.Token'` |
| two distinct imports expose `x`; `bad = «x»` | R003 | `one value in scope` / `ambiguous value 'x': A.x, B.x` |
| `f x = let «x» = True in x` | R004 | `fresh local name` / `duplicate 'x'`; related argument: `First binding of 'x'.` |
| `f (x, «x») = x` | R004 | same as above; related first pattern binder |
| closed alias `User`; `f «(User name)» = name` | R012 | `union constructor pattern` / `record alias constructor 'User'` |
| closed alias `User`; header exposes `«User(..)»` | R013 | `custom union type` / `record alias 'User'` |
| `type alias Bad = «Maybe»` | R005 | `1 type argument` / `0 type arguments` |
| `type alias «Loop» = List Loop` | R006 | `nonrecursive type alias` / `Loop -> Loop` |
| `f : Int` followed by `«g» = 1` | R007 | `definition of 'f'` / `definition of 'g'` |
| `f (Just x «y») = x` | R008 | `1 constructor argument` / `2 constructor arguments` |
| `True == False «==» True` | R009 | `parenthesised operator chain` / `non-associative operators '==' and '=='` |
| `identity << identity «>>» identity` | R009 | `parenthesised operator chain` / `conflicting associativity for '<<' and '>>'` |
| application `«infix left 6 (<+>) = add»` plus a valid binary `add` | R010 | `ordinary application declaration` / `operator declaration` |
| `{ x = True, «x» = False }` | R004 | `unique field label` / `duplicate 'x'`; related first label |

Also test wrong type-variable arity (`f a`), unbound alias parameters, phantom custom parameters, mutually recursive aliases,
private package imports, missing exports, constructor-name collisions, non-record aliases without constructors, and tuple
arity >3. Store full diagnostic goldens for each added test. The parser accepts some of these forms deliberately; rejecting
here is not a parser workaround. Resolution-only tests assert constructor schemes and grouped trees without needing inference.

## I. Inference (04c)

Each row is a separate well-laid-out module; alias/helper declarations are included where used.

| Accepted definition | Exact inferred scheme |
| --- | --- |
| `compose f g x = f (g x)` | `(a -> b) -> (c -> a) -> c -> b` |
| `inc x = x + 1` | `number -> number` |
| `poly = let ident = identity identity in (ident True, ident "s")` | `(Bool, String)` |
| `capture x = let k y = x in (k True, k "s")` | `a -> (a, a)` |
| `pair = let (i, j) = (identity, identity) in (i True, j "s")` | `(Bool, String)` |
| `fields r = (r.x, r.y)` | `{ r | x : a, y : b } -> (a, b)` |
| `project = let get = .x in (get {x=True}, get {x="s", y=False})` | `(Bool, String)` |
| `set r x = { r | x = x }` | `{ r | x : a } -> a -> { r | x : a }` |
| `both x y = (x ++ y) < y` | `compappend -> compappend -> Bool` |
| `ordered xs = List.sort xs` | `List comparable -> List comparable` |
| `appendFunctions = [identity] ++ [identity]` | `List (a -> a)` |
| `eqFunctions = identity == identity` | `Bool` (runtime equality safety is not a checker restriction) |
| `choose p x = if p then Just x else Nothing` | `Bool -> a -> Maybe.Maybe a` |
| `n : Float`; `n = 1` | `Float` |
| `recur : a -> Bool`; `recur x = recur [x]` | `a -> Bool` (an annotation allows recursion at another type) |
| `restrict : Int -> Int`; `restrict x = x` | `Int -> Int`, not the more-general implementation scheme |
| `odd n = if n == 0 then False else even (n - 1)` and symmetric `even` | each `number -> Bool`, separate generalised uses afterwards |

Rejected:

| Fixture | Code | Expected / Found |
| --- | --- | --- |
| `bad : Int`; `bad = «True»` | T001 | `Int` / `Bool` |
| `bad = String.length «True»` | T001 | `String` / `Bool` |
| `bad : a -> a`; `bad x = «True»` | T001 | `a` / `Bool` |
| `self x = x «x»` | T002 | `finite type` / `a = a -> b` |
| `bad x = let y = x in (y True, y «"s"»)` | T001 | `Bool` / `String` |
| `bad = 1 + «"s"»` | T001 | `number` / `String` |
| `bad = compare «True» False` | T001 | `comparable` / `Bool` |
| `bad = List.sort [«{x=True}»]` | T001 | `comparable` / `{ x : Bool }` |
| `bad = [identity] ++ «"s"»` | T001 | `List (a -> a)` / `String` |
| `r = { x = True }`; `bad = { r | x = «"s"» }` | T001 | `Bool` / `String` |
| `r = { x = True }`; `bad = { r | «y» = False }` | T003 | `field 'y'` / `fields 'x'` |
| `need : { x : Bool } -> Bool`; `need r = r.x`; `bad = need «{x=True, y="s"}»` | T001 | `{ x : Bool }` / `{ x : Bool, y : String }` |
| `type Left = Left`; `type Right = Right`; `bad : Left`; `bad = «Right»` | T001 | `M.Left` / `M.Right` |
| `recur x = recur «[x]»`, without an annotation | T002 | `finite type` / `a = List a` |

Add solver tests for every constraint meet in both orders, incompatible rigid constraints, nested tuple/list comparability,
`compappend` list-element obligations, open/open rows with disjoint fields, row-tail occurs checks, and a shared row used both
as a tail and bare type variable. Exercise those also through source fixtures, not only private unifier tests. A false
annotation is not repaired by extra uses elsewhere. Reordering independent declarations cannot specialise a scheme.

## P. Patterns and recursion (04b / 04d)

Use `case x of` with indented branches. Accepted: `Nothing | Just True | Just False` (argument `Maybe Bool`);
`[] | _ :: _` (argument `List a`); tuple matrices covering all four Bool pairs; record parameters; a single-constructor
`Box x` parameter. Every successful function returning literal `0` here has result `number`, unless annotated.

| Negative match / binding | Primary | Code | Expected / Found |
| --- | --- | --- | --- |
| `case x of Just _ -> 0` | `x` | C001 | `exhaustive patterns` / `missing Nothing` |
| `case x of Nothing -> 0; Just True -> 0` | `x` | C001 | `exhaustive patterns` / `missing Just False` |
| `case x of [] -> 0; [_] -> 0` | `x` | C001 | `exhaustive patterns` / `missing _ :: _ :: _` |
| `case x of _ -> 0; Just _ -> 0` | `Just _` | C002 | `useful pattern` / `pattern already covered` |
| `case x of (True, _) -> 0; (False, _) -> 0; (_, True) -> 0` | `(_, True)` | C002 | same as above |
| `case x of 0 -> 0; 0 -> 0; _ -> 0` | second `0` | C002 | same as above |
| `f (Just x) = x` | `(Just x)` | C001 | `exhaustive patterns` / `missing Nothing` |
| `let Just x = Nothing in x` | `Just x` | C001 | same as above |
| `f : Float -> Bool`; body matches integer pattern `«0»` plus `_` | `0` | T001 | `Float` / `Int` |
| `«ones» = 1 :: ones` | `ones` | G002 | `acyclic eager bindings` / `ones -> ones` |

Also: string/char duplicates; nested `Result (Maybe Bool) (List Bool)`; alias patterns; redundant default after all constructors;
a constructor only partly covered in its fields; recursive types without unrolling forever; opaque imported types with only
catch-all patterns. A malformed pattern must not invent missing witnesses. Test a bad **body** beside a genuinely missing
pattern: both the body error and C001 survive. Test a finite union with 40 constructors and large tuple matrices.

Accepted delayed recursion: `type Stream = Stream (() -> Stream)`; `stream = Stream (\_ -> stream)` has `M.Stream`.
Direct and mutual recursive functions accept; eager self/mutual value cycles and recursive destructuring reject even with
annotations. For A imports B, B imports A: G001 at A's import `B`, expected `acyclic module imports`, found `A -> B -> A`,
related B's import: `Cycle continues here.` Independent cyclic SCCs each produce an error.

## B. Bootstrap (04e)

In addition to `kernel-types.md`'s mutation tests, assert these alias-expanded public schemes, variable names normalised:

```text
List.map : (a -> b) -> List a -> List b
Dict.get : comparable -> Dict.Dict comparable a -> Maybe.Maybe a
Array.indexedMap : (Int -> a -> b) -> Array.Array a -> Array.Array b
Bytes.Decode.loop : a -> (a -> Bytes.Decode.Decoder (Bytes.Decode.Step a b)) -> Bytes.Decode.Decoder b
Json.Decode.andThen : (a -> Json.Decode.Decoder b) -> Json.Decode.Decoder a -> Json.Decode.Decoder b
Random.step : Random.Generator a -> Random.Seed -> (a, Random.Seed)
Time.every : Float -> (Time.Posix -> a) -> Platform.Sub.Sub a
Http.task : { body : Http.Body, headers : List Http.Header, method : String, resolver : Http.Resolver a b, timeout : Maybe.Maybe Float, url : String } -> Platform.Task a b
```

An application `«effect module M where { command = X } exposing (..)»` is R010, expected `ordinary application module`, found
`effect module`. An unauthorised `«Elm.Kernel.Basics.add»` reference is R010, expected `public Elm value`, found `kernel value`.
A missing authorised signature is K001 at that reference, expected `catalog signature`, found its full qualified spelling.
Catalog load failures use K002 with a precise entry location and explicit expected/found (checked-in complete goldens).

A valid outgoing `port send : String -> Cmd msg` and incoming `port receive : (Int -> msg) -> Sub msg` accept. A valid application
`port module` with `type Choice = Choice` and `port send : «Choice -> Cmd msg»` rejects with R011, expected `closed serialisable port payload`, found `M.Choice`. An ordinary module's port rejects at the declaration with R011, expected `port module`, found
`ordinary module`. Ports are not inferred arbitrary external definitions.

## S. Whole answers, recovery, snapshots and protocol (04g–04j)

- In one module: `f : String -> Bool -> Int; f s b = 1`; `bad = f «1:True» «2:"s"»`; `other : Int; other = «3:False»`.
  Exactly three T001 errors, respectively String/Bool, Bool/String, Int/Bool. Reversing unrelated definitions or using warm
  snapshots changes neither fields nor canonical types (only intentionally moved ranges).
- `broken = «missing»`; `use = broken True`; `other = String.length «False»`: exactly R001 and T001 String/Bool, no extra
  error at `use`, and no published interface. Add a separate good `case` with a missing branch: its C001 must still appear.
- Module A fails an unannotated export; B uses it and has its own `bad : Int; bad = «True»`; C is independent and also wrong.
  Return A's root diagnostics plus B's and C's independent T001s; no false unknown-export/type errors at blocked uses.
- Task 04h retains intact declarations beside syntax errors: damaged binding uses are poisoned, while an intact Int/Bool
  annotation still produces its exact T001 beside the original P001. No partial module publishes a successful interface.
- Good -> bad -> good versions must match a cold check each time; add/remove modules, imports and exports, alias-body changes,
  constructor-set/order changes and operator-precedence changes. Private-only edits keep canonical interface bytes equal;
  public constructor/alias/constraint/record-constructor-order changes do not. Alpha-renaming only must compare equal.
- A -> B -> C import chain plus unrelated D: edit A privately => A only; alter A's exported type => A and B; C only if B's
  interface changes. A failed A invalidates affected users even if its last good public bytes matched. Verify actual work
  counters as well as answers. Do not recheck a whole project just to manufacture the counters.
- Two old snapshots used concurrently, interleaved edits, cancelled clients and repeated version numbers cannot mutate a
  published reply. Rename/move an exported declaration without changing its scheme: an importer error's related location
  must point at the new source. Full text/JSON equality with a cold check is mandatory, excluding statistics/version only.
- Protocol rejects malformed requests as request errors without changing the snapshot. Type errors are successful protocol
  replies carrying diagnostic data, not process crashes. Stream multiple requests through one process, then one-shot check;
  exact diagnostics and exact scheme query results agree. Measure task 04j's workload without substituting a toy project.
