# The .NET boundary

Milestone 5 runs serially: [06a](tasks/06a-foreign.md) → [06b](tasks/06b-interpreters.md) →
[06c](tasks/06c-web-proof.md), after milestone 4. This protocol is generic; all examples below are libraries, not compiler
features. Library runtime code may be F# or C#; `Termacy.Elm.Runtime` itself remains C#.

## Declarations and generated contracts

Only a package explicitly listed as a foreign-library input may contain `foreign module`. Neither its directory, publisher
spelling nor an application header grants authority. Dependencies remain pinned. Such a module contains imports, opaque
`type`/`effect type` declarations without constructors, aliases and bodyless value signatures. No ordinary value bodies,
ports or legacy-manager headers; Elm wrappers belong in an ordinary companion module. Applications use unchanged Elm.

An alias-expanded, fully saturated **outer result** with an effect-type head makes a signature an operation. Strip only its
outer function arrows to find that result; a callback argument is not another operation. An opaque non-effect result is an
ordinary foreign function. Returning a record/list containing effects is ordinary pure construction. Reject unsaturated
types and unconstrained result variables proposed as operations; do not search arbitrary nested types for a familiar name.
Any authorised library may add operations returning an imported effect type, without changing its owner or interpreter.

For each module generate a contract assembly, typed registration keys, ordinary foreign interface, operation interface,
inert request classes, export facade and link manifest. Use `core.md`'s mapping, including record classes, not
`obj[]`, JSON or CLR reflection as an FFI. Generic signatures become generic methods, preserving the constraints .NET can state. Callbacks are `Fn<A,B>`, including nested curried functions. Generate checked adapters for convenient .NET
multi-argument methods and callback construction; adapters preserve evaluation order.

Opaque types are nominal generated wrappers. A library's separate implementation binding declares a typed native carrier
and produces typed pack/unpack adapters; no public arbitrary-object constructor. Validate its CLR metadata at build time.
A foreign decimal wrapper and a different library's decimal wrapper remain different Elm types even if both carry
`System.Decimal`. An incorrect implementation signature fails the .NET build. A null, invalid Rune or otherwise invalid
value supplied by trusted .NET code produces a boundary fault, not undefined generated IL.

Operation keys contain package/version, module, value identity and canonical scheme/ABI bytes; effect-family keys contain
the declaring type identity/arity and ABI. Compare canonical bytes, not just digests. A signature change cannot silently
reuse an old handler. Private representation changes affect the ABI key, not necessarily the checking fingerprint.

## Generic effects without reflection

Consider this library (three separate source modules):

```elm
foreign module Flow exposing (Task, succeed, andThen)
effect type Task x a
succeed : a -> Task x a
andThen : (a -> Task x b) -> Task x a -> Task x b
```

```elm
foreign module Clock exposing (now)
import Flow exposing (Task)
now : Task x Int
```

```elm
foreign module RandomSource exposing (next)
import Flow exposing (Task)
next : Task x Int
```

These do not redeclare vendored `Task`: `Flow.Task` is a distinct nominal family. Compatibility with the vendored family is
specified below, not an equation between unrelated types.

Calling an operation builds its request and arguments; **it never calls a handler**. Applying only some arguments
builds an ordinary closure. A generated `Flow.Task<X,A>` wraps a typed request of that same type. All effect wrappers also
implement the common runnable entry. The runtime's conceptual protocol is:

- `Request<T>.Dispatch(Resolver) -> Meaning<T>`;
- `Meaning<T>` is a nominal, family-labelled base for a library-owned meaning;
- `Resolver.Get(HandlerKey<H>) -> H` uses a sealed typed key and ordinary interface casts;
- generated dispatch calls the exact interface method, including its generic arguments, directly.

For example `NowRequest<X>.Dispatch` calls `Clock.IOperations.Now<X>(resolver)`. It does **not** inspect a
`System.Type`, invoke a delegate dynamically or discover a closed generic method. The generated operation interface for
chaining has the following shape (argument order here is effect parameters first, then remaining scheme parameters):

```fsharp
abstract AndThen<'X,'A,'B> :
    Fn<'A, Flow.Task<'X,'B>> * Flow.Task<'X,'A> * Resolver
        -> Meaning<Flow.Task<'X,'B>>
```

The library defines `TaskMeaning<X,A> : Meaning<Flow.Task<X,A>>`, containing its own `TaskPlan<X,A>`. No runtime HKT,
existential cast of an unknown callback, or compiler knowledge of success/error parameter positions is needed. The generic
method has the callback's real `A` and `B`. A plan's heterogeneous continuation frames implement typed virtual steps; the
library's iterative driver never recursively resolves an entire description. Meanings from a different family are rejected
as an ABI violation; they are not interchangeable object payloads.

Here is the library author's F# using its own plan helpers. These helpers construct success, bind and deferred-I/O plans;
`defer`'s callback runs only in the interpreter. Generated dispatch provides the `Resolver`:

```fsharp
type FlowHandler() =
    interface Flow.IOperations with
        member _.Succeed<'X,'A>(value, r) =
            TaskPlans.succeed value
        member _.AndThen<'X,'A,'B>(continuation, source, r) =
            TaskPlans.bind r continuation source

type ClockHandler() =
    interface Clock.IOperations with
        member _.Now<'X>(r) =
            TaskPlans.defer (fun context ->
                System.Threading.Tasks.ValueTask<Result<'X,int64>>(
                    Ok (context.Clock.UtcMilliseconds())))

type RandomHandler() =
    interface RandomSource.IOperations with
        member _.Next<'X>(r) =
            TaskPlans.defer (fun context ->
                System.Threading.Tasks.ValueTask<Result<'X,int64>>(
                    Ok (context.Random.NextInt64())))
```

`TaskPlans.bind` stores the typed source and continuation, not a recursively evaluated result. On success its driver applies
the Elm continuation, then schedules the returned description. Errors bypass success
continuations. These plan helpers and the runner live in the **library**, never in the compiler/runtime protocol.

An app author writes ordinary Elm:

```elm
module Main exposing (main)
import Flow as Task exposing (Task)
import Clock
import RandomSource

main : Task String (Int, Int)
main =
    Clock.now
        |> Task.andThen (\time ->
            RandomSource.next
                |> Task.andThen (\sample -> Task.succeed (time, sample)))
```

The .NET author registers implementations and the library's generated runner interface, preflights, then creates the image:

```fsharp
let bindings =
    Bindings.empty
        .Add(Flow.OperationsKey, FlowHandler())
        .Add(Clock.OperationsKey, ClockHandler())
        .Add(RandomSource.OperationsKey, RandomHandler())
        .Add(Flow.TaskRunnerKey, TaskRunner())
let prepared = Link.prepare MainBootstrap.Manifest bindings |> Result.defaultWith failLink
use image = MainBootstrap.Create(prepared)
let context = RunContext.create (ScriptClock [1700000000000L]) (SeededRandom 42UL)
use run = prepared.Host.Run(context, image.Main)
let report = run.Completion.GetAwaiter().GetResult()
```

Here `MainBootstrap` is generated, `TaskRunner`/`TaskPlans` are library code, and `failLink` formats structured diagnostics.
For real execution substitute an injected wall-clock service. Both runs still use an explicit seed. A library can expose a
typed convenience runner returning `Result<X,A>`; the common host returns a run handle with completion/cancellation and a
library-produced report. For each effect family the generator emits a runner interface generic over **all** its parameters;
the wrapper's runnable entry calls that interface directly. A non-generic registry cannot secretly manufacture closed
`IRunner<Task<X,A>>` instances through reflection.

To add an operation, another library declares `Audit.write : String -> Task x ()`, implements its generated generic method
returning a deferred `TaskMeaning<X,Unit>`, and registers its operation interface. The task interpreter is unchanged. To add a
new effect type, supply its own meaning subclass, handlers and runner; no built-in task semantics are inherited.

## Linking before running

The generated link manifest conservatively lists **all** external views/operations in participating modules, even in
branches or closures not yet executed, plus their effect families and runner contracts. Unused imports alone are not
participating modules. Native implementation/runner manifests declare their own dependencies transitively, including calls
into Elm callbacks or other libraries. Require explicit manifests for host-created callbacks; do not guess their code's
requirements. Registration is immutable and sealed after validation; runtime injection of another library is a new link/run.

`Link.prepare` validates the whole closure before invoking a handler, evaluating a module value, calling `main`, opening a
socket or database, or starting a timer. Require one matching implementation for every ordinary foreign view and operation,
and the selected root runner; reject missing/duplicate keys, incompatible schemes, family/ABI mismatches and unresolved
native dependencies together. An operation supplied in a continuation must be detected even when the initial request graph
has no such node. Inspecting the initial value cannot establish this property. Conservative extra requirements are intentional;
this is not an undecidable exact reachability analysis. Handlers can be replaced, but a prepared image cannot be amended.

Every link diagnostic includes the requesting Elm site/dependency chain, expected contract, found registration and fix, e.g.
`B004: expected handler for demo/audit@1:Audit.write; found none. Register Audit.OperationsKey before creating the image.`
Report all such failures deterministically. Trusted native code can lie about dependencies or perform forbidden I/O; this is
not a sandbox. A late undeclared operation is a native contract violation and faults, not a supported missing-handler path.

## Runs, managers and different program shapes

`RunContext` owns clock, versioned deterministic non-cryptographic random stream, cancellation, event queue and output sink.
There is no ambient context, static RNG or context captured when constructing a description. Each interpretation of the
same description may use a different context. Simulated services provide scripted time/events; real handlers receive
services explicitly. Only the host's wall-clock adapter reads system time. Random substreams derive from the seed and
stable logical operation IDs, never thread IDs or completion order. The interpreter serialises delivery by logical sequence;
asynchronous completions are queued inputs. Equal inputs include event order, time observations, native responses and
initial database contents; seed equality alone does not make two real HTTP/database runs equal.

A program constructor is simply another operation. For proof 2, a library declares an effect family `Program flags model msg`
and `worker : { init : flags -> (model, Cmd msg), update : msg -> model -> (model, Cmd msg), subscriptions : model -> Sub msg }
-> Program flags model msg`. Its own command/subscription libraries supply those nominal types and meanings. The program
handler stores the typed record; its runner obtains flags, applies the initial function once, interprets commands, refreshes
subscriptions and dequeues messages. The host never calls those fields. Test subscription replacement/cancellation and
messages produced during initialisation, not only an empty loop.

For proof 3, another library declares `effect type Cycle state` and
`controller : { initial : state, step : Float -> state -> state, period : Float } -> Cycle state`.
Its runner schedules fixed ticks from the supplied clock, applies `step`, and has no messages, command bags or program
callback conventions. An app can use `controller { initial = 0, step = \_ n -> n + 1, period = 20 }`. Its F# host registers
that library's operations/runner and passes the generated value to the **same** `Host.Run`. Proof 4 adds a third unrelated
root family for a server. No change to the compiler, runtime protocol or host loop is permitted for any of them.

Vendored opaque stubs and legacy-manager headers obtain equivalent representations/operation schemes from reviewed,
checksum-bound library metadata. Each fixed kernel view has exactly one implementation binding. Multi-view kernel names
remain distinct. Elm wrappers, including private helpers, compile unchanged. Pure primitives are C# library implementations;
non-core ones arrive in milestone 6. Legacy manager registration is a library-owned adapter described by typed callback
identities and manager-slot templates, not compiler-generated calls to familiar callback names. The adapter may drive the
compiled manager callbacks, or replace the legacy manager as a unit as allowed by `language.md`; it may not skip ordinary
Elm wrapper bodies. Scheduler, process, bag and router semantics belong to this compatibility library.

In particular vendored `Random.init` seeds from `Time.now` (`Random.elm:873`). The replacement manager's library adapter
instead calls the compiled `initialSeed` with the supplied random seed. Do not change that source or make the normal clock
handler lie about time. Pure `Random.step` stays unchanged. Compatibility metadata and test-only facades are not application
privileges. Unsupported ports/other package kernels have explicit link errors until their library implementations exist.

## Bidirectional routes and the SQLite proof

The original `</>` example cannot be implemented by an ordinary new path library: the vendored operator is nominally tied
to opaque `Url.Parser.Parser`, and Elm disallows new application/library operators outside its authorised packages.
Use a named combinator; do not weaken the checker or modify vendor. Also an omitted argument is a legal partial application:
it must fail **where a link String is required**, not merely because a function was bound to a name.

An ordinary Elm library can implement the stronger, bidirectional value without rank-2 types:

```elm
type Path a b =
    Path
        { match : a -> List String -> Maybe (b, List String)
        , build : (String -> b) -> a
        }

-- Public signatures; the constructor stays private.
s : String -> Path a a
int : Path (Int -> a) a
slash : Path a b -> Path b c -> Path a c
link : Path a String -> a
get : Path a (Task Problem Response) -> a -> Route
```

For `int`, `match` consumes a segment and applies the supplied function; `build k n` calls `k` with the encoded integer
segment. `slash` (`then` is reserved in Elm) sequences matching and composes builders, concatenating encoded segments. `link` supplies `identity` to the
builder. `get` closes over the correctly typed handler and matcher, yielding an opaque ordinary `Route` with a uniform
`Request -> Maybe (Task Problem Response)` runner. The route list therefore needs no existential list or reflective handler
arity. Consume the entire path. Percent-encode each segment, reject malformed escapes, and specify trailing slash policy.

The app's essential Elm is:

```elm
customer : Path (Int -> a) a
customer =
    Path.slash (Path.s "customers") Path.int

routes : List Route
routes =
    [ Web.get customer showCustomer ]

showCustomer : Int -> Task Problem Response
showCustomer id =
    Sqlite.customer id
        |> Task.andThen (\name ->
            Task.succeed (Web.html (Html.a (Path.link customer id) name)))
```

`Sqlite.customer : Int -> Task Problem String` is a foreign module implemented by F# using a parameterised SQLite command.
Its handler returns a deferred task plan which opens/uses a per-run connection, binds `id`, maps database failures to the
Elm problem type, and disposes commands/readers on success, failure and cancellation. `Html.a : String -> String -> String`
is ordinary Elm escaping attribute/text values; no DOM or elm/html is involved. Include a second route of a different arity
in the same list and a mutation followed by a read: static HTML from a constant table is insufficient.

A foreign `WebServer.serve : List Route -> WebApp` builds the root description. Its F# handler stores those routes in a
`WebMeaning`; its runner alone binds ASP.NET Core to loopback, translates ordered requests, invokes the Elm route matcher,
interprets returned tasks through the registered task library, and sends status/headers/UTF-8 HTML. The app host's bindings
add `Sqlite.OperationsKey`, `WebServer.OperationsKey` and the generated `WebAppRunnerKey`; after preflight it runs the
exported `WebServer.serve routes` value exactly as above. Server and SQLite dependencies are confined to example/library
projects referencing only the public boundary, not compiler internals.

For proof 5, repeat one program of each root shape with fresh contexts, the same seed and a checked-in input script. For the
web app reset a temporary SQLite database to identical contents and inject the same ordered requests and clock observations;
compare response bytes, persisted rows, random draws and event reports. Separately exercise a real loopback listener. There
is no general serialisation of an effect graph containing closures, live program-state migration or replay service here.
