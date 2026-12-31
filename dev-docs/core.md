# Core and generation

What core is, how it becomes .NET code, and why. What it is made from is in [checker.md](checker.md); how .NET calls Elm and
the reverse is in [boundary.md](../docs/boundary.md).

## Core owns meaning

`Lower` turns a checked module into core ([Core.elm](../src/DotElm.InElm/src/Core.elm)), which
keeps names, types, definitions, exports, the views it needs from outside and a table of source places. Nothing of the
syntax or the checker's numbering survives. Imported opaque types come from their own module's core, not from a wider
interface. Types are the checker's, with no CLR types, boxing decisions or instructions.

Every use of a definition lists the types it is used at, in the definition's own order. A type variable that nothing
quantifies cannot matter to the result, so it becomes the simplest type that satisfies it: `Int`, `String`, an empty record or unit.

- **Functions** take all the parameters they are written with, and an application lists all its arguments. `f a b` evaluates
  `f`, `a` and `b`, then calls, as Elm's own output does. The application operators become applications.
- **Operators** named in the library profile as shortcuts become branches when written between their sides. The same function
  used as a value is strict. Names are never recognised by spelling in the compiler.
- **Matches** evaluate the subject once, then follow a decision tree whose leaves name a branch and where its parameters are.
  Several leaves can lead to one branch, so no body is copied. A part is read only below the test that proves it is there.
- **Records** keep the order their fields are written in. A record's constructor, given all its arguments, is that record.
- **A local value with type variables** is bound once for each set of types it is used at, and evaluated once for each. Only a
  use at types that exist further in than the binding evaluates it again. If there is no instance at the binding,
  lowering evaluates a default instance there. `Needed` can omit unused work only if no operation in it can fault,
  run forever or log. A known call is safe only if its arguments and the called method have both been shown safe.
- `Marks` lets a finished program change values in place. Its head says how: a value gets a mark with its second holder, and
  whoever has the last name of a value without one may write into it. `MarksTests` compares such programs with ones that
  copy. Each marking rule was taken out once, on 26 December 2026, and the test noticed each of the 16. A new rule needs a
  program in `tests/elm/marks/Holders.elm` that goes wrong without it.
- **Local recursion** is between functions only, which is Elm's own rule.

[Checks](../docs/checks.md) consume the same core. Their incomplete model retains checked arithmetic faults, and every reported
counterexample is replayed in a compiled program.

An external view is either a target-independent operation or a boundary symbol. A missing implementation is a link error,
never an untyped kernel call. An impossible tag is a corrupt-value fault, not an implicit default.

## Values

One representation is used inside and at the boundary.

| Elm | .NET representation |
| --- | --- |
| `Int`, `Float`, `Bool`, `Char`, unit | `long`, `double`, `bool`, `System.Text.Rune`, runtime `Unit` struct |
| `String` | non-null `System.String`, UTF-16, no normalisation |
| List | runtime immutable `ElmList<A>`: non-null empty singleton or head/tail cell |
| 2-/3-tuple | runtime immutable generic products |
| Custom type | generated nominal generic base with sealed cases and typed immutable fields; nullary cases are singletons |
| Record | one generated sealed class per set of labels, generic in the field types, such as `Record_age_name<long, string>` |
| Function | runtime `Fn<A,B>`; a generated class holds what it captures |
| Type of a foreign module | the library's class that has its name |

Two custom types are never the same because their layouts match. Constructors that Elm hides stay hidden from .NET.
A finished .NET program can store a single-field, single-constructor wrapper as just its field. A wrapper stays when its
representation can be seen by display, equality or the .NET boundary. Observations of type variables follow their types
through calls, closures and polymorphic values before this choice is made.

**Functions.** A saturated call of a known function is a direct call of a method with all its parameters. Function values
exist only where a function is used as one. `Fn2` to `Fn5` are functions of two to five arguments, which a call with that many
reaches without making anything in between; a longer function gives another that holds the first five. A function inside a
definition becomes a method that also takes what it captures. Its value is made once, where it is defined, so that it equals
itself as it does in Elm.

**Records.** A record class implements `Has_x<A, Self>` for each label: it reads `x` and returns a copy of `Self` with another
`x`. Each open record type in a scheme becomes its own type parameter with those interfaces as constraints, so
`{ r | x : Int } -> Int` is a method generic in a whole record type `W : Has_x<long, W>`. Elm 0.19 cannot add or remove a field,
so a function never needs to build one from the other, and a bare `r` is simply another type parameter. Nothing is boxed and no
field is looked up by name. Record classes and label interfaces belong to the linked image, not to a module, so equal records
from different modules are one class. A record with at least 32 fields has one copy method shared by all its setters.
Each setter writes only to the new record, so the generated field loads grow with the number of fields, not its square.

**Names of records.** For .NET code, each record alias that a module exposes is also a class inside the module's class, with
the alias's parameters. Its fields are `required` properties that only a new object can set, so C# and F# name all of them, and it converts to the
record class and back. Rejected: `required` fields, as F# says nothing when one is missing, and JSON leaves them out.
Rejected too: capitals as C# has them, because one rule for names everywhere also keeps those in JSON. The
program itself never uses it. An alias is left out when the program has no classes for what it is made of, because then
nothing that .NET can call takes one. Rejected: a class for each alias in place of the record class, as aliases with the same
fields are one type in Elm.

**Calls from .NET.** `Border.elm` gives each exposed function that has rules for its arguments an entrance with the
function's name, which checks them. The function itself is `name$inside`, and Elm calls that. Only a library gets
entrances: nothing calls into a finished program. Constructors that a module hides are `internal`.

**Generic operations need no hidden arguments.** Equality, comparison, append, display and `number` arithmetic on a type
parameter call a generic runtime helper. The helper settles built-in types with `typeof(A) == typeof(long)` tests, which the JIT
and Native AOT resolve while compiling. Other values implement generated runtime interfaces for equality, comparison and display.
This is neither member lookup nor construction, so it is not reflection. Rejected: passing evidence for every type parameter,
which adds an argument to every generic call, closure and handler for facts the value already carries.

**Values.** Lambda parameters are monomorphic. A polymorphic binding becomes a generic method, with captured variables passed
to it, so an application-bound identity works at two types. A module's monomorphic values are static fields filled once, in
dependency order, by a generated initialiser that runs after linking; a re-entry guard reports an eager cycle that only appears
through a function. A polymorphic value is cached for each instantiation. Values are pure, so sharing them between runs is safe.
No static constructor runs Elm code.

A numeric operation whose type is not a generalised `number` parameter is an `Int`. `one : number` stays usable as both.

## Numbers and text

The operations are ordinary library methods with the attribute `[Elm("...")]`, and the generator treats none of them specially.
.NET inlines the small ones. Add, subtract and multiply check their result rather than use .NET's checked instructions, because
those lose the place and the operands. Divide by zero returns zero as specified; remainder/modulus by zero fault. Remainder of
`MinValue` by `-1` is zero. Modulus has the divisor's sign. Integer power squares, and faults for negative exponents.
Float-to-Int conversion rounds first, then checks finiteness and the exact signed-64-bit bounds; ties round towards positive
infinity. Do not implement `round` as `floor(x + 0.5)`, which corrupts large integral doubles. No unchecked conversion of NaN.

An integer literal that does not fit where it is an `Int` is the checker's error T004. Its sign counts, so
`-9223372036854775808` is legal. A generalised numeric literal is converted where its type is known, which can fault on an Int
instantiation while succeeding as Float. Constant folding must give the same result/fault/site as execution. Bitwise
operations intentionally take the low 32 bits, mask shift counts by 31, and sign-extend results except logical-right-shift,
which zero-extends to `long`. Do not turn all Elm arithmetic into 32-bit arithmetic.

String length, indexes, slicing and ordering count UTF-16 units; traversal and reversal consume scalar values. A slice can
split a surrogate pair: retain its units in the String and use U+FFFD when subsequently traversing an isolated surrogate as
a Char. Invalid `Char.fromCode` inputs also become U+FFFD. Char casing uses the full Unicode 17 default mapping if it
produces one scalar, and otherwise keeps the input. String casing uses the same table, and the full mappings where one
scalar becomes several. Neither asks .NET, whose answers depend on the computer's language data. Locale-named variants
use the same invariant policy: ambient culture cannot change a pure result. Number formatting follows ECMAScript's
shortest-roundtrip conventions, including exponent thresholds and negative zero; .NET's default `ToString` is not an
implementation specification.

## Recursion, equality and diagnostics

A self tail call becomes a loop, with its arguments replaced together. Every other call is an ordinary .NET call, because the
trial's running speed depends on that.

Deep recursion must neither end the process nor fail at a modest depth. A function checks that there is stack left
(`TryEnsureSufficientExecutionStack`) when it can reach itself by calls that are not loops, or when it calls a function value,
since anything can be behind one. When too little is left it continues on a fresh thread while the first one waits, then
passes back the result or fault. Two further stacks of 8 MB hold about 100,000 calls, ten times what Elm has in a browser; then
the calculation ends with a fault. The limit protects everything else in the process: .NET looks at every call in progress
whenever it collects garbage. A limit of 1 GB took 40 seconds to fail, and minutes when other work ran beside it. Rejected:
running every call on a heap machine, which gives unlimited depth but makes all code pay for it; and the `tail.` prefix, which
the JIT may ignore. Like Elm's own compiler, we do not promise constant space for tail calls between different functions.

Equality and display use generated visitors and explicit work stacks. Lists/records/tuples/unions recurse structurally;
Float equality is IEEE (`NaN /= NaN`, signed zeros equal). Preserve identity shortcuts for reference containers/functions;
distinct function values encountered by equality fault with their Elm type/site. Do not call delegate equality. Strings and encoded Chars compare ordinal UTF-16, lists/tuples
lexicographically. Match the pinned kernel comparison rule for NaN (its comparison returns GT), not .NET's total ordering.

`Dict`, `Set` and `Array` are equal, and shown, by what they hold. The library profile says which of their own functions lists
that (`contents Dict.Dict Dict.toList`), and the generated class calls it. The compiler never sees those names.
A foreign opaque type must supply equality/display hooks or explicitly declare equality
unsupported and a safe display label. Bytes are equal when they hold the same bytes; official
Elm 0.19.1 finds any two equal, a silent bug that is not copied.
Effect values compare their inert descriptions, never their interpreted results;
functions inside them follow the same function-equality rule. No attempt to serialise closures.

`Debug.toString` works in release images too; opaque displays reveal no host internals. A fault carries a code, the source
place, what was expected, what was found with its operands, a likely fix, and the Elm definitions it passed through. Places are
constants in the code beside each operation that can fail, loaded only when it does.
The default .NET entry throws `ElmFault`; an interpreter may catch it. Snapshot complete diagnostic text and data, including
overflow, equality-on-functions, invalid foreign values and failed assertions. Display has a deterministic depth/size limit
with an explicit truncation marker; equality has no limit that silently means equal.

## Images, linking and reload

An image is one .NET assembly, written by `src/DotElm.Assembler`. It holds a class for each module, a class for each custom
type and set of record fields, and `Image`, which works out the program's values and lists the services it needs. It has what the
roots reach, and nothing else. Every image a test makes passes .NET's own verifier with no error let through.

An image names version 8 of .NET's own assemblies, whatever .NET the tool runs on, and `DotElm.Core`, `DotElm.Runtime`,
`DotElm.Tasks` and the packages are built for `net8.0`. Any later .NET takes the place of 8. So a program on .NET 8 can call
Elm, and an image does not depend on the .NET that it was made with. The tool itself is for .NET 10. `ExeTests.fs` runs a
caller with .NET 8 inside.

Equal programs give equal bytes: the order of everything comes from the program, and the one random number .NET puts in, the
module's id, is replaced by a digest of the rest.

Every assembly embeds a deterministic portable PDB: executable core sites supply sequence points, bindings supply local and
argument names, and source documents carry SHA-256 checksums of the UTF-8 text captured during lowering. Symbols travel with
release assemblies, development module assemblies and MSBuild outputs; no separate symbol-file copy or load API is needed.
Synthetic checking adapters have no source checksum. Debug metadata adds no IL instructions or optimisation restrictions.
See [debugging.md](../docs/debugging.md) for optimised traces and the compatibility fixtures.

.NET functions that the program uses are bound when it is compiled, by the names on them. Other .NET code refers to an image like
any assembly, and a host that loads one gets an `ElmImage`. Neither looks anything up by name while it runs.

A program for a run while someone edits is one assembly like any other. A new version is loaded beside the old one into a
load context of its own, which is unloaded with it. Values never cross from one version to another, even when their types
look the same, because each version has its own classes.
