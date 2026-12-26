# Checking Elm

What the checker accepts, and why. The language is Elm **0.19.1**, with the meanings in [language.md](../docs/language.md),
not “whatever our inference engine accepts”. The expected answers in the tests come from Elm or from its rules, never from
this checker's own output. Our error texts differ from Elm's on purpose. The types are in `CheckingTypes.fs`.

## What the later stages rely on

- A type with `Poison` exists only during recovery: never in an interface, nor in a module that was checked.
- `Resolve` numbers expressions and patterns in source order, and bindings separately. Later steps keep those numbers. Two
  nodes may have the same place in the source, so a place never identifies one.
- Type variables have a meaning only in their own scheme or module. The order of a scheme's variables is where each first
  appears in the type, a record's remainder before its fields.
- What the solver changes stays inside one call. A failure copies its types before the solver's changes are undone.
- `Session.check` starts from nothing and is what every faster answer is compared with.

## Resolution

- A module identity is package/version plus module name. Resolve packages from the supplied project and pinned package
  manifests, without downloading or solving versions. Only dependency-exposed modules cross package boundaries; private
  modules are available inside their own package. Duplicate providers of a visible module are an error, not search-path order.
  Validate source path/header agreement. A file's package authority does not come from its header or an `elm/` directory name.
- Keep type, value (including constructors), and operator namespaces separate. Record labels are structural, not imported
  values. A module exposes its own declarations, not imports. `exposing (T)` hides union constructors; `T(..)` exposes all
  union constructors (`T(..)` is invalid for an alias); aliases are transparent, not opaque. A **closed record alias** also exports its value constructor
  when the alias is exposed, with arguments in declaration field order. Extensible aliases and non-record aliases do not
  acquire value constructors. Record-alias constructors are functions, not legal constructor patterns: use a record pattern.
  Union constructor patterns require the full constructor arity; expressions may partially apply them.
- Imports always permit qualified access to exported members. `as Q` supplies the qualifier instead of the original name;
  exposing adds unqualified access, not access to private names. Repeated imports of the same canonical symbol are idempotent.
  Candidate sets, not “last import wins”, handle colliding imports and qualifiers. Local declarations beat imported names;
  two distinct imported candidates for the same name are ambiguous **when used**, whether named in an exposing list or
  brought in by `(..)`. An unused collision alone is not an error. A type is the exception: one that an import names takes
  the place of those that came before it with `(..)` or from the default imports, and a later `(..)` adds to it.
  Types named in several imports are stricter: naming one type from two modules is R022 at the second import, used or not.
  A project with `"repeatedImports": "warn"`, and every library, follows 0.19.1 instead (`Canonicalize.Environment.Foreign`):
  naming a type or an operator replaces what the name meant, and a later `(..)` adds to it.
- Elm forbids shadowing a visible **local** binder, including an enclosing top-level binding. Imported names can be replaced
  by local names. Sibling branches and unrelated function bodies have separate scopes. All binders in a binding group are
  visible throughout that group; resolution does not depend on declaration order. Reject duplicate declarations, fields,
  pattern binders and type parameters. Attach annotations to the immediately following matching definition; a dangling or
  mismatched annotation is an error, not a declaration of an external function.
- Normal modules get exactly Elm's defaults:

  ```elm
  import Basics exposing (..)
  import List exposing (List, (::))
  import Maybe exposing (Maybe(..))
  import Result exposing (Result(..))
  import String exposing (String)
  import Char exposing (Char)
  import Tuple
  import Debug
  import Platform exposing (Program)
  import Platform.Cmd as Cmd exposing (Cmd)
  import Platform.Sub as Sub exposing (Sub)
  ```

  These are ordinary imports placed before the module's own. Importing `List` again adds to its default entry, and a name
  clashing with one from `Basics` is as ambiguous as any other, unless it is a type that an import names. The trusted core profile uses **no default module edges**, only Elm's primitive
  type scope and its source imports. Otherwise checking `Basics` would create a prelude cycle. `List`'s type is intrinsic:
  it has no `type List` declaration in `List.elm`. Profiles are data; see `kernel-types.md`.

**Why:** canonical identities and explicit candidate sets make separate checking deterministic. Rejected: filesystem lookup
inside inference, leaking constructors through type inference, and importing every visible package automatically.

## Operators and declarations

Resolve every operator to its interface entry before inference. Use a linear stack reduction of the parser's flat chains:
higher precedence first, equal precedence left/left groups left, right/right groups right. Equal-precedence non-associative
operators, or a left/right disagreement, require parentheses. Report at the second conflicting operator. Parentheses are
already subexpressions, even though the parser has no grouping node. `(op)` is a normal value use. Preserve the resolved
operator identity in the typed tree, so core can distinguish an infix short-circuit primitive from an ordinary function call.
Never infer grouping from operand types. Only the authorised elm/* package profile permits infix declarations, with 0–9
precedence and a local binary-function target. No application-defined precedence table.

Elaborate aliases and annotations to first-order types, checking arity and bound parameters. Annotation variables are
universally quantified only when their names are new: a name from an enclosing annotation denotes that same rigid
variable. An unannotated enclosing definition adds no names, and siblings never share annotation names. Aliases expand transparently, with an
expansion stack and memoisation: alias-only cycles are errors, recursion through a nominal custom type is legal. Custom types
are generative, may be mutually recursive, and may have phantom parameters. Do not invent positivity or comparability rules
for user types. Elm tuples have zero, two or three components; the parser's longer tuple lists must be rejected here.

**Why:** resolve once, infer once. Rejected: asking inference to disambiguate overloaded names/operators and recursively
expanding nominal types, both of which change Elm's rules.

## Inference

Use rank-1 Hindley–Milner inference with level-based generalisation, occurs checks and SCC binding groups. A private
union/find arena with trailed writes is allowed **inside one invocation**; freeze all results before returning. The API remains
pure. Rejected: copying the entire environment at each unification, a global mutable substitution, and an SMT dependency.

- Instantiate schemes freshly at every use. Lambda and pattern binders are monomorphic. Generalise `let` and top-level
  bindings after solving their dependency SCC, excluding variables reachable from the environment. Pure Elm has no ML value
  restriction: even an application-bound identity can be polymorphic. Destructured let bindings generalise their bound values
  without generalising captured lambda variables. Do not put all definitions into one monomorphic mega-group.
- A recursive use of an unannotated member by another one has its SCC's monotype. The annotated members are checked last,
  and use the unannotated ones as general definitions, as in Elm. A use of an annotated member, even inside its own body,
  instantiates the annotation, so annotated definitions may recurse at another type. Elm 0.19.1 refuses that, and accepting it
  changes no program that Elm accepts. Annotations do not split
  an SCC: its unannotated members are still generalised together. Check a supplied
  annotation with fresh rigid variables for its new names, the enclosing rigids for shared names, and constraint
  entailment, not by specialising the signature until it happens to fit.
  An implementation may be more general than its annotation, never less. Rejected: flexible annotation variables, which
  silently accept `f : a -> a; f _ = True`.
- Integer expression literals and negation introduce `number`; decimal/exponent literals are `Float`. Integer **patterns**
  are `Int`, never a numeric overload. `Int` and `Float` do not coerce. Preserve generalised numeric variables in interfaces.
  Equality has `a -> a -> Bool`, including functions: Elm 0.19 does not statically enforce safe equality.
- The reserved annotation-variable prefixes are `number`, `comparable`, `appendable`, `compappend`; suffixes distinguish
  variables, not classes. These are compiler constraints, not user-definable type classes:

  | Constraint | Allowed types |
  | --- | --- |
  | `number` | `Int`, `Float` |
  | `comparable` | `Int`, `Float`, `Char`, `String`, lists and 2-/3-tuples recursively of comparable elements |
  | `appendable` | `String`, lists of **any** element type |
  | `compappend` | `String`, lists of comparable elements |

  Meet constraints, do not pick the weaker one: `number ∩ comparable = number`, `comparable ∩ appendable = compappend`;
  `number ∩ appendable` is empty. Structural obligations propagate into list/tuple elements. `Bool`, records, functions,
  opaque and ordinary user-defined unions are not comparable. A phantom parameter named `comparable` in a custom type does
  not impose a type-constructor class constraint; constraints belong to quantified signature/inference variables.
- Records are unordered field maps plus closed or open tails. Unification equates common fields and exchanges the remaining
  fields through fresh tails; occurs checks include tails. Preserve the “tail must be a record” restriction when it also
  appears as a bare variable. No width subtyping for closed records. Accessors and record patterns introduce open rows.
  An update preserves the record type and every field type, and requires that each field exists; it cannot add fields or
  change an `Int` field to `String`. Aliases do not make records nominal. Reject duplicate labels before building a map.

## Recursion and cycles

Topologically check the **source import** graph; reject every cyclic SCC, including a self-import. Emit one cycle diagnostic
per SCC, with the shortest cycle from its least module identity and related import sites. Profile signature references to
nominal headers are not source imports; they must not manufacture cycles through the kernel.

Inside a module, build the complete resolved value-dependency SCCs for inference, including references under lambdas. Separately
check zero-delay dependencies for initialisation: traverse value RHSs but stop below a lambda (named arguments count as a
lambda). Reject an eager cyclic SCC, including recursive destructuring. Inside a `let`, reject any recursive group with a member that
takes no parameters, however late it would refer to itself, as Elm does. Retain valid recursive groups and their source
positions for core. This accepts recursive functions and `Stream (\_ -> stream)`, not `ones = 1 :: ones`. It is a syntactic
initialisation check, not termination analysis or abstract evaluation of arbitrary function calls. Nominal recursive types
are independent of value recursion.

**Why:** neither global monomorphism nor a ban on every recursive value matches Elm. Rejected: cross-module recursive
inference and permitting eager cycles merely because an annotation supplies a type.

## Patterns

After type inference, use a typed pattern-matrix usefulness/exhaustiveness algorithm, not “did I see every top-level tag?”.
Specialise constructors with their field types; recurse through tuples, records, lists and nested unions. Unit and a
single-constructor union are finite products. Integer, character and string literal domains require a default branch; no
attempt to enumerate the 64-bit target domain. Alias patterns bind the whole value without covering anything extra.

Check every `case`, every lambda/function parameter vector and every destructuring binding. Refutable function/let patterns
are errors. A redundant branch is an error, including literal duplicates and redundancy only visible after combining earlier
rows. Report each useless row; calculate missing witnesses from useful rows. List witnesses with constructors in source
declaration order; show at most three, then `and more`. Abstract imported types require a catch-all;
never reveal hidden constructor names in a diagnostic. Use explicit work stacks, since patterns can be long, and never turn a work limit into “exhaustive”. A bad branch body does not prevent checking well-typed patterns.

**Why:** a shallow tag test accepts `Just True | Nothing` as exhaustive. Rejected: runtime match failures and a warnings-only
redundancy pass, neither of which meets Elm's static rules.

## Independent errors

All passes return diagnostics plus a recovery value. A failed lookup is a poisoned reference with the originating diagnostic
IDs, not a fresh unconstrained type. A failed type obligation rolls back its partial solver writes, reports once, and poisons
only the failed result/connection. Check siblings against independently known expectations (an annotated two-argument call
can have two independent wrong arguments). Do not stop at the first module, binding, argument, tuple field or branch.

Never generalise poison into a valid scheme. Propagate provenance through unannotated dependent bindings/SCCs and suppress
only obligations whose contradiction needs poisoned information. Preserve healthy subcomponents and explicit, well-formed
signatures for further local checking. A type clash must not erase unrelated known arguments. Run coverage only where its
subject and pattern types are healthy; a body's unrelated error is not a reason to suppress coverage.

A failed module exports **no valid interface for that version**. Importers receive a blocked surface (names/arity, if known)
and originating IDs. They still check their independent code; blocked uses are not “name not found” or speculative type
errors. A previous successful interface may be retained for comparison, never used as the current version's answer. `parsePartial` keeps the undamaged top-level
declarations and says what is damaged. Proven damaged binders resolve to poison; lookups whose declaration/import scope
is uncertain are blocked, not guessed. Check intact declarations' independent obligations even beside parse errors. An
omitted declaration supplies its parser root, not invented expression syntax; a damaged header may block the whole module.
No successful interface is made from the surviving subset.

An independent error is an unsatisfied obligation supported by healthy information, not a promise to guess every intended
program. Text and version-1 JSON are renderings of **one** diagnostic list. Stable codes, exclusive-end
ranges, expected/found/fix, related origins, ordering and variable names are tested. Version-1 JSON also carries the offending
source line as `source` when the renderer knows the file; text does not, because the line is already beside it. Never
serialize solver IDs or stack traces.

## Interfaces and staying running

`Interface` is the complete **public checking contract**, not a list of exported value types. It contains generalised schemes
and constraints; nominal identities/arities; transparent alias expansions; visible constructor names, argument types and
order; record-constructor argument order; operator targets, precedence and associativity; and the nominal closure referenced
by these entries. Hidden nominal types in that closure are opaque. Facts about representation have a separate
fingerprint; private union bodies must not leak into the public checking fingerprint.

Canonical bytes have a version prefix, ordinally sorted maps, explicit tags/lengths, and alpha-renamed variables in first-use
order. Include constraints and row restrictions. Exclude paths, ranges, comments, local names, private bodies, inference
allocation order and import spelling. Compare bytes for equality; a digest is only an indexing optimisation. Keep a separate
source-location index so an unchanged interface cannot leave diagnostics pointing at an old declaration location.

The session owns an immutable snapshot: source text/parse results, graph and reverse graph, checked modules or blocked results,
canonical interfaces, diagnostics and each module's dependency-interface inputs. An edit reparses/rechecks the changed module;
if its public checking contract changes, enqueue direct importers, and propagate **only when their contract changes too**.
Import-list edits rebuild the relevant graph edges. Module additions/deletions, package/profile changes and good/bad recovery
invalidate the relevant entries as well. A failed export conservatively propagates blocked status. Existing independent errors
remain in every reply. A no-op content replacement does no work.

The background process is a thin loop over `Session.update` with one owner. A `check` by itself uses the same code. Stages
share no cache that changes. Client edits carry source text, so timing does not depend on filesystem notifications.
Requests take turns; publication is atomic, replies cannot mix revisions. Old snapshots remain usable; parallel
checks of two snapshots must agree with cold checks. Bounded retention keeps the latest snapshot, not all revisions.

**Why:** module-level rechecking meets the stated limits without prematurely building a declaration-incremental solver.
Rejected: invalidating all transitive importers unconditionally, and persistent mutable unification cells in a daemon.
The time limits are in [acceptance.md](acceptance.md#speed-limits).

## Core and the later boundary

Core consumes only a **successful** `CheckedModule`: typed expressions/patterns/binders, resolved canonical globals and local
IDs, fully instantiated use types, binding schemes and variable constraints, normalised rows, nominal constructor identity,
arity and order, recursive binding groups, grouped infix identity, external-view IDs, exports and source ranges. There is no
name lookup, precedence calculation, constraint solving or coverage decision left for core. Core desugars and constructs
match decision trees; the checker does not choose closure layout, boxing, IL or .NET types. After lowering, no consumer
reaches back through core to this surface tree.

A library's `foreign module` ([boundary.md](../docs/boundary.md)) needs nothing new here: its types are opaque nominal types, and its signatures
are external values. No inference rule looks at a particular return type, and there is no effect arrow.
