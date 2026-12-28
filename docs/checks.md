# Checks on functions

Write a check as an exposed function returning `Bool`, in a source path with a `checks` or `tests` component.
It must be true for every argument. Use concrete annotations: a polymorphic property is unknown, not silently
specialised. Expose only laws, not Bool-returning helpers.

```elm
module Arithmetic exposing (increment)

increment : Int -> Bool
increment n =
    if n < 9223372036854775807 then
        n + 1 > n
    else
        True
```

## Answers and their basis

- **Proved (Q001):** no modelled input returns False or faults. This rests on the checked core's meaning, the compiler
  and runtime implementing it, reviewed primitives in `DotElm.Core`, and the solver z3. It is not an independently
  certified proof. Int is always 64 bits: add/subtract/negate retain
  overflow conditions and multiplication uses a signed 128-bit intermediate.
- **Fails (Q002):** concrete arguments returned False or raised `ElmFault` in compiled code, including eager
  dependencies. The solver looks first, and samples run for what it leaves open. Shrinks are accepted only when
  they still fail, and final arguments are replayed. A symbolic counterexample that does not reproduce is unknown
  and explicitly marked as a prover bug.
- **Tested, not proved (Q004):** compiled sampling found no failure, but no proof was established. Bounded-list
  answers say so explicitly: "proved up to 3 list elements". Passing samples alone is never a proof.
- **Not checked (Q006):** nothing ran, or no case met what the rule requires, so nothing is known;
  the diagnostic says why. `dotelm check` counts these as `NOT CHECKED`. Write a test of what the rule says.
- **Proved, but not about your code (Q007):** the proof would hold whatever the code did, because the check uses no
  function from `src/` or the `ensures` never mentions `result`. It counts as proved.
- **Unknown (Q003):** an internal inconsistency, such as a symbolic counterexample that did not reproduce.
  Report it as a prover bug; it is not a result to act on.

## Which rules to write

A rule takes more work than a test. Write one where a mistake costs much, and tests for the rest.

| What must hold | Where to write it |
| --- | --- |
| Of every value of a type | `invariant` after a record's alias or a type that hides its constructors |
| Of what a function gives | `ensures`, before its body |
| Of what a function is given | `requires`, before its body; every caller is checked |
| Between several functions | a function in `checks/` that gives a `Bool` |
| For one example | a test in `tests/` |

A rule that is tested and not proved is worth having, and only a release asks for more. These are often not proved, and a
program should not be rewritten for them:

- **Rules about what is in a text,** or about `Float`. Whether a text is a given one, such as `name /= ""`, or the same
  as another, such as `account.owner == owner`, is proved.
- **Rules about a sum over a list,** or its length: it can pass the largest `Int`.
- **Laws about a whole list,** such as that sorting keeps its length. That `List.all` holds for a list is proved, and what
  each step of a fold keeps, see [every item of a list](#every-item-of-a-list).

When a rule fails only for enormous numbers, say how large a number can be: with a `requires`, or better with an
`invariant`, such as `count <= 500`.

## Function contracts

Put `requires CONDITION` and `ensures CONDITION` before a top-level definition's body. Conditions are Bool expressions
seeing arguments and module names; `ensures` also sees `result`. Each postcondition is proved without faulting,
assuming all preconditions and argument invariants. Precondition safety and joint satisfiability are also checked:
contradictory or unsupported premises cannot produce vacuous proofs.
See [language.md](language.md) for layout and scope.

A rule under `checks/` can have `requires` too. It is then proved and tried only for the arguments that meet it, and a
rule that calls it has to meet it as well.

Every syntactic use in project definitions, including private definitions and contract predicates, has a precondition
obligation. Branches, matches and lets retain their context. Functions used as values or partially applied are checked
for all remaining arguments; unproved obligations are never dropped. Failing conditions are replayed in compiled code
with arguments and the call's source range. Preconditions guard result-rule obligations after argument type rules.

Answers name `Module.function/ensures1` or `Module.caller/requires1 of Module.function`, in source order, and quote the
condition at its source line. Values may have ensures. Requires-only functions emit caller obligations, not synthetic
postcondition answers. Reviews retain every condition, including preconditions with no callers; hover shows their text.

Full checks can use a currently proved provider's promises without expanding its body. This additional basis uses z3
and supports scalar and nonrecursive data results. Results can be arbitrary values meeting the promises; repeated calls
obey congruence. Abstract counterexamples are not failures: only real compiled replay can report those. Provider
contracts, result rules and reached precondition obligations must first be proved transitively. Changes invalidate
conditional answers. Recursive/list-valued summaries are not established by this abstraction and remain unknown.

## Calls in the right order

A proof can't look into a `Task`. Where calls to .NET in a wrong order can damage data, write the order as ordinary Elm,
like an `update` for the library: its messages are the replies, and what it asks for next is a type of your own.

```elm
op : Phase statement -> Maybe (Op statement)
next : Reply -> Phase statement -> Phase statement
```

One small function calls .NET for each `Op` and passes the reply to `next`. The rules are about `op` and `next`.

In dotelm's repository, `examples/web/library` does this for database statements that all happen or none. Its checks are
proved for any number of statements and any reply: each call is allowed when it is made, no statement is skipped, and it
ends as committed only after a commit that worked.

The proof is about the order. That SQLite answers truthfully is tested, with random statements against a real database.
Let the library say what it can about its own state, so that Elm does not have to guess: here each reply says whether a
transaction is open, because SQLite can undo one by itself.

## Primitives

Cases run with every function of the packages that come with dotelm, but for `Debug.log` and what needs a service. They
do not run the .NET code of other libraries.

Proofs know the meaning of these elm/core kernel functions and nothing else implemented in .NET. Every exact one is
compared with the compiled runtime on both Int extremes, the values around them and 256 random values, by a test that
fails if a primitive is added here without being compared.

| Kernel function | In proofs |
| --- | --- |
| `Elm.Kernel.Basics.add` | exact on 64-bit Int; a result outside the Int range is a fault |
| `Elm.Kernel.Basics.sub` | exact on 64-bit Int; a result outside the Int range is a fault |
| `Elm.Kernel.Basics.mul` | exact on 64-bit Int, through a 128-bit product; a result outside the Int range is a fault |
| `Elm.Kernel.Basics.idiv` | exact: by 0 gives 0, by -1 negates (a fault on the smallest Int), otherwise truncates toward 0 |
| `Elm.Kernel.Basics.modBy` | exact: the sign of the divisor; a fault by 0 |
| `Elm.Kernel.Basics.remainderBy` | exact: the sign of the number; a fault by 0 |
| `Elm.Kernel.Basics.pow` | not modelled: a property that uses it is tested by running it, never proved |
| `Elm.Kernel.Basics.not` | exact |
| `Elm.Kernel.Basics.and` | exact |
| `Elm.Kernel.Basics.or` | exact |
| `Elm.Kernel.Basics.xor` | exact |
| `Elm.Kernel.Utils.equal` | exact on the values a proof models |
| `Elm.Kernel.Utils.notEqual` | exact on the values a proof models |
| `Elm.Kernel.Utils.lt` | exact on Int, signed |
| `Elm.Kernel.Utils.gt` | exact on Int, signed |
| `Elm.Kernel.Utils.le` | exact on Int, signed |
| `Elm.Kernel.Utils.ge` | exact on Int, signed |
| `Elm.Kernel.List.cons` | exact |
| `Elm.Kernel.String.toInt` | any value of the result's type, the same one for the same arguments; never a fault |
| `Elm.Kernel.String.length` | any value of the result's type, the same one for the same arguments; never a fault |
| `Elm.Kernel.String.contains` | any value of the result's type, the same one for the same arguments; never a fault |
| `Elm.Kernel.String.startsWith` | any value of the result's type, the same one for the same arguments; never a fault |
| `Elm.Kernel.String.endsWith` | any value of the result's type, the same one for the same arguments; never a fault |

## Supported inputs and operations

Inputs include Int, Bool, String, unit, tuples, closed records, nonrecursive custom types, Maybe and Result. Rules that
take a Float, Char, Dict, Set or Array are run with values of these, and not proved. The values of a Float are ordinary
fractions: never infinity, nor `0 / 0`.
The model handles constants, direct function calls, strict applications, lets, records, constructors, pattern decisions,
conditionals, comparisons, structural equality and checked add/subtract/multiply/negate. Integer division,
`modBy` and `remainderBy` are modelled too. When a rule multiplies or divides two unknown numbers, it is first tried with
only what is always true of the result: a remainder is less than its divisor, more divided by the same is never less, and
such. That proves most rules of this kind. One that needs more may stay undecided, such
as that `n - modBy k n` never gets less when `n` gets more.
Power can be refuted by compiled sampling but has no symbolic model.

String inputs have a small compiled vocabulary and an unrestricted opaque symbolic value. A rule may ignore or forward
text, but sampling cannot prove an arbitrary text comparison. The texts that are tried have spaces, capitals, numbers and
characters beyond ASCII among them. String, Char and Float literals are values a rule does not
look at: equal literals are equal, different String or Char literals are different, and anything else about Float stays
unknown. Text operations, Char, custom equality projections and recursion can be unknown as inputs or operations.
Replacing a reviewed primitive binding disables its model.

### Function arguments

Compiled samples use small Elm lambdas with one key tuple and two results. Every generated output must satisfy its
type's rules. Invalid or faulting guards discard the function, including during shrinking; a fault cannot witness that
a ruled type is inhabited. Symbolically a supplied function can return any type/rule-valid value, with congruence for
equal inputs. Proofs assume passed functions are total (terminate and do not fault), pure and extensional. That is a
basis of the caller proof, not a termination proof of arbitrary supplied code. Sampled lambdas never restrict a symbolic
proof to that finite family. Unsupported domains, recursive results and symbolic function models not reproduced by
sampled concrete functions remain unknown.

## Opaque values

Hidden-constructor and foreign types are opaque in a proof. A reviewed core function produces such a value, and each
evaluation gets a fresh opaque token. A token equals itself; equality between different tokens is unknown because two
evaluations may return equal values. Different tokens never imply disequality. References to one top-level value, such
as `Cmd.none`, share a token. Opacity depends on constructor exports, not effect or program names in the compiler.
Only reviewed core functions may produce opaque values; unsupported foreign producers remain unknown.

A check over `update : Msg -> Model -> ( Model, Cmd Msg )` in `src/` can therefore prove model laws while comparing the
command only to itself. Foreign opaque values with no Elm constructors cannot be generated as inputs. Hidden-constructor
Elm data can be generated and checked against its rules.

## Lists and recursive data

Lists are generated to length 3. Even a successful symbolic check of every encoded list is **unknown: bounded**, not a
proof for arbitrary lists. Pattern-based laws and bounded recursive library traversals can be checked this way, though
evaluation limits may leave them unknown. Bounded symbolic tree proofs are not yet attempted.

Recursive data is sampled in compiled code in a killable worker. Shapes are ordered by total non-nullary constructors
and list cells, up to size 3. The bound covers the whole argument tuple, including
mutually recursive/parameterised types and recursion through lists, Maybe, records and tuples. Scalar assignments
include equal and neighbouring integers.

Alongside raw shapes, samples use exposed concrete factories from the defining module: seed values,
and chains of functions with at most one same-type argument and generated data arguments. Size counts public
construction steps. The same killable replay limits apply, and counterexamples print qualified Elm calls.

No finite value, no value within the bound, and enumeration work limits are separate unknowns. Recursive sampling is
never induction: an unknown names cases run and size reached. Inputs rejected before sampling report zero cases and
size zero. Shrinking retries every smaller generated shape after payload changes, to a fixed point or its attempt limit.
Every accepted shrink and the final example must fail in compiled code.

### Opening calls a step at a time

A full check first tries a way to prove that needs no cases to run. A call of a function that calls itself is taken as a
name for its result. What is known of that result is added in steps: first the function's definition, opened once for
that call, then once more for the calls inside it. Lists and other data can have any size.

This proves rules such as these, by induction where needed:

```elm
appendInAnyOrder : List Int -> List Int -> List Int -> Bool
appendInAnyOrder a b c =
    append (append a b) c == append a (append b c)
```

Write a promise on each small function that a rule goes through. Without one, a rule has to find out for itself what
the function gives for a list of any length:

```elm
stopRequests : List Int -> List Request
stopRequests ids =
    ensures not (hasRequest isReport result)
    case ids of
        [] ->
            []

        id :: rest ->
            StopChild id :: stopRequests rest
```

A proof uses only promises that are proved the same way. A promise that is still open holds no such rule back. What this
way doesn't prove is tried as described below, and tested.

A sum over a list, or a count of its items, stays unproved: it can pass the largest Int.

### Induction

Full checks can prove directly self-recursive Bool laws by structural induction on one list/custom-type argument, or
by a nonnegative strictly decreasing Int argument. Every recursive call must qualify. Arguments are evaluated with
overflow checks and must meet the same entry assumptions. Constructor cases use arbitrary opaque subterms, not bounded
lists treated as unbounded inputs. Only valid base/step obligations add a proof; step models never become program
counterexamples.

Full checks also prove what a directly self-recursive function promises, its `ensures` and the rules of the type it
returns, by assuming the promise of its own calls on smaller arguments. A tree whose rule is "every value is positive"
is proved this way for an `insert` that `requires` a positive value.

Where such a function calls others, the proof uses what those are already proved to promise. A new proof can then settle
rules that waited for it.

A check that looks no further than the first item of a list is proved for lists of any length, also where the list is
inside another type, such as the statements left in `Working String (List String)`. Each list is taken as empty, or as
a first item and a rest that is unknown. When the program asks about that rest, it is taken apart in the same way.

A function that goes along a list to its end, such as one that appends, is followed for one step where the first item is
known. Of the rest, the proof knows only that it gives the same result for the same arguments. That is enough for a rule
such as "appending gives nothing only when both were empty".

### Every item of a list

A rule that `List.all` holds is proved by looking at one item, whichever it is, so it is proved for lists of any length:

```elm
right : Account -> Bool
right account =
    account.balance >= 0


rename : String -> Account -> Account
rename owner account =
    requires right account
    ensures right result
    { account | owner = owner }


renameAll : String -> List Account -> List Account
renameAll owner accounts =
    requires List.all right accounts
    ensures List.all right result
    accounts |> List.map (rename owner)
```

`rename` needs `right account`, and here that is asked for the items of `accounts` only. This works through `map`,
`filter`, `filterMap`, `concatMap`, `concat`, `append`, `take`, `drop`, `reverse`, `sort`, `sortBy` and `head`, through
a `case` with `first :: rest`, through small functions of your own, and for a list in a record. Write the rule itself with `List.all`.

The function may also go through the list itself. For the call on the rest of the list its own promise is used, which is
right because the list gets shorter. In every such call it has to be the same argument that does:

```elm
renameEach : String -> List Account -> List Account
renameEach owner accounts =
    requires List.all right accounts
    ensures List.all right result
    case accounts of
        [] ->
            []

        account :: rest ->
            rename owner account :: renameEach owner rest
```

A fold keeps a promise when its start does, and each step does whenever what it goes on from did. Here `extra` is right,
and each step gives one of two accounts that are:

```elm
richest : Account -> List Account -> Account
richest extra accounts =
    requires right extra && List.all right accounts
    ensures right result
    accounts
        |> List.foldl
            (\account best ->
                if account.balance > best.balance then
                    account

                else
                    best
            )
            extra
```

That is for `List.foldl` and `List.foldr`, where the fold gives what the function promises something about.

### Every part of a tree

A function that goes through a tree of your own is proved in the same way. For a call on a part of the tree its own
promise is used, because a part is always smaller than the whole. The rule on `Money` below holds for every account in
the tree and in the list that is made from it, so nothing else has to be written:

```elm
type alias Money =
    { owner : String, balance : Int }


invariant money -> money.balance >= 0


type Tree
    = Leaf
    | Node Tree Money Tree


accounts : Tree -> List Money
accounts tree =
    case tree of
        Leaf ->
            []

        Node left money right ->
            accounts left ++ (money :: accounts right)
```

A part may be a field of a record, and a function may look at a part of a part, but no deeper. A call on anything else,
such as a tree that was just made, isn't trusted, and then the rule stays tested.

Mutual recursion, increasing counters and other general laws about `List.map`, `filter` and `fold` remain unknown. No
unbounded-memory or unbounded-Int assumption is added: a count that could pass the largest Int stays unproved, and the
answer suggests adding a bound.

### Helping a proof with checks

A rule can need a fact about the function that nothing states. A search tree's `insert` keeps the tree ordered only
because inserting a small value leaves everything below the same bound. Write such facts as checks:

```elm
insertBelow : Int -> Int -> Tree -> Bool
insertBelow b k t =
    not (allBelow b t && k < b) || allBelow b (Bst.insert k t)


insertAbove : Int -> Int -> Tree -> Bool
insertAbove b k t =
    not (allAbove b t && k > b) || allAbove b (Bst.insert k t)
```

Once both are proved, a full check uses them, and the rule's answer names them: "using the proved checks
Lemmas.insertAbove, Lemmas.insertBelow". The rule stays proved only while they do. An unproved rule of a recursive
function suggests which checks to write.

For state-machine induction, write two ordinary laws: the initial state satisfies the invariant, and every input/state
pair satisfying it preserves it for one step. This proves finite-step preservation, not termination, liveness,
environmental assumptions, or that the invariant describes all reachable states.

## Rules on types

Put `invariant PATTERN -> CONDITION` immediately after an opaque custom type, at column one. Several invariants may
guard a type. Names are `Type.invariant1` in source order; result obligations are `Module.function/Type.invariant1`.
Ordinary Bool helpers and application types named `Rule` or `Contract` have no special meaning.

All rules are assumed together of every argument of that type, and proved separately of results. A rule must guard an
opaque type in its declaring module; transparent or foreign-declared types are errors, never silently ignored.
Contradictory rules permit no proof because no value satisfies them all. Compiled guards count admissible cases
separately from generated attempts, including in isolated workers and shrinking. Zero is reported as "none met the
assumptions", never as passing cases.

Every exposed function producing the type, directly or inside Maybe, Result, tuples, records or lists, must keep its
rules assuming them of such arguments. Lists are checked to a bound and reported as proved up to 3. Values must keep
rules too. Cross-module callers use real implementations, including compiled replay. Pure forwarding expressions may
compose currently proved contracts without expanding providers. Arguments must be assumed-valid parameters, constants,
safe data wrappers or other proved forwarding calls, not arbitrary scalar computations or freshly constructed guarded
values. Rule consistency and coverage are still checked.

A caller cannot be proved while any transitive provider contract it relies on is refuted or unknown. A full check can
still prove it from the provider's code alone, without that contract, which is then reported by itself. A failing caller
gets its own compiled counterexample when possible; otherwise the diagnostic leads with the failing provider and rule
or names the unknown prerequisite. Provider-answer changes invalidate dependent answers.

## Rules about records

An `invariant` after the type alias of a record holds wherever the signature of a top-level definition says that name.
It is a `requires` for an argument and an `ensures` for the result, without writing either:

```elm
type alias Account =
    { owner : String, balance : Int }
invariant account -> account.balance >= 0


type alias Model =
    { accounts : List Account, chosen : Maybe Account }


rename : String -> Account -> Account
rename owner account =
    { account | owner = owner }
```

- The name is also found inside other names, such as `Model`, in every module that uses them, and inside records,
  tuples, `List`, `Maybe`, `Result`, `Array` and `Dict`, and custom types without type variables, such as a `Msg`.
- A signature that says `Model` therefore keeps the rule of every `Account` in it. Messages say which one is wrong:
  `Account.invariant1 of result.accounts`.
- What a `Program` gives `update` and `view` was made by `init` or `update`, and those are asked.

It is not asked of:

- A definition without a signature, a signature inside a `let`, or a record that is only given by its fields. As soon as
  its value goes to a place that says the name, it is asked there.
- A name inside another type, such as `Decoder Account` or `Task String Account`. **Nothing checks what comes from
  outside this way.** Decode into a plain record, and check it before calling it an `Account`:

```elm
right : { owner : String, balance : Int } -> Maybe Account
right given =
    if given.balance >= 0 then
        Just given

    else
        Nothing
```

## Review changes

Step rules can take a message and before-model and compare the after-model as ordinary multi-argument Bool laws.
The review lists type rules, each step's touched model fields and effect producers.

For example, from this repository:

```bash
dotelm prove --project examples/contracts --review /tmp/dotelm-docs-guides/review.md --since HEAD
```

The review compares with the project at the git commit selected by `--since`: removed or changed rules and conditions,
with text before and after; conditions no longer proved; new unknowns; and what steps may now touch. Without `--since`,
every rule is listed as new. The review informs and never blocks a build.

## Limits

A full check is deliberately incomplete. Reaching a limit gives an unproved answer, never a proof:

- Recursive enumeration: 512 shapes and 20,000 parts. Full sampling: 4,096 cases and a 2,000 ms aggregate deadline per
  property, plus the worker's per-evaluation timeout.
- A case whose calls go deeper than there is room for (F007). How deep that is depends on the computer.
- Shrinking: 1,024 compiled attempts. Induction: eight arguments, sixteen constructor cases and a two-second step-query
  budget, with the expression and solver limits still applying.
- 128 core nesting and symbolic evaluation levels; 200,000 expanded expressions before compiled sampling and 20,000 during
  symbolic execution; 256 input-type expansions (instantiated types, not just names).
- 4,096 symbolic input bits per property.
- z3 queries: a wall-clock timeout including input transmission, 1 MiB of term text, 20,000 terms and 512 MiB of memory.
  Expired queries have their whole process tree killed and reaped.

## Verification report contract

`dotelm test` ([test.md](test.md)) uses a separate version-2 report, with unit, fuzz, snapshot and proof evidence. Text
says what did not pass and counts the rest; JSON has every fact, with the exit decision and the release decision.
Missing evidence is `null`, never an invented zero. Every result retains its complete source range, expected/found/hint,
evidence basis, dependencies and any seed, arguments, shrink bounds, diff or reviewed exception reason.

An executed success is V001; a sampled fuzz success remains Q004, not a proof. Failures, crashes, resource exhaustion,
skips and incomplete execution exit 1 and block release. Invalid requests, including an empty suite, exit 2. Proof-only
unknowns warn without failing executable verification, but need reviewed release exceptions; a fuzz test that passed
needs none. Only Q004–Q006 properties can use such exceptions; refutations and harness bugs cannot. A selected or incomplete report never authorizes release.
This model does not change the version-1 output or stricter exit policy of `prove`, `mutate` or `inspect`.

## Release builds

The build option `--release` runs full checks before building. Every condition, type rule and check must be proved:

- A failure blocks the build with its counterexample.
- An unproved property (tested, still checking, not checked) blocks it unless `release-exceptions.json`, beside
  `elm.json`, lists the property with a reason:

  ```json
  [{ "property": "Bst.insert/Tree.invariant1", "reason": "search order proved by hand in review 12" }]
  ```

  Output names every property released this way. A person reviews the file; tools never add to it.
- An entry for a now-proved or nonexistent property blocks the build until removed, keeping only needed exceptions.
- When the project has Elm tests ([test.md](test.md)), every one must run and pass. A skipped test blocks the build.

Without `--release`, builds are not gated; an unproved property is a development warning. Select the project with
`--project` and the output file with `--out`.

## Run checks

The `prove` subcommand checks `src/`, `checks/` and `tests/` as separate roots. Module names must be unique across them.
Use `--project` to select the project, and `--format` for `text` or `json`. `--library` can be repeated for library
folders. The answers are those of `dotelm check`, but each run starts from nothing.

Exit 0 means every discovered property was proved; 1 means a refutation, unknown or Elm source error; 2 means an invalid
request, including no properties. Text and version-1 JSON carry path, range, expected, found and hint. Structured status
codes are Q001, Q002, Q004, Q006 and Q007.
Q002 includes Elm counterexample arguments and the compiled failure in `found`.
Q003 is reserved for prover bugs. See [codes.md](codes.md).
