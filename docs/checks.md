# Checks on functions

Write a check as an exposed function returning `Bool`, in a source path with a `checks` or `tests` component.
It must be true for every argument. Use concrete annotations: a polymorphic property is unknown, not silently
specialised. Expose only laws, not Bool-returning helpers.

```elm
module Arithmetic exposing (increment)

increment : Int -> Bool
increment number =
    if number < 9223372036854775807 then
        number + 1 > number
    else
        True
```

## Answers and their basis

| Code | Answer | What it means |
| --- | --- | --- |
| Q001 | Proved | No input that the proof knows of gives `False` or a fault |
| Q002 | Fails | The shown case failed in compiled code, or the proof found a possible failure against a result from .NET or at a step that makes a value of a named type |
| Q004 | Tested, not proved | No case that was run failed, and no proof was found |
| Q006 | Not checked | Nothing ran, or no case met what the rule requires. The answer says why. Write a test of what the rule says |
| Q007 | Proved, but not about your code | It would hold whatever the code did: the check uses no function from `src/`, or the `ensures` never mentions `result` |
| Q003 | Prover bug | The prover contradicts itself. Report it, and do not act on it |

- **What a proof rests on:** the meaning of the language as the compiler has it, the compiler and runtime that carry it
  out, the reviewed functions in `DotElm.Core`, and the solver z3. No second program has checked it.
- **`Int` is always 64 bits in a proof,** and a result that does not fit is a fault.
- **Failures in Elm code are run again.** Their arguments are made as small as they can be, and run again in compiled
  code. A solver example that does not fail there is told as a prover bug. For a rule that rests on an untested .NET
  result, the refusal instead shows a possible result, not a run of that code. A refusal at a step that makes a value
  of a named type is about that step and its possible inputs, not a replay of the whole program.
- **Cases that pass are never a proof.** For lists the answer can say "proved up to 3 list elements".
- **`dotelm check` counts Q006 as `NOT CHECKED`,** except when it refuses a named type rule that it could not
  check. That Q006 is an error, and a release exception cannot waive it. Q007 counts as proved.

### Why a rule is not proved

`dotelm prove --project DIR --why NAME` says it for a definition, or for one rule as the messages name it:

```text
src/Main.elm:51:9: callsHalf/requires1 of Main.half
  Known
    number > 10
    argument1 = number - 20
  Asked
    argument1 >= 0
  Tried
    writing the calls out in place: z3 found it false for number = 19
```

- **Known** is what the branches, names and conditions around that place say. When something that you know is missing
  there, say it in the code: with a test, a `requires`, or the `ensures` of what is called.
- **Asked** is what has to hold there.
- **Tried** has each way and what came of it. `z3 found no proof` means that the rule may be false, or too hard. `not
  asked` means that the rule needs something that the prover can't look into, which is named.

It tells only what stayed open, or all of it when everything is proved. A rule that no condition could be made of has
only its message. `--z3` adds the text of each question to z3, with the answer, and `--format json` gives the same in
fields. `--list` has a line for each definition with a rule: `proved`, `tested`, `open`, `refused` or `false`.

## Which rules to write

A rule takes more work than a test. Write one where a mistake costs much, and tests for the rest.

| What must hold | Where to write it |
| --- | --- |
| Of every value of a type | `invariant` in a type alias or a type that hides its constructors |
| Of what a function gives | `ensures`, before its body |
| Of what a function is given | `requires`, before its body; every caller is checked |
| Between several functions | a function in `checks/` that gives a `Bool` |
| For one example | a test in `tests/` |

A rule that is tested and not proved is worth having, and only a release asks for more. These are often not proved, and
a program should not be rewritten for them:

- **Rules about what is in a text,** or about `Float`. Whether a text is a given one, such as `name /= ""`, or the same
  as another, such as `account.owner == owner`, is proved.
- **Rules about a sum over a list,** or its length: it can pass the largest `Int`.
- **Laws about a whole list,** such as that sorting keeps its length. That `List.all` holds for a list is proved, and
  what each step of a fold keeps, see [every item of a list](#every-item-of-a-list).

When a rule fails only for enormous numbers, say how large a number can be: with a `requires`, or better with an
`invariant`, such as `count <= 500`.

## Function contracts

Put `requires CONDITION` and `ensures CONDITION` before the body of a top-level definition
([language.md](language.md#conditions)). This is what is proved:

| Condition | Proved | May count on |
| --- | --- | --- |
| `ensures` | for every result, and that it never faults itself | all `requires`, and the invariants of the arguments |
| `requires` | at every place that uses the function, also in private definitions and in other conditions | what is known at that place, from branches, matches and names |
| `requires` in a rule under `checks/` | for every rule that calls it | |

- **A rule with `requires`** is proved and tried only for the arguments that meet it.
- **Conditions that contradict each other** prove nothing, and the answer says so.
- **A function that is passed on,** or given only some of its arguments, is checked for all arguments that are left. When
  it goes into a value that a proof can't look into, as in `Decode.map2 orderFrom Decode.int lineFromJson`, its named
  rules are checked for what the other arguments give.
- **A value** without arguments can have `ensures`.
- **Names for the rules** go above them. `returns` names the result or its parts, and `let` anything else. The body can't
  use them:

  ```elm
  scan inputs state =
      returns ( next, outputs )
      let
          tooHot =
              inputs.temperature >= 60
      ensures not outputs.heater || not tooHot
      ensures not inputs.stopPressed || next == start
      ...
  ```

- **A function with only `requires`** has no answer of its own. Those who call it have.
- **A broken condition** is run again in compiled code, and shown with the arguments and the place of the call.

The answers have these names, in the order of the source, and quote the condition:

| Name | For |
| --- | --- |
| `Module.function/ensures1` | what the function gives |
| `Module.caller/requires1 of Module.function` | what the caller passes |

### Using what another function promises

A proof can use the promises of a function in place of its code, once they are proved, and all that they need as well:

- It works for results that are numbers, texts, `Bool` and data that does not contain itself.
- The same call always gives the same result, and otherwise the result can be anything that the promises allow.
- An example against the rule that rests on such a result is no failure. Only one that fails in compiled code is.
- When the promise changes, the answers that used it are worked out again.
- For results that are lists, or contain themselves, see [opening calls](#opening-calls-a-step-at-a-time).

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

| A rule takes | |
| --- | --- |
| `Int`, `Bool`, `()`, tuples, closed records, `Maybe`, `Result`, custom types that do not contain themselves | proved |
| `String` | proved when the rule only passes it on or compares it as a whole |
| Lists, and types that contain themselves | proved [in these ways](#lists-and-recursive-data) |
| `Dict` and `Set` | proved when the rule is about all items, and the function goes through them, as `Dict.map` and `Dict.values` do; otherwise run |
| `Float`, `Char`, `Array` | run with values of these, and not proved |

| A rule uses | |
| --- | --- |
| Constants, calls, `let`, records, constructors, `case`, `if`, comparisons, `==` | proved |
| `+`, `-`, `*`, `negate`, `//`, `modBy`, `remainderBy` | proved, with overflow as a fault |
| `^` | run, and not proved |
| Text and `Char` functions | mostly run, and not proved, unless the code [makes the same test](#what-a-reader-gives) |

- **Two unknown numbers multiplied or divided** are first tried with what is always true of the result: a remainder is
  less than its divisor, more divided by the same is never less, and such. That proves most rules of this kind. One that
  needs more may stay open, such as that `n - modBy k n` never gets less when `n` gets more.
- **Texts that are tried** have spaces, capitals, numbers and characters beyond ASCII among them.
- **`Float` values that are tried** are ordinary fractions: never infinity, nor `0 / 0`.
- **Texts, characters and fractions written in the code** are equal when they are the same. Two different texts or
  characters are different. Nothing else is known of a `Float`.

### Function arguments

When a rule takes a function:

- **Cases run** with small functions that give one of two results, depending on one argument. A function whose result
  breaks a rule of its type is not used.
- **A proof** holds for every function that ends, never faults, and gives the same result for the same argument. That
  the functions you really pass are like that is not proved.

## Opaque values

A proof cannot look into a type of .NET, or one whose constructors are hidden from the rule:

- Such a value is equal to itself. Whether two of them are equal is not known, also when the same call made both.
- A top-level value, such as `Cmd.none`, is the same one everywhere.
- **A decoder of elm/json** is such a value. What `Json.Decode.decodeString` gives is any value of the decoder's type:
  `Ok count -> if count >= 1 then …` is proved, and a rule that believes `count` is not. When the decoder holds a
  function that can fault, such as `Decode.map (\number -> number * number)`, the rule stays open. The invariant of a
  type that the decoder gives [is known](#what-a-reader-gives).
- **A function written in .NET** can give any value of its type, and another one each time. A rule that rests on that
  value is refused until the program tests it. When the solver finds a case, the refusal shows the rule's inputs and
  up to three calls with possible results. It marks parts it does not know, such as the rest of a list. When the
  function is given one of yours, the rule stays open.
- Cases can run with data whose constructors are hidden, as long as it is Elm. With a type of .NET they cannot.

So a check of `update : Msg -> Model -> ( Model, Cmd Msg )` can prove what is true of the model, and compare the command
only with itself.

## Lists and recursive data

A full check tries these ways, one after the other. The first two hold for data of any size:

1. [opening calls a step at a time](#opening-calls-a-step-at-a-time)
2. [induction](#induction)
3. lists of at most 3 items: the answer is then "proved up to 3 list elements", which is no proof for longer ones
4. running cases in compiled code

Cases of data that contains itself:

- They begin with the smallest, and have at most 3 constructors and list items in all arguments together.
- Numbers in them include equal ones and neighbours.
- For a type with hidden constructors they are made with the functions that its module exposes, and are shown as such
  calls. A call that breaks a `requires` makes no value: the case is left out, and the answer says how many were not.
  Only when no function can make a small one, or the rule is about a function that the module does not expose, they are
  made with the constructors.
- They run in a process of their own, which is stopped when it takes too long.
- A failing case is made smaller until no smaller one fails.
- The answer says how many cases ran and how large they were. When none could be made, it says that.

### Opening calls a step at a time

A full check first tries a way to prove that needs no cases to run. A call of a function that calls itself is taken as a
name for its result. What is known of that result is added in steps: first the function's definition, opened once for
that call, then once more for the calls inside it. Lists and other data can have any size.

This proves rules such as these, by induction where needed:

```elm
appendInAnyOrder : List Int -> List Int -> List Int -> Bool
appendInAnyOrder first second third =
    (first ++ second) ++ third == first ++ (second ++ third)
```

Rules can use `++` between lists and the functions of `List` that are written in Elm, such as `List.map`, `List.filter`,
`List.foldr` and `List.take`. A rule about a list of any length is often proved only when it calls itself on the rest:

```elm
mapOfJoined : List Int -> List Int -> Bool
mapOfJoined first second =
    ensures result && List.map half (first ++ second) == List.map half first ++ List.map half second
    case first of
        [] ->
            True

        _ :: rest ->
            mapOfJoined rest second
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

A function that calls itself is proved by taking for granted that its calls on something smaller are right. Every such
call has to get a smaller argument, one of these:

- a part of a list or of a custom type
- an `Int` that is never negative and gets less each time

| What is proved this way | Example |
| --- | --- |
| A rule that calls itself | a `Bool` function that goes through a list |
| The `ensures` of a function that calls itself, and the rules of the type it gives | an `insert` that `requires` a positive value keeps a tree in which every value is positive |
| A rule that looks at the first item of a list, and no further | the statements left in `Working String (List String)` |
| A rule about a function that goes along a list to its end | appending gives nothing only when both were empty |

- **Where such a function calls others,** the proof uses what those are already proved to promise. A new proof can then
  settle rules that waited for it.
- **Of the rest of a list** the proof knows only that the same function gives the same result for it.
- **A step that cannot be proved** is no failure of your program. Only a case that fails in compiled code is.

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

`rename` needs `right account`, and here that is asked for the items of `accounts` only. Write the rule itself with
`List.all`. It is followed through:

- `map`, `filter`, `filterMap`, `concatMap`, `concat`, `append`, `take`, `drop`, `reverse`, `sort`, `sortBy` and `head`
- a `case` with `first :: rest`
- small functions of your own
- a list in a record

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
    invariant money -> money.balance >= 0
    { owner : String, balance : Int }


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
insertBelow limit key tree =
    not (allBelow limit tree && key < limit) || allBelow limit (Bst.insert key tree)


insertAbove : Int -> Int -> Tree -> Bool
insertAbove limit key tree =
    not (allAbove limit tree && key > limit) || allAbove limit (Bst.insert key tree)
```

Once both are proved, a full check uses them, and the rule's answer names them: "using the proved checks
Lemmas.insertAbove, Lemmas.insertBelow". The rule stays proved only while they do. An unproved rule of a recursive
function suggests which checks to write.

### Rules about steps

For a program that goes from state to state, write two rules:

1. The first state is right.
2. From every state that is right, every message leads to one that is right.

Together they say that every state the program can reach is right. They do not say that it ever gets anywhere, nor that
the world outside does what you expect. A rule can also take the message and the state before, and compare them with the
state after.

## Rules on types

Put `invariant PATTERN -> CONDITION` right below the `=` of the type, as with the rules of a function. The cases then all
begin with `|`, and the module hides them:

```elm
type Percent =
    invariant (Percent number) -> number >= 0 && number <= 100
    | Percent Int
```

A type can have several rules. This holds for them:

| Who | What the rules mean |
| --- | --- |
| A function that takes the type | may count on all of them |
| An exposed function that gives the type, also inside `Maybe`, `Result`, tuples, records or lists | has to keep each of them |
| An exposed value of the type | has to keep each of them |

- **The names** are `Type.invariant1` and so on in the order of the source, and `Module.function/Type.invariant1` for
  what a function gives.
- **An invariant on a type that shows its constructors,** or on a foreign type, is an error.
- **Rules that contradict each other** prove nothing, because no value keeps them all.
- **Cases that break a rule of their type** are left out and not counted. When none is left, the answer is "none met the
  assumptions".
- **A list that a function gives** may be proved only for up to 3 items, and then the answer says so.

When a function relies on a promise that is broken or still open:

- It is not proved with that promise. A full check may still prove it from the other function's code alone.
- When it fails, it gets an example of its own if there is one. Otherwise the answer names the function and rule that it
  waits for.
- When the answer about that promise changes, those that rest on it are worked out again.

## Rules about a type alias

An `invariant` below the `=` of a type alias holds wherever the signature of a top-level definition says that name.
It is a `requires` for an argument and an `ensures` for the result, without writing either:

```elm
type alias Account =
    invariant account -> account.balance >= 0
    { owner : String, balance : Int }


type alias Model =
    { accounts : List Account, chosen : Maybe Account }


rename : String -> Account -> Account
rename owner account =
    { account | owner = owner }
```

The alias can also name one value, such as a number or a text:

```elm
type alias Quantity =
    invariant quantity -> quantity >= 0 && quantity <= 1000000
    Int


take : Quantity -> Quantity -> Quantity
take many onShelf =
    min many onShelf


add : Quantity -> Quantity -> Quantity
add one other =
    min 1000000 (one + other)
```

- Without the `min`, `add` is refused with two quantities whose sum is too large.
- **A `Quantity` is still an `Int`.** A `Price` is accepted as a `Quantity` when every price keeps the rule of
  quantities. Where that would be a mistake, use a custom type that hides its constructor.
- An alias with type variables, or of a function, can't have an invariant.

It is found in more than the name itself:

- The name is also found inside other names, such as `Model`, in every module that uses them, and inside records,
  tuples, `List`, `Maybe`, `Result`, `Array` and `Dict`, and custom types without type variables, such as a `Msg`.
- A signature that says `Model` therefore keeps the rule of every `Account` in it. Messages say which one is wrong:
  `Account.invariant1 of result.accounts`.
- What a `Program` gives its callbacks comes from the first model, later models and messages. The check asks what
  those callbacks make together, so a callback can count on the rules of the model and messages that it receives. That
  holds when the signature of the program names their types, as `Program () Model Msg` does.
- The flags of a `Program` come from outside, where nothing checks a rule. So a `Program Account Model Msg` is refused,
  and so is an `init` that takes an `Account`. Take a plain record or a Json value, and test or read it in `init`.
- A named result payload, such as `Account` in `Decoder Account` or `Task String Account`, is checked where it is
  made. The check follows free type variables by position in calls to Elm and reviewed primitives, including
  through a callback and into the fields of a message. It uses a named callback's proved result rules only when
  the arguments meet the rules of its signature. A result rule that cannot be checked still refuses the
  definition.
- An opaque argument with a named rule is checked wherever it is passed to a written call, even when the caller has
  no result rule of its own. If the function is passed on and no proof checks what it receives, the use is told as
  Q006 `NOT CHECKED` rather than an error.
- A type of your own can hold a function that needs a rule, as `lineCodec = Codec.codec lineFromJson lineToJson` does.
  The codec itself is right. The rule is asked wherever a value goes into it, also in another module and through your own
  functions: `Codec.encode lineCodec line` asks it of `line`.
- That needs the codec in sight. It is refused where it goes to a place that can't be followed: into a function of a
  library, as in `List.map write [ lineCodec ]`, into a constructor, to a function that is itself an argument, or to a
  definition whose signature says a type without the rule. Then the message is "nothing checks what lineCodec is given".

It is not asked of:

- A definition without a signature, a signature inside a `let`, or a type that is written without the name, as `Int` or
  the fields of a record. As soon as its value goes to a place that says the name, it is asked there.
- What comes from unreviewed .NET code is not trusted. Read a plain record and check it before calling it an `Account`:

```elm
right : { owner : String, balance : Int } -> Maybe Account
right given =
    if given.balance >= 0 then
        Just given

    else
        Nothing
```

### What a reader gives

Nothing is known of a text that a program reads. But only a `Decoder Line` gives the `Line`, and the rule was asked where
that decoder was made:

```elm
total : String -> Int
total text =
    Json.read (Decode.list lineFromJson) text |> Result.withDefault [] |> List.map amount |> List.sum
```

`amount : Line -> Int` needs lines that keep their rule. The proof follows the value back: through `List.map`,
`Result.withDefault` with its `[]`, `Json.read` and `Decode.list` to `lineFromJson`. It goes through functions that work
for every type, patterns, `let`, `>>`, and your own functions. It ends at a value that is changed on the way: that one has
to keep the rule by itself.

- **A test in the code is enough** when it is the rule, also when the prover knows nothing of what is tested. After
  `if String.trim name == name then`, a rule with `String.trim name == name` is proved for that `name`. Every derived
  reader makes such a test. A small function that gives a `Bool`, such as `isName name`, is looked into.
- **The rule of a result also says that the function never faults.** For a value that is followed back, that holds when
  nothing it reaches can fault. A calculation with whole numbers can, also when a test before it says that it won't. A
  function whose own rule is proved never does, and neither do these of the libraries:
  - `List` without `sum`, `product` and `range`
  - `String` without the functions that take a number, such as `repeat` and `left`
  - `Maybe`, `Result`, `Tuple`, `Dict` and `Set`
  - `Json.Decode`, and `Json.Encode` without `encode`
- **Not followed** are a value that comes back out of a type of your own, such as `Two line other`, and the result of a
  function that calls itself, when that result is needed to show the rule. Then the rule is tested.

## Review changes

For example, from this repository:

```bash
dotelm prove --project examples/contracts --review /tmp/dotelm-docs-guides/review.md --since HEAD
```

The review compares with the project at the git commit that `--since` names, and lists:

- rules and conditions that were removed or changed, with the text before and after
- conditions that are no longer proved, and new ones that are not
- what each step may now touch

Without `--since`, every rule is listed as new. The review informs and never blocks a build.

## Limits

A full check is deliberately incomplete. Reaching a limit gives an unproved answer, never a proof:

| Work | Limit for each rule |
| --- | --- |
| Running cases | 4,096 cases and 2 seconds in all, and a limit for each case |
| Shapes of data that contains itself | 512 shapes and 20,000 parts |
| Making a failing case smaller | 1,024 tries |
| Induction | 8 arguments, 16 constructors, and the limit of a question to z3 for a step |
| Expressions | 128 deep; 200,000 parts once calls are opened, and 20,000 in a proof |
| Types of the input | 256, each with its own type arguments |
| Size of the input in a proof | 4,096 bits |
| A question to z3 | 8 million of its steps, 1 MiB of text, 20,000 terms and 512 MiB of memory |

The steps of z3 are counted, so a slow computer proves the same as a fast one. After 10 seconds z3 is taken to hang.

A case whose calls go deeper than there is room for ends with F007. How deep that is depends on the computer.

## Verification report contract

`dotelm test` ([test.md](test.md)) has a report of its own, version 2. As text it says what did not pass and counts the
rest. As JSON it has every fact, and `null` where something is not known.

| Result | Exit | A release |
| --- | --- | --- |
| A test that passed (V001), or a fuzz test (Q004, no proof) | 0 | goes on |
| A failure, a crash, a limit that was reached, a skipped test | 1 | is stopped |
| Nothing to run, or a wrong request | 2 | is stopped |
| A rule that is not proved (Q004, Q006) | does not count | needs an exception with a reason |
| A rule that fails, or a prover bug | | is stopped, and no exception helps |

A report about only some of the tests never allows a release. `prove`, `mutate` and `inspect` have version 1 of the
report, and exit with 1 for a rule that is not proved.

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

`dotelm prove --project DIR` gives the answers of `dotelm check` about the rules, and starts from nothing each time. It
looks in `src/`, `checks/` and `tests/`, where each module needs a name of its own.

| Exit | Meaning |
| --- | --- |
| 0 | every rule is proved |
| 1 | a rule fails or is not proved, or the Elm code has an error |
| 2 | the request is wrong, or there are no rules |

`--format json` gives the place, what was expected, what was found and what to try. For Q002, `found` explains the
failure in compiled code or the case against the rule that trusts a .NET result. The codes are in [codes.md](codes.md).
