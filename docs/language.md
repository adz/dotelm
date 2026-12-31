# The language

Write Elm 0.19 modules, and compile them for .NET, or through C (`dotelm build --help`). The complete syntax is in
[grammar.md](grammar.md). Application code can also state conditions without changing execution:

```elm
module Counter exposing (increment)

increment : Int -> Int
increment number =
    requires number < 9223372036854775807
    ensures result > number
    number + 1
```

See [checks.md](checks.md) for proving it.

Elm has none of these; each is explained in its own place:

| Addition | For | More |
| --- | --- | --- |
| `requires`, `ensures`, `invariant` | conditions that are proved | [checks.md](checks.md) |
| `deriving Json` | code that a library writes for a type, such as reading it from JSON and writing it | [deriving.md](deriving.md) |
| `do` | steps one after another | below |
| `$"Order {number}"` | a text with values in it | below |
| `needs` | what a `Task` may reach outside | below |
| `_` | a part that is still to be written | below |

## Code written for a type

```elm
type alias Line =
    deriving Json
    invariant { count } -> count >= 1
    { name : String, count : Int }
```

`deriving Json` gives this module `lineFromJson` and `lineToJson`, and `lineFrom` because the type has a rule. The
library writes them as ordinary Elm while the project is compiled, and `dotelm derived Line` shows them. A library of
your own can write code in the same way: [deriving.md](deriving.md).

## Accepted Elm

Elm 0.19 as its own compiler accepts it. Tests compare it with the official Elm **0.19.1** compiler:

- syntax and indentation
- modules and exposing lists
- opaque types
- inference with let-polymorphism
- extensible records
- constrained type variables: `number`, `comparable`, `appendable`, `compappend`
- exhaustive `case`

These parts are different or missing:

| Part | Here |
| --- | --- |
| The elm/\* packages | compile from unmodified source. Their JavaScript and effect managers are replaced by .NET |
| Operators | only elm/\* packages may declare them, as in Elm |
| JavaScript kernel code, elm/browser | not supported |
| Ports | are checked, but a program that uses one is not made |
| Foreign modules | an addition, for libraries only |
| `Process.spawn` | on .NET the child may run before its parent waits or ends |
| `Char.fromCode` | gives `�` for half of a surrogate pair, because that is no character |

In Elm on JavaScript the child cannot run until the parent waits or ends. Here `Process.kill` immediately after
`Process.spawn` can stop work that is still pending, but cannot undo work the child has already done.

### Character casing

A `Char` holds one Unicode code point. `Char.toUpper` and `Char.toLower` use Unicode 17 default mappings, regardless of
locale. If a mapping would give several characters, the input stays as it is. For example,
`Char.toUpper 'ß'` is `'ß'`, but `String.toUpper "ß"` is `"SS"`. Elm on JavaScript can return several characters in a
`Char`. The locale-named `Char` functions use the same mappings as `Char.toUpper` and `Char.toLower`.

### Two imports of one type

One rule is stricter. Naming the same type in two imports, as in `import A exposing (T)` and `import B exposing (T)`, is
an error, where the official compiler silently takes the last one. For code written elsewhere, a project can have a
warning instead, and then the last import counts here too. In `dotelm.json`, beside `elm.json`:

```json
{ "repeatedImports": "warn" }
```

### Two modules with one name

A project can have a module with the same name as one that comes with dotelm, such as `Parser`. An import then means the
first of these that there is:

1. the project's own
2. the one of a library that the project uses
3. the one that comes with dotelm

Only the names of elm/core's modules cannot be used again (R003).

### Types

- An `Int` never becomes a `Float` by itself.
- Two custom types are always different, also with the same constructors. Aliases and records are the same when their
  parts are.
- There is no value restriction as in ML.
- **A type variable of an outer annotation** means the same in an annotation inside it, also `number` and the rest of an
  extensible record. A new name there is a type variable of its own.
- **Annotations beside each other** have nothing to do with each other, and an outer definition without an annotation
  gives no names to what is inside it.

## Texts with values

A `$` before a single-line string puts values into it. This is an addition to Elm:

```elm
line : Int -> String -> String
line number status =
    $"Order {number}: {status}"
```

Any expression can stand between the braces, also one with strings of its own:

| Its type | What the text gets |
| --- | --- |
| `String` | the text itself |
| `Int` | what `String.fromInt` makes of it |
| `Float` | what `String.fromFloat` makes of it |
| `Char` | what `String.fromChar` makes of it |
| any other | an error (T005): turn it into a `String` with a function of your own |

- **Where nothing else says what a value is,** a number is an `Int`, and anything else is a `String`.
- **A brace that belongs to the text** is written twice: `$"{{ {number} }}"`.
- **A value that starts with a brace,** such as a record, needs a space before it: `$"{ { a = 3 }.a }"`.
- **Escapes** such as `\n` work as in any string.
- **Triple-quoted strings** can't have values in them.

## Steps

A `do` at the end of a line begins a list of steps, one below the other. This is an addition to Elm, known from
Haskell:

```elm
copy : String -> String -> Task FileSystem.Error Int
copy from to = do
    found <- FileSystem.readAllText from
    let text = String.trim found
    Files.writeAllTextAtomic to text
    Task.succeed (String.length text)
```

| A step | What it does |
| --- | --- |
| `NAME <- STEP` | Does the step and names what it gives. A pattern such as `( a, b )` can stand there too. |
| `_ <- STEP` | Does the step and leaves what it gives. |
| `STEP` | Does a step that gives `()`. |
| `let NAME = VALUE` | Names a value. It has no `in`, and several can stand below each other. |

The last line is a step without a name, and gives the value of the whole. All steps begin in the same column.
An `if` or `case` can be a step, and its branches can have a `do` of their own.

A `do` works for every type whose module has a function `andThen` of the usual form, such as `Task`, `Maybe`, `Result`,
`Json.Decode.Decoder`, and types of your own. It means what `andThen` means when it is written out: when a step fails,
the steps after it are left out, and the whole fails in the same way. All steps have the same type, apart from what
they give, so their errors have one type as well. `List` has no `andThen` (T007).

What follows a step belongs to that step alone. So `|> Task.onError …` on the last line does not see the failures of
the lines above it. To handle those, give the steps a name of their own and put `Task.onError` where that name is used.

As an argument, a `do` needs `<|` before it or round brackets around it. Where nothing further in follows on the next
line, `do` is an ordinary name.

## Gaps

Write `_` where you do not know yet what belongs there. This is an addition to Elm too:

```elm
total : { sum : Int, tax : Int } -> Int
total order =
    order.sum + _


withTax : Int -> Int
withTax sum =
    sum + sum // 10
```

`dotelm check` says what the gap needs, which names fit, and which functions give such a value (T006):

```text
src/Main.elm:6:17: T006: expected Int; found a gap. These fit: order.sum : Int, order.tax : Int. These functions give one: withTax : Int -> Int.
```

It looks in this module and in those it imports. For types that need no import, such as `Int` and `Maybe`, it tells only
functions of your project, because dozens in the libraries give one.

Rules of your project about the missing value come with it, each with its place: what the function `ensures` of its
result, what a function `requires` of this argument, and the invariants of the type. For `account |> deposit _`:

```text
src/Main.elm:11:14: deposit requires amount > 0
```

A program with a gap does not run. The rest of it is checked as usual, so gaps can be filled one at a time.

## Conditions

| Written | Where | For |
| --- | --- | --- |
| `requires CONDITION` | before the body of a top-level definition with arguments | what callers must pass |
| `ensures CONDITION` | before the body of a top-level definition | what is true of its `result` |
| `returns PATTERN` | above those rules | names for the result or its parts, for the rules only |
| `let` with definitions | above those rules, without `in` | names for anything else, for the rules only |
| `invariant PATTERN -> CONDITION` | right below the `=` of a type | what is true of every value of the type |

- **A condition is a `Bool`.** It can use the arguments and the names of the module, and not the names inside the body.
- **`result`** is what the function gives, in `ensures` only. Give an argument with that name another one.
- **There can be several,** `requires` and `ensures` in any order, and several invariants in one type.
- **A condition goes on** over the lines below it that are further to the right than its first word.
- **An invariant belongs to** a custom type that hides its constructors, or to a type alias without type variables that
  is no function. Foreign types cannot have one.

An invariant of a type alias holds wherever a signature says its name:

```elm
type alias Account =
    invariant account -> account.balance >= 0
    { owner : String, balance : Int }


withdraw : Int -> Account -> Maybe Account
withdraw amount account =
    if amount > 0 && amount <= account.balance then
        Just { account | balance = account.balance - amount }

    else
        Nothing
```

`withdraw` may count on a right `account`, its callers have to give one, and what it gives back has to be right. A
record with the same fields that no signature calls an `Account` has no rule.
The type can also be a single value, such as `type alias Quantity = Int`.
See [rules about a type alias](checks.md#rules-about-a-type-alias) for where the name is looked for.

Write each comparison in brackets when conditions join several with `&&` or `||`: the formatter puts every operator of a
chain on its own line, and brackets keep each comparison on one line. For example, a `Meter` type can guard its stored
settings and pulse count with this condition:

```elm
type Meter =
    invariant (Meter m) ->
        validSettings m.settings
            && (m.pulses >= 0)
            && (m.pulses <= m.settings.capacity)
    | Meter { settings : Settings, pulses : Int }
```

The first case of a type can have a `|` too, with or without a rule. A case that is added or moved then changes no other
line. Elm's own way stays right, and the formatter keeps the one that you wrote:

```elm
type Payment =
    | Cash
    | Card String
```

Conditions never change what a program does. The words remain ordinary Elm names.
A lone `requires expression` body is an ordinary function call, not a condition without a body. If that function is
absent, the diagnostic asks for the missing body or an ordinary definition. An ordinary multiline application
`requires firstArgument` with an aligned further argument is read as conditions plus a body: conditions win in that
layout, and `dotelm format` never writes it.

## Needs

`needs NAME, NAME` says what a definition can do to the world outside. It stands before the body, with the conditions:

```elm
copy : String -> String -> Task String ()
copy from to =
    needs FileSystem, Terminal
    do
        text <- FileSystem.readAllText from |> Task.mapError FileSystem.describe
        Files.writeAllTextAtomic to text |> Task.mapError FileSystem.describe
        Terminal.writeLine "Copied."
```

An effect is a function that is not written in Elm and gives a `Task`, and it has the name of its module. What is in
`Connection.Raw` has the first part, `Connection`, and what `Files` does needs `FileSystem`. A definition needs the
effects of everything that it mentions, also through other definitions, and also when it only passes a task on or keeps it
in a record.

| Written | What `dotelm check` says |
| --- | --- |
| an effect too little | E001, with the name through which it is reached |
| an effect too much | E002 |
| no `needs`, on a definition that the module exposes, or on `main` | L002, with the line to add |
| no `needs`, on any other definition | nothing: its effects are worked out |

A function that is given a task and runs it needs nothing for that: whoever made the task mentioned it.
`needs` never changes what a program does.

### Missing lines

`dotelm check` asks for two lines that a program does not need and a reader does:

| Line | Where | Code |
| --- | --- | --- |
| a signature | every definition at the top level | L001 |
| `needs` | every definition with effects that the module exposes, and `main` | L002 |

- **Each message has the line to add,** and `dotelm check --fix` writes all of them.
- **`dotelm test --fix`** writes them too, before the tests run.
- **Only `check` asks.** `run`, `build` and `test` take the program without them, and it means the same.
- **The libraries of others** are not asked.
- **For code written elsewhere,** a project can have warnings instead. In `dotelm.json`, beside `elm.json`:

```json
{ "missingLines": "warn" }
```

## Source layout and errors

What is allowed:

- **Names** start with a letter of any script, and go on with letters, the digits 0 to 9 and `_`.
- **Numbers** have the digits 0 to 9, and no extra zeroes in front.
- **A field name** follows its dot at once, without a space or a comment.
- **After the `|` of a record** there is at least one field, in an update and in a type.
- **Without a module line** a file is `module Main exposing (..)`.
- **A definition goes on** over the lines that are further to the right than its start. The definitions of a `let` and
  the branches of a `case` start in the same column.
- **Brackets and expressions** can be 128 deep. An `else if` does not count for that.

An error says where it is, what was expected, what was found and what to try. Several errors come together, as text or
as JSON. A definition that cannot be read gives one error, and the ones after it are still checked.

## Meaning, where Elm leaves it to JavaScript

| | Here | Elm in a browser |
| --- | --- | --- |
| `Int` | 64-bit; overflow crashes | A double, exact to 2^53 |
| `Float` | IEEE double | The same |
| `Char` | One Unicode code point | The same |
| `String` | UTF-16, compared by code unit and never by culture | The same |
| `Bitwise` | 32-bit | The same |
| `x // 0`, `modBy 0 x` | As elm/core defines: `0`, and a crash | The same |
| `round -2.5` | `-2` | The same |

Anything that reasons about programs, including the prover, uses these meanings, overflow included.
[Checks](checks.md) are ordinary exposed Bool definitions in `checks/` or `tests/`: proved, refuted with compiled
counterexamples, or unknown. Bounds and unsupported meanings never silently become proofs.

Deep recursion must not end the process. Self-recursive tail calls become loops, as in Elm.

## Integer overflow

`+`, `-`, `*`, `^`, `negate`, `abs` and `//` on `Int` crash when the result does not fit in 64 bits, as `modBy 0` does.
They never give a wrong number. What a crash means for a running program is its interpreter's decision.

A `let` works out its values even when nobody uses the result. A call works out its arguments even when it ignores them.
Compiled programs may leave out such work only when it cannot crash, run forever or log. The work that stays runs in the
same order, in release builds too. Functions that nothing calls need not run.

- The check may be left out only where the compiler has proved the result fits.
- Code that wants wrapping, such as a hash, calls separately named functions.
