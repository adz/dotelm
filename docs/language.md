# The language

Write Elm 0.19 modules, and compile them for .NET, or through C (`dotelm build --help`). The complete syntax is in [grammar.md](grammar.md).
Application code can also state conditions without changing execution:

```elm
module Counter exposing (increment)

increment : Int -> Int
increment number =
    requires number < 9223372036854775807
    ensures result > number
    number + 1
```

See [checks.md](checks.md) for proving it.

## Accepted Elm

Elm 0.19 as its own compiler accepts it: syntax and indentation, modules and exposing lists, opaque types, inference
with let-polymorphism, extensible records, constrained type variables (`number`, `comparable`, `appendable`,
`compappend`) and exhaustive `case`. The compatibility oracle is the official Elm **0.19.1** compiler,
pinned independently.

One rule is stricter. Naming the same type in two imports, as in `import A exposing (T)` and `import B exposing (T)`, is
an error, where the official compiler silently takes the last one. For code written elsewhere, a project can have a
warning instead, and then the last import counts here too. In `dotelm.json`, beside `elm.json`:

```json
{ "repeatedImports": "warn" }
```

A project can have a module with the same name as one that comes with dotelm, such as `Parser`. An import then means the
project's own, or else the one of a library that the project uses. Only the names of elm/core's modules cannot be used
again (R003).

The elm/\* packages in `vendor/` compile from unmodified source, except for their JavaScript implementations and effect
managers. Both are replaced through the .NET boundary. As in Elm, only elm/\* packages may declare operators.
JavaScript kernel code and elm/browser are not supported. Ports pass Elm's static checks but have no runtime
implementation.

There is no ML value restriction or implicit Int/Float coercion. Opaque unions remain nominal; aliases and record rows
remain structural. Foreign declarations do not change rank-1 inference. Library authors can declare foreign modules.

A type variable named in an enclosing annotation keeps the same meaning in a nested annotation, including numeric
constraints and extensible record tails. Only new names are quantified by the nested definition. Sibling annotations
are independent; an enclosing definition without an annotation introduces no type-variable names.

## Texts with values

A `$` before a single-line string puts values into it. This is an addition to Elm:

```elm
line : Int -> String -> String
line number status =
    $"Order {number}: {status}"
```

Any expression can stand between the braces, also one with strings of its own. Its type is `String`, `Int`, `Float` or
`Char`, and the text gets what `String.fromInt`, `String.fromFloat` or `String.fromChar` makes of it. Any other type
is an error (T005): turn the value into a `String` with a function of your own. Where nothing else says what a value
is, a number is an `Int`, and anything else is a `String`.

A brace that belongs to the text is written twice: `$"{{ {number} }}"`. So a value that starts with a brace of its
own, such as a record, needs a space before it: `$"{ { a = 3 }.a }"`. Escapes such as `\n` work as in any string.
Triple-quoted strings can't have values in them.

## Steps

A `do` at the end of a line begins a list of steps, one below the other. This is an addition to Elm, known from
Haskell:

```elm
copy : String -> String -> Task String Int
copy from to = do
    found <- FileSystem.read from
    let text = Maybe.withDefault "" found
    FileSystem.write to text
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

`requires CONDITION` and `ensures CONDITION` precede the body of a top-level definition, in any order. Each condition
ends at the next token on a later line at or left of its keyword's column; deeper lines continue it. Conditions see
arguments and module names, not the body's local bindings. They must have type `Bool`. Only `ensures` binds `result`
to the returned value; rename any argument or module binding named `result` when using it. An argumentless value may
have `ensures`, but not `requires`.

`invariant PATTERN -> CONDITION` immediately follows its type at column one. Several invariants may follow one type.
The type is an opaque custom type, or a type alias of a record without type variables. Foreign types and types whose
constructors are exposed cannot have invariants.

An invariant of a record holds wherever a signature says its name:

```elm
type alias Account =
    { owner : String, balance : Int }
invariant account -> account.balance >= 0


withdraw : Int -> Account -> Maybe Account
withdraw amount account =
    if amount > 0 && amount <= account.balance then
        Just { account | balance = account.balance - amount }

    else
        Nothing
```

`withdraw` may count on a right `account`, its callers have to give one, and what it gives back has to be right. A
record with the same fields that no signature calls an `Account` has no rule.
See [rules about records](checks.md#rules-about-records) for where the name is looked for.

Write each comparison in brackets when conditions join several with `&&` or `||`: the formatter puts every operator of a
chain on its own line, and brackets keep each comparison on one line. For example, a `Meter` type can guard its stored
settings and pulse count with this condition:

```elm
invariant (Meter m) ->
    validSettings m.settings
        && (m.pulses >= 0)
        && (m.pulses <= m.settings.capacity)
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
        text <- FileSystem.read from
        FileSystem.write to (Maybe.withDefault "" text)
        Terminal.writeLine "Copied."
```

An effect is a function that is not written in Elm and gives a `Task`, and it has the name of its module. What is in
`Connection.Raw` has the first part, `Connection`. A definition needs the effects of everything that it mentions, also
through other definitions, and also when it only passes a task on or keeps it in a record.

| Written | What `dotelm check` says |
| --- | --- |
| an effect too little | E001, with the name through which it is reached |
| an effect too much | E002 |
| no `needs` | nothing |

A function that is given a task and runs it needs nothing for that: whoever made the task mentioned it.
`needs` never changes what a program does.

## Source layout and errors

Names start with a Unicode lowercase or uppercase letter, followed by letters, ASCII digits or underscores. Characters
outside the BMP are accepted. Numeric digits and operators are ASCII; decimal literals cannot have extra leading zeroes.
A field name follows its dot immediately, without whitespace or comments. Record updates and extensible record types
need at least one field after `|`. An omitted module header means `Main exposing (..)`.

Errors give a range, what was expected, what was found and a likely fix. Independent errors appear together as text
or versioned JSON. A damaged declaration contributes one parser diagnostic; later declarations can still be checked.
Continuations must be indented beyond their declaration; sibling let bindings and case branches start at their block's
column. Tokens within patterns and lambda arguments obey continuation indentation too.

Delimiter nesting and recursive parser calls are limited to 128 and give a diagnostic when exceeded. An `else if` chain
does not consume the nesting budget.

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

A program that `dotelm build` or `dotelm run` makes leaves out work whose result nobody uses: unused names, what is
given for a parameter that is ignored, and functions that nothing reaches. A crash or an endless loop in such work does
not happen there. Tests and checks do all work, so they still find it. `Debug.log` always shows its value.

- The check may be left out only where the compiler has proved the result fits.
- Code that wants wrapping, such as a hash, calls separately named functions.
