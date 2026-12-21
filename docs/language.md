# The language

## Accepted

Elm 0.19 as its own compiler accepts it: syntax and indentation, modules and exposing lists, opaque types, type inference with
let-polymorphism, extensible records, the constrained type variables (`number`, `comparable`, `appendable`, `compappend`) and
exhaustive `case`. The compatibility oracle is the official Elm **0.19.1** compiler, pinned independently of this compiler.

The elm/\* packages in `vendor/` compile from unmodified source, except for what they implement in JavaScript and their effect
managers. Both are replaced through the .NET boundary. As in Elm, only elm/\* packages may declare operators.

Not supported: JavaScript kernel code, elm/browser and elm/html.

The checker rules and decisions are in [checker.md](../dev-docs/checker.md), the exact stage contracts in
[checker-contract.md](../dev-docs/checker-contract.md), and independently checked acceptance/error/type fixtures in
[checker-tests.md](../dev-docs/checker-tests.md). Checking includes refutable binding patterns, redundant cases, name/import rules,
operator grouping, recursive bindings and module cycles. It returns all independent diagnostics as text and versioned JSON;
a failed module never supplies a successful interface for its current version. There is no ML value restriction or implicit
Int/Float coercion. Opaque unions remain nominal; aliases and record rows remain structural.

Kernel types and the core bootstrap are explicit trusted package data, not unchecked source bodies or special cases for
particular effects; see [kernel-types.md](../dev-docs/kernel-types.md). Ports have their Elm static checks, but no runtime implementation
in milestone 3. Foreign declarations do not change rank-1 inference.

Application code adds only proof conditions: `requires`, `ensures` and `invariant`. They never change execution.
Library authors can also declare foreign modules, in [architecture.md](../dev-docs/architecture.md).

`requires CONDITION` and `ensures CONDITION` precede the body of a top-level definition, in any order. Each condition
ends at the next token on a later line at or left of its keyword's column; deeper lines continue it. Conditions see
arguments and module names, not the body's local bindings. They must have type `Bool`. Only `ensures` binds `result`
to the returned value; rename any argument or module binding named `result` when using it. An argumentless value may
have `ensures`, but not `requires`.

`invariant PATTERN -> CONDITION` immediately follows its opaque custom type at column one, without a blank line.
Several invariants may follow one type.

Write each comparison in brackets when conditions join several with `&&` or `||`: elm-format puts every operator of a
chain on its own line, and brackets keep each comparison on one line.

```elm
invariant (Meter m) ->
    validSettings m.settings
        && (m.pulses >= 0)
        && (m.pulses <= m.settings.capacity)
```
Aliases, foreign types and types whose constructors are exposed cannot have invariants.

The words remain ordinary Elm names. In particular, a lone `requires expression` body is an ordinary function call,
not a condition without a body. If that function is absent, the diagnostic asks for the missing body or an ordinary definition.

An ordinary multiline application `requires firstArgument` with an aligned further argument is read as conditions plus a body:
conditions win in that layout, and elm-format never writes it.

## Parser

`Parser.parseModule : string -> Result<Module, Error list>` produces the typed F# syntax in
`src/DotElm.Compiler/Syntax.fs`. Operator chains remain flat; function application binds more tightly. Parentheses that
only group syntax do not introduce extra nodes. No name resolution or cross-module precedence is performed here. An omitted
module header defaults to `Main exposing (..)`; the synthesized header and its parts have zero-width ranges at the start of
the source.

Names start with a Unicode lowercase or uppercase letter, with letters, ASCII digits and underscores allowed after it. Recognition
uses Unicode scalar values, including characters outside the BMP. Numeric literal digits and operator symbols are ASCII;
decimal literals cannot have extra leading zeroes. Isolated UTF-16 surrogates in names or literals, and null source text, produce
diagnostics rather than exceptions.
Field names must immediately follow their dot, without intervening whitespace or comments. Record updates and extensible
record types require at least one field after `|`.

Every syntax node has a source range with an exclusive end. Lines and Unicode-code-point columns start at one; offsets count
UTF-16 code units from zero. Comments, including nested block comments and documentation comments, are retained separately
with their original ranges so tools can associate them with syntax.

An error includes a range, what was expected, what was found and a suggested fix. Recovery resumes at the next column-one
declaration, skipping damaged branches and bindings rather than reporting cascaded errors. Matched delimiters and matching
`let`/`in` pairs keep recovery within a damaged construct until its end; an unclosed construct does not hide later declarations.
A damaged declaration contributes one diagnostic. Continuations, including names, control-flow keywords, arrows and closing
delimiters, must remain indented beyond the enclosing declaration. Sibling let bindings and case branches start at their block's
column instead: a pattern's opening token is not a continuation of the preceding body. Tokens within a pattern, and lambda
argument patterns, still obey continuation indentation.

Delimiter nesting and recursive parser calls are each bounded at 128; exceeding either returns a diagnostic instead of risking
a process stack overflow. An `else if` chain is a flat sequence of alternatives for both parsing and printing: its length does
not consume the nesting budget or add recursive calls.

For whole-project checking, `Parser.parsePartial : string -> ParseReport` retains intact top-level declarations and marks
omitted declarations/import scopes with explicit damage metadata. `parseModule` still returns `Error` whenever parsing
reported an error. The checker does not infer from guessed syntax or publish an interface for a partial module. The recovery
types and diagnostic provenance are specified in `checker-contract.md` and task 04h.

`Printer.printModule` is a test printer, not a formatter. It generates Elm from the typed tree, adds parentheses rather than
resolving operator precedence, and prints retained comments before the header. It does not retain or replay source tokens or
whitespace. Round-trip tests compare all typed syntax and comment text, ignoring only source positions.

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

Anything that reasons about programs, such as a prover, must use these meanings exactly, overflow included.
[Checks](checks.md) are ordinary exposed Bool definitions in `checks/` or `tests/`: proved, refuted with compiled counterexamples,
or unknown. Bounds and unsupported meanings never silently become proofs.

Deep recursion must not end the process. Self-recursive tail calls become loops, as in Elm.

## Integer overflow

`+`, `-`, `*`, `^`, `negate`, `abs` and `//` on `Int` crash when the result does not fit in 64 bits, as `modBy 0` does. They never
give a wrong number. What a crash means for a running program is its interpreter's decision.

- The check may be left out only where the compiler has proved the result fits.
- Code that wants wrapping, such as a hash, calls separately named functions.
