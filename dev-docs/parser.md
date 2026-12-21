# Parser and language checking

Accepted source and runtime meanings are described in [language.md](../docs/language.md).

## Checking boundary

The checker rules and decisions are in [checker.md](checker.md), the exact stage contracts in
[checker-contract.md](checker-contract.md), and independently checked acceptance/error/type fixtures in
[checker-tests.md](checker-tests.md). Checking includes refutable binding patterns, redundant cases, name/import rules,
operator grouping, recursive bindings and module cycles. It returns all independent diagnostics as text and versioned JSON;
a failed module never supplies a successful interface for its current version.

Kernel types and the core bootstrap are explicit trusted package data, not unchecked source bodies or special cases for
particular effects; see [kernel-types.md](kernel-types.md). Ports have their Elm static checks, but no runtime implementation.
Foreign declarations do not change rank-1 inference.

## Syntax tree

`Parser.parseModule : string -> Result<Module, Error list>` produces the typed F# syntax in
`src/DotElm.Compiler/Syntax.fs`. Operator chains remain flat; function application binds more tightly. Parentheses that
only group syntax do not introduce extra nodes. No name resolution or cross-module precedence is performed here. An omitted
module header defaults to `Main exposing (..)`; the synthesized header and its parts have zero-width ranges at the start of
source.

Names start with a Unicode lowercase or uppercase letter, with letters, ASCII digits and underscores allowed after it.
Recognition uses Unicode scalar values, including characters outside the BMP. Numeric literal digits and operator symbols
are ASCII; decimal literals cannot have extra leading zeroes. Isolated UTF-16 surrogates in names or literals, and null
source text, produce diagnostics rather than exceptions. Field names must immediately follow their dot, without
intervening whitespace or comments. Record updates and extensible record types require at least one field after `|`.

Every syntax node has a source range with an exclusive end. Lines and Unicode-code-point columns start at one; offsets count
UTF-16 code units from zero. Comments, including nested block comments and documentation comments, are retained separately
with their original ranges so tools can associate them with syntax.

## Recovery and bounds

An error includes a range, what was expected, what was found and a suggested fix. Recovery resumes at the next column-one
declaration, skipping damaged branches and bindings rather than reporting cascaded errors. Matched delimiters and matching
`let`/`in` pairs keep recovery within a damaged construct until its end; an unclosed construct does not hide later declarations.
A damaged declaration contributes one diagnostic. Continuations, including names, control-flow keywords, arrows and closing
delimiters, must remain indented beyond the enclosing declaration. Sibling let bindings and case branches start at their
block's column instead: a pattern's opening token is not a continuation of the preceding body. Tokens within a pattern,
and lambda argument patterns, still obey continuation indentation.

Delimiter nesting and recursive parser calls are each bounded at 128; exceeding either returns a diagnostic instead of
risking a process stack overflow. An `else if` chain is a flat sequence of alternatives for both parsing and printing:
its length does not consume the nesting budget or add recursive calls.

For whole-project checking, `Parser.parsePartial : string -> ParseReport` retains intact top-level declarations and marks
omitted declarations/import scopes with explicit damage metadata. `parseModule` still returns `Error` whenever parsing
reported an error. The checker does not infer from guessed syntax or publish an interface for a partial module. The recovery
types and diagnostic provenance are specified in [checker-contract.md](checker-contract.md) and
[task 04h](tasks/04h-recovery.md).

## Test printer

`Printer.printModule` is a test printer, not a formatter. It generates Elm from the typed tree, adds parentheses rather than
resolving operator precedence, and prints retained comments before the header. It does not retain or replay source tokens or
whitespace. Round-trip tests compare all typed syntax and comment text, ignoring only source positions.
