# The language

## Accepted

Elm 0.19 as its own compiler accepts it: syntax and indentation, modules and exposing lists, opaque types, type inference with
let-polymorphism, extensible records, the constrained type variables (`number`, `comparable`, `appendable`, `compappend`) and
exhaustive `case`.

The elm/\* packages in `vendor/` compile from unmodified source, except for what they implement in JavaScript and their effect
managers. Both are replaced through the .NET boundary. As in Elm, only elm/\* packages may declare operators.

Not supported: JavaScript kernel code, elm/browser and elm/html.

**There is no extra syntax in application code.** The one addition is for library authors: foreign modules, in
[architecture.md](architecture.md). New syntax needs evidence that it helps people or models write correct programs.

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

Deep recursion must not end the process. Self-recursive tail calls become loops, as in Elm.

## Integer overflow

`+`, `-`, `*`, `^`, `negate`, `abs` and `//` on `Int` crash when the result does not fit in 64 bits, as `modBy 0` does. They never
give a wrong number. What a crash means for a running program is its interpreter's decision.

- The check may be left out only where the compiler has proved the result fits.
- Code that wants wrapping, such as a hash, calls separately named functions.
