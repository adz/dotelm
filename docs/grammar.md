# Grammar

This page is the whole grammar of a source file: what the parser accepts. Tests read it from here and compare it with
the parser, so the two cannot differ for long. What the parts mean is in [language.md](language.md).

## Notation

Rules are written in EBNF. `::=` defines a rule, `|` separates alternatives,
juxtaposition is a sequence, `?` is optional, `*` is zero or more, `+` is one
or more, and parentheses group. Lowercase hyphenated names are rules.
Terminals in double quotes are exact tokens, and `<name>` is a token class
defined under Tokens.

`~` between two symbols means the second token starts where the first ends:
there is no whitespace or comment between them. Elsewhere trivia (whitespace
or comments) may appear between tokens. `trivia?` at the start of `source`
stands for that permission; trivia is not otherwise written in the rules.

The layout markers in the rules consume no token and are defined by the layout
rules below: `@col1`, `@align`, `@align-after`, `@align-below`, `@previous-column`,
`@no-requires-condition`, `@no-condition-clause`, `@names-for-rules`, `@foreign-below` and `@same-line`.

## Tokens

```ebnf
trivia ::= (whitespace | line-comment | block-comment | documentation-comment)*
whitespace ::= <space> | <newline> | <carriage-return>
line-comment ::= "--" <line-comment-char>*
block-comment ::= "{-" comment-piece* "-}"
documentation-comment ::= "{-|" comment-piece* "-}"
comment-piece ::= block-comment | <comment-char>

lower-name ::= <lower-letter> name-char*
upper-name ::= <upper-letter> name-char*
name-char ::= <letter> | <decimal-digit> | "_"
wildcard ::= "_"

number ::= hex-number | decimal-integer fraction? exponent?
fraction ::= "." <decimal-digit>+
exponent ::= ("e" | "E") ("+" | "-")? <decimal-digit>+
decimal-integer ::= "0" | <nonzero-digit> <decimal-digit>*
hex-number ::= "0x" <hex-digit>+
integer ::= hex-number | decimal-integer
precedence-digit ::= <decimal-digit>

escape ::= "\\" ("n" | "r" | "t" | "\\" | "\"" | "'" | unicode-escape)
unicode-escape ::= "u{" <hex-digit> <hex-digit> <hex-digit> <hex-digit>
                   <hex-digit>? <hex-digit>? "}"
string ::= <double-quote> single-string-piece* <double-quote>
         | <triple-double-quote> multiline-string-piece* <triple-double-quote>
single-string-piece ::= escape | <string-char>
multiline-string-piece ::= escape | <multiline-string-char>
text-whole ::= "$" <double-quote> text-piece* <double-quote>
text-start ::= "$" <double-quote> text-piece* "{"
text-middle ::= "}" text-piece* "{"
text-end ::= "}" text-piece* <double-quote>
text-piece ::= escape | "{{" | "}}" | <text-char>
character ::= <single-quote> (escape | <character-char>) <single-quote>

operator ::= <operator-char>+
```

Character and token classes:

| Class | What it matches |
| --- | --- |
| `<letter>` | A Unicode scalar in a letter category (`Rune.IsLetter`). |
| `<lower-letter>` | A Unicode lowercase letter (`Rune.IsLower`). |
| `<upper-letter>` | A Unicode uppercase or titlecase letter (`Rune.IsUpper`, or titlecase). |
| `<decimal-digit>` | One of `0` through `9`. |
| `<nonzero-digit>` | One of `1` through `9`. |
| `<hex-digit>` | One of `0` through `9`, `a` through `f`, `A` through `F`. |
| `<space>`, `<newline>`, `<carriage-return>` | U+0020, U+000A, U+000D. A tab is not trivia. |
| `<line-comment-char>`, `<comment-char>` | Any scalar except the comment's own ending; block comments nest. |
| `<string-char>`, `<character-char>` | Any scalar except delimiter, backslash, newline or carriage return. |
| `<text-char>` | A `<string-char>` other than a brace. |
| `<multiline-string-char>` | Any scalar except backslash and the closing triple quote. |
| `<operator-char>` | One of `+ - / * = . $ < > : & \| ^ ? % # ! ~`. |

A Unicode escape has four to six hexadecimal digits, a scalar value at most
10FFFF and not a surrogate. A single-quoted character holds exactly one scalar
value or escape; a single-line string cannot contain a newline or carriage
return, and a triple-quoted string ends at the next `"""`. `$"""` is an
error. A `}` continues a text with values when every bracket opened since its
`{` is closed. Operators in the table
start with `-` unless `--` starts a line comment.

`<lower-name>` in syntax is a lower-name token that is not one of the keywords:
`module port where exposing import as type if then else let in case of`.
`effect`, `alias`, `infix`, `foreign`, `left`, `right`, `non`, `needs`, `requires`,
`ensures`, `invariant`, `deriving`, `dotnet`, `native` and `pure` are ordinary names.
Reserved operator tokens are `=`, `:`, `->`, `<-`, `|`, `.` and `..`; `<operator>` is any maximal run of operator
characters whose text is not one of those seven. `--` starts a line comment and `{-` starts a block
comment before an operator is read. A name starts with a lower letter, upper or
titlecase letter, or `_`; a lone `_` is the wildcard and `_` followed by more
characters is an error. A number token cannot be followed immediately by a
name character or other numeric character.

## Syntax

```ebnf
source ::= trivia? (foreign-module-header import* foreign-declaration-unit*
                   | non-foreign-header? import* declaration-unit+)

non-foreign-header ::= module-header | port-module-header | effect-module-header
module-header ::= @col1 "module" qualified-module-name exposing
port-module-header ::= @col1 "port" "module" qualified-module-name exposing
foreign-module-header ::= @col1 "foreign" "module" qualified-module-name exposing
effect-module-header ::= @col1 "effect" "module" qualified-module-name
                         "where" "{" manager-entry ("," manager-entry)* "}"
                         exposing
qualified-module-name ::= <upper-name> (~ "." ~ <upper-name>)*
manager-entry ::= <lower-name> "=" <upper-name>
exposing ::= "exposing" "(" (".." | exposed-item ("," exposed-item)*) ")"
exposed-item ::= "(" <operator> ")"
               | <upper-name> ("(" ".." ")")?
               | <lower-name>
import ::= @col1 "import" (qualified-module-name ("as" <upper-name>)? exposing?
                         | "dotnet" qualified-module-name "as" <upper-name>
                         | "native" <string> "as" <upper-name>)

declaration-unit ::= @col1 custom-type-declaration
                   | @col1 plain-alias-declaration
                   | @col1 type-alias-declaration
                   | @col1 infix-declaration
                   | @col1 port-declaration
                   | @col1 value-declaration
foreign-declaration-unit ::= @col1 foreign-custom-type-declaration
                           | @col1 plain-alias-declaration
                           | @col1 type-alias-declaration
                           | @col1 infix-declaration
                           | @col1 port-declaration
                           | @col1 value-declaration
foreign-custom-type-declaration ::= custom-type-declaration | opaque-type-declaration

custom-type-declaration ::= "type" <upper-name> <lower-name>* "="
                            (type-line+ "|" | "|"?) constructor ("|" constructor)*
opaque-type-declaration ::= "type" <upper-name> <lower-name>*
type-alias-declaration ::= "type" "alias" <upper-name> <lower-name>*
                           "=" deriving-line* type-expression
plain-alias-declaration ::= "type" "alias" <upper-name> "=" type-line* type-expression
constructor ::= <upper-name> type-atom*
type-line ::= type-rule | deriving-line
type-rule ::= "invariant" @previous-column pattern "->" expression
deriving-line ::= "deriving" <upper-name> ("," <upper-name>)*

infix-declaration ::= "infix" ("left" | "right" | "non")
                      <precedence-digit> "(" <operator> ")" "=" <lower-name>
port-declaration ::= "port" <lower-name> ":" type-expression

value-declaration ::= <lower-name> ":" type-expression
                    | <lower-name> pattern-atom+ "=" definition-body
                    | <lower-name> "=" (ensures-body | foreign-body | pure-claim)
pure-claim ::= "pure" (@same-line <string>)?
foreign-body ::= (pure-claim @foreign-below)? platform-binding (@foreign-below platform-binding)*
platform-binding ::= "dotnet" @same-line ("new" @same-line qualified-upper-name | foreign-member)
                   | "native" @same-line foreign-member
foreign-member ::= <upper-name> (~ "." ~ <upper-name>)* (~ "." ~ (<upper-name> | <lower-name>))
definition-body ::= conditions expression | expression
conditions ::= needs-clause+ | (side-clause* rule-clause)+ needs-clause*
rule-clause ::= ("requires" | "ensures") @previous-column expression
side-clause ::= needs-clause | names-clause
names-clause ::= "returns" @previous-column pattern
               | @names-for-rules "let" @align-after let-binding+
needs-clause ::= "needs" @previous-column <upper-name> ("," <upper-name>)*
ensures-body ::= ensures-clauses expression
               | @no-requires-condition expression
ensures-clauses ::= needs-clause+ | (side-clause* ensures-clause)+ needs-clause*
ensures-clause ::= "ensures" @previous-column expression

let-binding ::= <lower-name> ":" type-expression
              | <lower-name> pattern-atom* "=" @no-condition-clause expression
              | destructuring-pattern "=" @no-condition-clause expression

type-expression ::= type-application ("->" type-expression)?
type-application ::= type-atom+
type-atom ::= <lower-name>
            | qualified-upper-name
            | "(" ")"
            | "(" type-expression type-closing
            | "{" "}"
            | "{" record-type-fields "}"
            | "{" <lower-name> "|" record-type-fields "}"
type-closing ::= ")" | "," type-expression ("," type-expression)* ")"
record-type-fields ::= record-type-field ("," record-type-field)*
record-type-field ::= <lower-name> ":" type-expression

pattern ::= cons-pattern ("as" <lower-name>)?
cons-pattern ::= constructor-pattern ("::" cons-pattern)?
constructor-pattern ::= constructor-head pattern-atom*
                      | pattern-atom
constructor-head ::= qualified-upper-name
                   | "(" constructor-head ")"
pattern-atom ::= <lower-name>
               | qualified-upper-name
               | <wildcard>
               | <integer>
               | <string>
               | <character>
               | "(" ")"
               | "(" pattern pattern-closing
               | "[" "]"
               | "[" pattern ("," pattern)* "]"
               | "{" (<lower-name> ("," <lower-name>)*)? "}"
pattern-closing ::= ")" | "," pattern ("," pattern)* ")"

destructuring-pattern ::= non-variable-cons-pattern ("as" <lower-name>)?
non-variable-cons-pattern ::= non-variable-constructor-pattern ("::" cons-pattern)?
non-variable-constructor-pattern ::= constructor-head pattern-atom*
                                   | non-variable-pattern-atom
non-variable-pattern-atom ::= qualified-upper-name
                            | <wildcard>
                            | <integer>
                            | <string>
                            | <character>
                            | "(" ")"
                            | "(" pattern pattern-closing
                            | "[" "]"
                            | "[" pattern ("," pattern)* "]"
                            | "{" (<lower-name> ("," <lower-name>)*)? "}"

expression ::= application (<operator> application)*
application ::= term application-argument*
application-argument ::= atom-term field-access*
                       | "-" term
term ::= term-core field-access*
term-core ::= compound-term | negation | atom-term
compound-term ::= conditional | lambda-expression | let-expression | case-expression
                | do-expression
negation ::= "-" term
atom-term ::= qualified-name
            | <wildcard>
            | <number>
            | <string>
            | <character>
            | text-with-values
            | "." ~ <lower-name>
            | grouped-expression
            | record-expression
text-with-values ::= <text-whole>
                   | <text-start> expression (<text-middle> expression)* <text-end>
field-access ::= "." ~ <lower-name>
qualified-name ::= qualified-upper-name | <lower-name>
qualified-upper-name ::= <upper-name> (~ "." ~ <upper-name>)*
                         (~ "." ~ <lower-name>)?

grouped-expression ::= "(" ")"
                     | "(" <operator> ")"
                     | "(" expression grouped-closing
                     | "[" "]"
                     | "[" expression ("," expression)* "]"
grouped-closing ::= ")" | "," expression ("," expression)* ")"
record-expression ::= "{" "}"
                    | "{" record-field ("," record-field)* "}"
                    | "{" <lower-name> "|" record-field ("," record-field)* "}"
record-field ::= <lower-name> "=" expression

conditional ::= "if" expression "then" expression "else" expression
lambda-expression ::= "\\" pattern-atom+ "->" expression
let-expression ::= "let" @align-after let-binding+ "in" expression
case-expression ::= "case" expression "of" @align case-branch+
case-branch ::= pattern "->" expression
do-expression ::= "do" @align-below do-step* do-result
do-step ::= pattern "<-" expression
          | "let" @align-after let-binding+
          | expression
do-result ::= expression
```

## Layout rules

Columns are numbered from one. A token's column is its start column.

L1 (column one). Every token annotated `@col1`, which is the first token of each
module header, import and top-level declaration, is in column 1.

L2 (continuation). Let the baseline be 1 in `source`; the start column of a
`let-binding` while that binding's tokens are read; the start column of a
`case-branch` while that branch's tokens are read; and the keyword column after
`@previous-column`. Any token after the first on a later line than the previous
token must have column greater than the baseline, except the first token of a
top-level item (L1), the first token of a `let-binding` (L3), and the first
token of a `case-branch` (L4). In a `let-binding` or `case-branch` the first
token itself is exempt and every later token follows this rule with that block's
column as baseline.

L3 (let alignment). `@align-after` reads the first `let-binding` after `let`:
its column must be greater than both the enclosing baseline and the `let`
token's column. Every following `let-binding` has the same column as the first.
Inside each binding the baseline is that column (L2).

L4 (case alignment). `@align` reads the first `case-branch` after `of`: its
column must be greater than the enclosing baseline. Every following
`case-branch` has the same column as the first. Inside each branch the baseline
is that column (L2).

L5 (conditions). `@previous-column` sets the baseline to the start column of the
previous token, the condition keyword. Thus a condition's body may continue on a
later line only in a column greater than its keyword's column, and it ends
before a later token whose column is at or left of that keyword's column. The
`needs`, `requires`, `ensures` and `returns` words themselves, and the body after all conditions,
follow L2 with the enclosing declaration's baseline.

L6 (touching tokens). Where `~` appears, the two tokens touch with no whitespace
or comment between them. This applies to module qualifiers, type and
constructor qualifiers, field access, accessors, and the field name after a dot.

L7 (negative arguments). A `-` that is an application argument rather than a
binary operator must have trivia before it and touch the token after it. The
grammar writes this as `"-" term`; the spacing distinction decides whether the
parser reads negation or subtraction.

L8 (condition recognition). After an `=` in a top-level definition or a `let-binding`, if the body starts with
`needs`, `requires`, `ensures` or `returns` and the token after that word has a column greater than the
keyword's column, those words start condition clauses, not an ordinary application. `needs` does so only when
names with commas between them follow, up to a token at or left of its column, and `returns` only when one
pattern follows, up to such a token. A `let` in a top-level definition starts a clause only at
`@names-for-rules`: the first token on a later line that is at or left of its column is `needs`, `requires`,
`ensures`, `returns` or `let`, and not `in`. A clause run counts when at least one clause parses
and a token remains after it to the right of the definition's baseline. At `@no-requires-condition` a run
whose first word is `requires` is a P001 error; at `@no-condition-clause` any such run is a P001 error.
Otherwise the ordinary expression reading is tried.

L9 (steps). `@align-below` reads the first token after `do`: it is on a later
line, in a column greater than the enclosing baseline. Otherwise `do` is an
ordinary name. Every `do-step` and the `do-result` begin in that column, and
the baseline inside each is that column (L2), except that `then`, `else`, `of`
and `in` may stand in the column itself. A `do-expression` is no
`application-argument`.

L10 (foreign bindings). A `foreign-body` counts only as the complete body of a top-level definition in a library.
`@foreign-below` starts a new, indented line; `@same-line` stays on the previous token's line. `pure` stands before the
platform bindings. Outside this form `dotnet`, `native` and `pure` are ordinary names, including in applications.
Foreign imports have their own aliases and do not import any Elm names. A `pure-claim` stands only in a foreign module,
right below the signature of a function that gives no `Task`, `Cmd` or `Sub`, and has to stand there. Elsewhere the same
text is an ordinary definition with the value `pure`.

## Operator precedence and associativity

The parser leaves operator chains flat. Checking resolves them from the
declarations in imported modules, using these pinned operators:

| Precedence | Associativity | Operators | Declared in |
| --- | --- | --- | --- |
| 9 | left | `<<` | `Basics` |
| 9 | right | `>>` | `Basics` |
| 8 | right | `^` | `Basics` |
| 8 | left | `<?>` | `Url.Parser` |
| 7 | left | `*`, `/`, `//` | `Basics` |
| 7 | right | `</>` | `Url.Parser` |
| 6 | left | `+`, `-` | `Basics` |
| 5 | right | `++` | `Basics` |
| 5 | right | `::` | `List` |
| 4 | non | `==`, `/=`, `<`, `>`, `<=`, `>=` | `Basics` |
| 3 | right | `&&` | `Basics` |
| 2 | right | `\|\|` | `Basics` |
| 0 | right | `<\|` | `Basics` |
| 0 | left | `\|>` | `Basics` |

An `infix` declaration gives an operator a precedence from 0 to 9 and one of
`left`, `right` or `non`. Equal precedence with conflicting associativity, or
two `non` operators in a chain, requires parentheses (R009).

## What the parser accepts and a later check refuses

The parser checks syntax only. These sources parse and then fail resolution,
type inference or interface checking:

| Source shape | Code |
| --- | --- |
| A tuple with four or more items in a type, expression or pattern | R014 |
| `T(..)` in an exposing list where `T` is an alias | R013 |
| An unused type variable in a type alias | R015 |
| A cyclic type alias | R006 |
| An unbound type variable in a signature or alias | R001 |
| The wrong number of type arguments to a type | R005 |
| A duplicate top-level/local name, field, type variable, operator or exposed name | R004 |
| `infix` in a module that is not an authorised library | R010 |
| `effect`, `port` or `foreign` module in an ordinary application | R010 |
| A `port` outside a port module, or with an unsupported shape or payload | R011 |
| A value definition or a constructor in a foreign module, or a record inside an argument there | R016 |
| A function in a foreign module with neither a `Task`, `Cmd` or `Sub` nor `pure`, or with both | R016 |
| A text behind `pure` with nothing in it | R016 |
| An annotation not immediately before its matching definition, or a foreign binding without its annotation | R007 |
| A .NET import outside a library | R010 |
| A `native` binding or import, or more than one `dotnet` binding in a body | R016 |
| An invariant on a foreign type or on a type whose constructors are exposed | R018 |
| An invariant in a type alias that has type variables | P001 |
| An invariant in a type alias of a function | R018 |
| `needs`, `requires` or `ensures` inside a body | R018 |
| `result` in a `requires` condition | R019 |
| A body that starts with `needs`, `requires` or `ensures` when that name is not defined | R017 |
| A constructor pattern with too few or too many arguments | R008 |
| A record-alias constructor used as a pattern | R012 |
| An operator chain that needs parentheses | R009 |
| A condition or invariant whose type is not `Bool`, or an invariant pattern not matching its type | T001 |
| A module header name that does not match the file path | G003 |
| Two imports exposing the same type name (unless `repeatedImports` is `warn`) | R022 |
| An ambiguous unqualified imported name | R003 |
| An unknown name, or a name a module does not expose | R001, R002 |
| A `needs` without an effect that the definition can have, or with one that it can't | E001, E002 |
| A cyclic module import | G001 |
| An eager recursive value definition | G002 |
| A non-exhaustive or redundant `case` | C001, C002 |

## Additions to Elm

`needs`, `requires`, `ensures`, `returns` and a `let` without `in` (in `conditions` and `ensures-clauses`) and
`invariant` and `deriving` (in a custom type or a type alias) are dotelm additions, and so is a `|` before the first constructor of a
type. Official Elm has none of them. `foreign module`, `import dotnet` and `dotnet` bindings are dotelm extensions
for libraries; official Elm has only `module`, `port module` and `effect module`.

The other differences from official Elm 0.19.1 are checks, not syntax here: a
type named in two imports is R022 by default here, while Elm silently lets the
last import count (dotelm can warn instead), and operator declarations are only
checked for authorised packages (R010).
