# Schemas

`packages/schema` describes a type in a value beside it, as Reified does for F#. The type stays plain. The value is
ordinary Elm: the compiler does nothing special for it. It reads and writes JSON, and gives a JSON Schema.

What it cannot find: two fields of one type that are swapped, two fields with one name in the JSON, and a schema that
nobody wrote. It has no schemas for recursive types yet.

## Considered, not built

On 25 December 2026 the decision was to have only the library, and to think about the rest first. Since 28 December the
second of these is wanted, after the rules on records: the compiler makes the schema from the type and its rules. How that
looks in a program is still to be agreed, and nothing of it is built.

**A command that writes a schema once.** `dotelm schema Shop.Order` would print the schema of a type, or put it into a
file, as `dotelm bind` does for .NET libraries. The result is code of the project: it can be read, reviewed and
changed.

- For: nothing is hidden, the type is not touched, and swapped fields cannot happen in what is written.
- Against: after a new field in the type, someone has to add it to the schema. The compiler does say so, as the types
  no longer fit, so nothing is forgotten in silence.
- To settle: what it does for a type with rules, whose constructor is hidden. It can only leave a place for the
  function that checks, and must not go around it.

**A schema that the compiler makes each time**, as `deriving` does elsewhere.

- For: no code at all.
- Against: a field that gets a new name changes the JSON that others read, and no line in the program shows it. Names
  in JSON, optional fields and rules need marks at the type, which then is about JSON too. It is also the first thing
  in the language that official Elm does not have in ordinary modules.

**General code that runs in the compiler.** Pure functions could make any code from types. It does far more than
schemas need, makes every build depend on running a program, and what it makes is harder to find for a reader.

The last one still needs a reason that the others do not answer.

## Not measured

Whether the optimiser turns a schema into direct code. It sees the whole value, but the decoders are functions of
`elm/json`, which it does not look into. Reading JSON with a schema and with decoders written by hand should be
compared before anyone relies on it for much data.
