# Does a list hold the same number twice?

K. Rustan M. Leino, who made [Dafny](https://dafny.org), proved this program step by step in the talk "An exercise in
program proof" at FP-Syd in December 2026. Here are the same steps in Elm, written anew, for comparing the two.

```sh
dotelm check --project examples/duplicates
```

Every rule is proved, for lists of any length.

| Module | What it is |
| --- | --- |
| `Duplicates` | `hasDuplicate`, with a way for any numbers and a faster one for numbers from 0 to 65535 |
| `Table` | Which numbers came before, for the faster way |
| `Positions` | Two positions of a list that hold the same number |
| `Pigeonhole` | More pigeons than holes: two of them share one |

## What is proved

- **`hasDuplicate` gives the same as `repeats`,** which says in a few lines what a duplicate is.
- **It is true exactly when two positions hold the same number.** Elm has no "there is", so
  `checks/DuplicatesChecks.elm` has one rule for each direction. Whichever two positions hold the same number,
  `hasDuplicate` is true. When it is true, `Positions.firstTwo` gives two such positions.
- **Of more than `count` numbers from 0 to `count - 1`, two are the same,** and `Positions.firstTwo` gives their
  positions.

A position is an `Int`, and dotelm holds it against a proof when an `Int` can overflow. So the rules that give positions
take a list that is no longer than some `Int`, called `room`. A list in a real computer always is. In Dafny an `int` has
no largest number.

## What Dafny has and Elm does not

| In Dafny | Here |
| --- | --- |
| A loop with an invariant | A function that calls itself, with an `ensures` |
| An array that is changed in place | A table that shares all but one path with the one before |
| `forall` over positions | `List.all`, or an argument of a rule |
| `exists` | A function that gives the values that there are |
| A lemma | A function with an `ensures`, which another condition calls. No program does |

An `Array` or a `Set` is the usual choice for the numbers so far. A rule about them is tested and not proved, because a
proof doesn't look into how they compare and find items. So `Table` is a small tree of its own.

## When the bound is wrong

`hasDuplicate` tests that all numbers are below 65536 before it takes the faster way, and `searchSmall` requires it. In
the talk, the test became 65700. This is what dotelm says to the same change:

```text
src/Duplicates.elm:25:9: this rule is broken
    fails: returned False in compiled code; arguments [0, 0, 65536]; 64 generated cases ran; 64 met assumptions; condition `List.all (Table.isWithin 65536) values` at src/Duplicates.elm:81
```

65536 has no place of its own in the table and gets that of 65535. Without the rule, the program would say that
`[ 65535, 65536 ]` holds a number twice.
