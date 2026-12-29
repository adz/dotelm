# Two layouts for the formatter

**Agreed on 29 December 2026, and not built.** Today `dotelm format` has one layout, that of elm-format 0.8.8
([docs/format.md](../docs/format.md)). About 22% of the lines of the compiler's own Elm are empty.

A project will be able to choose:

| Layout | Gives |
| --- | --- |
| `elm-compat` | What elm-format gives, as today. A project that chooses nothing gets this |
| `compact` | The same with fewer empty lines, and short branches on one line |

There are these two and no separate options for their parts.

## What `compact` changes

| Place | `elm-compat` | `compact` |
| --- | --- | --- |
| Between the branches of a `case` | an empty line | none |
| A short branch | always two lines | may stand on one: `Idle _ _ -> 0` |
| Before `else` | an empty line | none |
| Between top-level definitions | two empty lines | one |
| Before the `-}` of documentation | an empty line, when there are several paragraphs | none |

```elm
number : Pump -> Int
number (Pump pump) =
    case pump.phase of
        Idle _ _ -> 0
        Authorising _ -> 1
        Starting _ _ -> 2
```

The empty lines between the definitions of a `let` stay. So do those between the paragraphs of a comment, which Markdown
would join without them.

## A change touches only its own lines

Fewer lines must not make the differences between two versions larger:

- Each branch is laid out by itself. One that grows to several lines leaves the others as they are.
- Nothing is aligned with the lines around it, such as the arrows of a `case`.
- What is divided still gets a line for each part, so that a new item of a list or a field of a record is one new line.
- There is no line width at which the formatter divides something by itself.

## Before it can be used

- **Comments between conditions.** A file with a comment between two `ensures` is skipped today, because the comment
  would be lost. Such a file gets neither layout until the formatter can place it.
- **The test against elm-format** stays for `elm-compat`. `compact` needs its own, also that going to `compact` and back
  gives the same program and comments.
- **Editors and agents** have to get the layout of the project from every way in: the command, `--stdin`, the editor and
  the MCP tool.
- An editor that runs elm-format by itself undoes `compact`. The documentation has to say so.

## Open

- Where the choice stands. `dotelm.json`, beside `elm.json`, already has the settings of a project.
- Whether a short branch goes on one line only where its author wrote it so, as with lists, or always when it fits. The
  second needs a width, and then a longer name can change the layout of a line.
- Whether long branches, such as those of a state machine, are still easy to tell apart without an empty line. Try it on
  real files first.
- Whether this repository changes to `compact`. That touches nearly every Elm file outside `vendor/` at once, so it needs
  a moment without other open work.
