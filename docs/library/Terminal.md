# Terminal

In the package dotelm/terminal. To use it: `dotelm install dotelm/terminal`

Programs on the command line: their arguments, input and output.

## Command

```elm
type Command
```

## arguments

```elm
arguments : Task String (List String)
```

Arguments after the executable name, unchanged.

## command

```elm
command : Task String Int -> Command
```

Run a description of work; its result is the exit code. An I/O error writes
its message to standard error and exits with 1. A closed output pipe exits quietly.

## readAll

```elm
readAll : Task String String
```

Buffer all remaining input. Only use this for finite input.

## readLine

```elm
readLine : Task String (Maybe String)
```

Ask for just one line, without its newline. Nothing means end of input.

## write

```elm
write : String -> Task String ()
```

Writes just this text. There is no line break after it.

## writeError

```elm
writeError : String -> Task String ()
```

## writeLine

```elm
writeLine : String -> Task String ()
```

Writes a line, and the line break after it.
