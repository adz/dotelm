# Files

In the package dotelm/filesystem. To use it: `dotelm install dotelm/filesystem`

What programs do with files that is easy to get wrong. Nothing is left half written.

To keep everything that happened, write each event down before you answer it, and work out the state from them when the
program starts:

    Files.readLines "data/orders"
        |> Task.map (List.foldl Orders.apply Orders.none)

    Files.appendLine "data/orders" line
        |> Task.mapError FileSystem.describe
        |> Task.andThen (\_ -> Terminal.write answer)

## writeAllTextAtomic

```elm
writeAllTextAtomic : String -> String -> Task Error ()
```

Gives a file this text instead of what it had. Whoever reads it gets all of the old text or all of the new, also
when the program is stopped halfway. It makes the file and its folder when they aren't there.

When this is done the text is on the disk, and stays there when the computer stops. After a failure the file has the old
text or the new.

## appendLine

```elm
appendLine : String -> String -> Task Error ()
```

Adds a line to the end of a file. When this is done the line is on the disk, and stays there when the program or the
computer stops. The first line makes the file, and its folder. A line can't have a line break in it.

If the program was stopped while it wrote the last line, that line has no end. It is taken away first.
After a failure the whole line may still be there, as when the disk fails in the last step.

## readLines

```elm
readLines : String -> Task Error (List String)
```

The lines of a file, without one at the end that was never finished. There are none when there is no such file.

## findAbove

```elm
findAbove : String -> String -> Task Error (Maybe String)
```

The nearest folder with a file or folder of this name in it: `findAbove ".git" "."` looks in the working folder,
then in each folder above it. It gives the full path of that folder, or `Nothing` when none has it.

## exclusively

```elm
exclusively : (Error -> problem) -> String -> Int -> Task problem value -> Task problem value
```

Does the work while no other program that locks the same file does. When another has it, this tries again for the
given milliseconds, and zero tries once. The first argument makes an error of the work from one of the lock:

    Files.exclusively FileSystem.describe "data/lock" 5000 work

The lock ends with the work, however that ends, and the system ends it when the program is killed. The file stays there:
never delete or replace it, or two programs could have the lock. It is for the programs of one computer, and not for
network shares.
