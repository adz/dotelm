foreign module FileSystem exposing (appendLine, delete, exclusively, findAbove, names, read, readLines, write)

{-| Files with text. A failure says in words what went wrong, and with which file.

To keep everything that happened, write each event down before you answer it, and work out the state from them when the
program starts:

    FileSystem.readLines "data/orders"
        |> Task.map (List.foldl Orders.apply Orders.none)

    FileSystem.appendLine "data/orders" line
        |> Task.andThen (\_ -> Terminal.write answer)

-}

import Task exposing (Task)


{-| Adds a line to the end of a file. When this is done the line is on the disk, and stays there when the program or the
computer stops. The first line makes the file, and its folder. A line can't have a line break in it.

If the program was stopped while it wrote the last line, that line has no end. It is taken away first.

After a failure the whole line may still be there, as when the disk fails in the last step.

-}
appendLine : String -> String -> Task String ()


{-| The lines of a file, without one at the end that was never finished. There are none when there is no such file.
-}
readLines : String -> Task String (List String)


{-| The whole text of a file, or `Nothing` when there is no such file.
-}
read : String -> Task String (Maybe String)


{-| Gives a file this text instead of what it had. Whoever reads it gets all of the old text or all of the new, also
when the program is stopped halfway. It makes the file and its folder when they aren't there.

When this is done the text is on the disk, and stays there when the computer stops. After a failure the file has the old
text or the new.

-}
write : String -> String -> Task String ()


{-| Takes a file away. It is no failure when there is no such file.
-}
delete : String -> Task String ()


{-| The names of the files in a folder, in order. There are none when there is no such folder. Names that begin with a
dot are left out.
-}
names : String -> Task String (List String)


{-| The nearest folder containing the given file or folder name. Start in
this folder ("." for the working directory), then look in each of its parents.
Gives the absolute folder path, or Nothing at the root if the name was not found.
-}
findAbove : String -> String -> Task String (Maybe String)


{-| Do the work while holding an exclusive lock on this local file. If busy,
retry for the given milliseconds; zero tries once. The system releases the
lock if the process dies. The file remains: never remove or replace it, and
use the same lock for all cooperating processes. Network filesystems are not
supported. The task releases the lock even on failure or cancellation.
-}
exclusively : String -> Int -> Task String value -> Task String value
