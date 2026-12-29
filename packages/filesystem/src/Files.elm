module Files exposing
    ( writeAllTextAtomic
    , appendLine, readLines
    , findAbove, exclusively
    )

{-| What programs do with files that is easy to get wrong. Nothing is left half written.

To keep everything that happened, write each event down before you answer it, and work out the state from them when the
program starts:

    Files.readLines "data/orders"
        |> Task.map (List.foldl Orders.apply Orders.none)

    Files.appendLine "data/orders" line
        |> Task.mapError FileSystem.describe
        |> Task.andThen (\_ -> Terminal.write answer)

@docs writeAllTextAtomic
@docs appendLine, readLines
@docs findAbove, exclusively

-}

import FileSystem exposing (Error(..))
import FileSystem.Raw as Raw
import Process
import Task exposing (Task)


{-| Gives a file this text instead of what it had. Whoever reads it gets all of the old text or all of the new, also
when the program is stopped halfway. It makes the file and its folder when they aren't there.

When this is done the text is on the disk, and stays there when the computer stops. After a failure the file has the old
text or the new.

-}
writeAllTextAtomic : String -> String -> Task Error ()
writeAllTextAtomic path text =
    needs FileSystem
    Raw.writeAllTextAtomic path text |> FileSystem.fromRaw path


{-| Adds a line to the end of a file. When this is done the line is on the disk, and stays there when the program or the
computer stops. The first line makes the file, and its folder. A line can't have a line break in it.

If the program was stopped while it wrote the last line, that line has no end. It is taken away first.
After a failure the whole line may still be there, as when the disk fails in the last step.

-}
appendLine : String -> String -> Task Error ()
appendLine path line =
    needs FileSystem
    Raw.appendLine path line |> FileSystem.fromRaw path


{-| The lines of a file, without one at the end that was never finished. There are none when there is no such file.
-}
readLines : String -> Task Error (List String)
readLines path =
    needs FileSystem
    Raw.readLines path |> FileSystem.fromRaw path


{-| The nearest folder with a file or folder of this name in it: `findAbove ".git" "."` looks in the working folder,
then in each folder above it. It gives the full path of that folder, or `Nothing` when none has it.
-}
findAbove : String -> String -> Task Error (Maybe String)
findAbove name start =
    needs FileSystem
    let
        isPath =
            String.any (\letter -> List.member letter [ '/', '\\', ':' ]) name
    in
    if isPath || List.member name [ "", ".", ".." ] then
        Task.fail (InvalidPath name "Name a single file or folder, not a path.")

    else
        FileSystem.getFullPath start |> Task.andThen (nearest name)


nearest : String -> String -> Task Error (Maybe String)
nearest name folder =
    do
        isHere <- FileSystem.exists (folder ++ "/" ++ name)
        if isHere then
            Task.succeed (Just folder)

        else
            do
                parent <- FileSystem.getParent folder
                case parent of
                    Just above ->
                        nearest name above

                    Nothing ->
                        Task.succeed Nothing


{-| Does the work while no other program that locks the same file does. When another has it, this tries again for the
given milliseconds, and zero tries once. The first argument makes an error of the work from one of the lock:

    Files.exclusively FileSystem.describe "data/lock" 5000 work

The lock ends with the work, however that ends, and the system ends it when the program is killed. The file stays there:
never delete or replace it, or two programs could have the lock. It is for the programs of one computer, and not for
network shares.

-}
exclusively : (Error -> problem) -> String -> Int -> Task problem value -> Task problem value
exclusively toProblem path patience work =
    needs FileSystem, Process
    let
        -- What the work gives is no matter of the lock, and a failure of it is not tried again.
        whole =
            work
                |> Task.map Ok
                |> Task.onError (\problem -> Task.succeed (Err problem))
    in
    do
        ended <- locked path patience whole |> Task.mapError toProblem
        case ended of
            Ok value ->
                Task.succeed value

            Err problem ->
                Task.fail problem


locked : String -> Int -> Task ( String, String ) value -> Task Error value
locked path patience work =
    Raw.whileLocked path work
        |> FileSystem.fromRaw path
        |> Task.onError
            (\error ->
                case error of
                    Busy _ ->
                        if patience <= 0 then
                            Task.fail error

                        else
                            do
                                Process.sleep (toFloat (min 10 patience))
                                locked path (patience - 10) work

                    _ ->
                        Task.fail error
            )
