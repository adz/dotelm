module FileSystem exposing
    ( Error(..), describe
    , readAllText, readAllBytes, writeAllBytes
    , exists, getFileLength, getFileLastWriteTimeUtc, moveFile, deleteFile
    , names, createDirectory
    , getFullPath, getParent
    , fromRaw
    )

{-| Files and folders. `Files` has what is built on this: whole files replaced at once, lines that are kept, and locks.

Every failure says which kind it is, so a program can tell a file that is not there from one that it may not read:

    FileSystem.readAllText "prices"
        |> Task.onError
            (\error ->
                case error of
                    FileSystem.FileNotFound _ ->
                        Task.succeed ""

                    _ ->
                        Task.fail (FileSystem.describe error)
            )

@docs Error, describe
@docs readAllText, readAllBytes, writeAllBytes
@docs exists, getFileLength, getFileLastWriteTimeUtc, moveFile, deleteFile
@docs names, createDirectory
@docs getFullPath, getParent
@docs fromRaw

-}

import Bytes exposing (Bytes)
import FileSystem.Raw as Raw
import Task exposing (Task)
import Time


{-| What went wrong, with the path that was given, and with the reason in words where the kind does not say it all.
`Busy` is a file that another program has locked.
-}
type Error
    = FileNotFound String
    | DirectoryNotFound String
    | Unauthorized String String
    | InvalidPath String String
    | PathTooLong String String
    | Busy String
    | Io String String


{-| The error in words, for whoever uses the program.
-}
describe : Error -> String
describe error =
    case error of
        FileNotFound path ->
            $"File not found: {path}"

        DirectoryNotFound path ->
            $"Directory not found: {path}"

        Unauthorized path reason ->
            $"Not allowed to use {path}: {reason}"

        InvalidPath path reason ->
            $"Invalid path {path}: {reason}"

        PathTooLong path reason ->
            $"Path too long {path}: {reason}"

        Busy path ->
            $"{path} is locked by another program. Let it finish; on a network share, use a local folder instead."

        Io path reason ->
            $"File-system error at {path}: {reason}"


{-| The whole text of a file. It is `FileNotFound` when there is no such file, and `DirectoryNotFound` when its folder
isn't there either.
-}
readAllText : String -> Task Error String
readAllText path =
    needs FileSystem
    Raw.readAllText path |> fromRaw path


{-| All bytes of a file.
-}
readAllBytes : String -> Task Error Bytes
readAllBytes path =
    Raw.readAllBytes path |> fromRaw path


{-| Writes a file, over the one that is there. Its folder has to be there. It takes no trouble for when the program or
the computer stops meanwhile: the file is then half written. `Files.writeAllTextAtomic` does.
-}
writeAllBytes : String -> Bytes -> Task Error ()
writeAllBytes path bytes =
    Raw.writeAllBytes path bytes |> fromRaw path


{-| How many bytes a file has.
-}
getFileLength : String -> Task Error Int
getFileLength path =
    Raw.getFileLength path |> fromRaw path


{-| When a file was last written to.
-}
getFileLastWriteTimeUtc : String -> Task Error Time.Posix
getFileLastWriteTimeUtc path =
    Raw.getFileLastWriteTimeUtc path |> Task.map Time.millisToPosix |> fromRaw path


{-| Gives a file another path. With `True` it takes the place of a file that is there, and with `False` that is a
failure. The folder has to be there.

    FileSystem.moveFile "orders.new" "orders" True

-}
moveFile : String -> String -> Bool -> Task Error ()
moveFile path newPath overwrites =
    Raw.moveFile path newPath overwrites
        |> Task.mapError
            (\( kind, reason ) ->
                if kind == "FileNotFound" then
                    FileNotFound path

                else
                    errorOf newPath ( kind, reason )
            )


{-| Makes a folder, with those that it is in. It is no failure when it is there already.
-}
createDirectory : String -> Task Error ()
createDirectory path =
    Raw.createDirectory path |> fromRaw path


{-| The names of the files in a folder, in order. There are none when there is no such folder. Names that begin with a
dot are left out.
-}
names : String -> Task Error (List String)
names folder =
    needs FileSystem
    Raw.names folder |> fromRaw folder


{-| Whether there is a file or a folder with this path.
-}
exists : String -> Task Error Bool
exists path =
    needs FileSystem
    Raw.exists path |> fromRaw path


{-| Takes a file away. It is no failure when there is no such file.
-}
deleteFile : String -> Task Error ()
deleteFile path =
    needs FileSystem
    Raw.deleteFile path |> fromRaw path


{-| The path from the root of the disk, without `.` and `..`. The file does not have to be there.
-}
getFullPath : String -> Task Error String
getFullPath path =
    needs FileSystem
    Raw.getFullPath path |> fromRaw path


{-| The full path of the folder that this file or folder is in, or `Nothing` at the root.
-}
getParent : String -> Task Error (Maybe String)
getParent path =
    needs FileSystem
    Raw.getParent path |> fromRaw path


{-| For `Files`: gives a failure of the system its kind and its path.
-}
fromRaw : String -> Task ( String, String ) value -> Task Error value
fromRaw path =
    Task.mapError (errorOf path)


errorOf : String -> ( String, String ) -> Error
errorOf path ( kind, reason ) =
    case kind of
        "FileNotFound" ->
            FileNotFound path

        "DirectoryNotFound" ->
            DirectoryNotFound path

        "Unauthorized" ->
            Unauthorized path reason

        "InvalidPath" ->
            InvalidPath path reason

        "PathTooLong" ->
            PathTooLong path reason

        "Busy" ->
            Busy path

        _ ->
            Io path reason
