# FileSystem

In the package dotelm/filesystem. To use it: `dotelm install dotelm/filesystem`

Files and folders. `Files` has what is built on this: whole files replaced at once, lines that are kept, and locks.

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

## Error

```elm
type Error
    = FileNotFound String
    | DirectoryNotFound String
    | Unauthorized String String
    | InvalidPath String String
    | PathTooLong String String
    | Busy String
    | Io String String
```

What went wrong, with the path that was given, and with the reason in words where the kind does not say it all.
`Busy` is a file that another program has locked.

## describe

```elm
describe : Error -> String
```

The error in words, for whoever uses the program.

## readAllText

```elm
readAllText : String -> Task Error String
```

The whole text of a file. It is `FileNotFound` when there is no such file, and `DirectoryNotFound` when its folder
isn't there either.

## readAllBytes

```elm
readAllBytes : String -> Task Error Bytes
```

All bytes of a file.

## writeAllBytes

```elm
writeAllBytes : String -> Bytes -> Task Error ()
```

Writes a file, over the one that is there. Its folder has to be there. It takes no trouble for when the program or
the computer stops meanwhile: the file is then half written. `Files.writeAllTextAtomic` does.

## exists

```elm
exists : String -> Task Error Bool
```

Whether there is a file or a folder with this path.

## getFileLength

```elm
getFileLength : String -> Task Error Int
```

How many bytes a file has.

## getFileLastWriteTimeUtc

```elm
getFileLastWriteTimeUtc : String -> Task Error Time.Posix
```

When a file was last written to.

## moveFile

```elm
moveFile : String -> String -> Bool -> Task Error ()
```

Gives a file another path. With `True` it takes the place of a file that is there, and with `False` that is a
failure. The folder has to be there.

    FileSystem.moveFile "orders.new" "orders" True

## deleteFile

```elm
deleteFile : String -> Task Error ()
```

Takes a file away. It is no failure when there is no such file.

## names

```elm
names : String -> Task Error (List String)
```

The names of the files in a folder, in order. There are none when there is no such folder. Names that begin with a
dot are left out.

## createDirectory

```elm
createDirectory : String -> Task Error ()
```

Makes a folder, with those that it is in. It is no failure when it is there already.

## getFullPath

```elm
getFullPath : String -> Task Error String
```

The path from the root of the disk, without `.` and `..`. The file does not have to be there.

## getParent

```elm
getParent : String -> Task Error (Maybe String)
```

The full path of the folder that this file or folder is in, or `Nothing` at the root.

## fromRaw

```elm
fromRaw : String -> Task ( String, String ) value -> Task Error value
```

For `Files`: gives a failure of the system its kind and its path.
