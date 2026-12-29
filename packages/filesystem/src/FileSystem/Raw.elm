foreign module FileSystem.Raw exposing
    ( appendLine
    , createDirectory
    , deleteFile
    , exists
    , getFileLastWriteTimeUtc
    , getFileLength
    , getFullPath
    , getParent
    , moveFile
    , names
    , readAllBytes
    , readAllText
    , readLines
    , whileLocked
    , writeAllBytes
    , writeAllTextAtomic
    )

{-| What the system does. A failure is the name of a case of `FileSystem.Error`, and the reason in words.
-}

import Bytes exposing (Bytes)
import Task exposing (Task)


appendLine : String -> String -> Task ( String, String ) ()


createDirectory : String -> Task ( String, String ) ()


deleteFile : String -> Task ( String, String ) ()


exists : String -> Task ( String, String ) Bool


{-| In milliseconds since the start of 1970.
-}
getFileLastWriteTimeUtc : String -> Task ( String, String ) Int


getFileLength : String -> Task ( String, String ) Int


getFullPath : String -> Task ( String, String ) String


getParent : String -> Task ( String, String ) (Maybe String)


{-| `FileNotFound` is about the first path, and every other failure about the second.
-}
moveFile : String -> String -> Bool -> Task ( String, String ) ()


names : String -> Task ( String, String ) (List String)


readAllBytes : String -> Task ( String, String ) Bytes


readAllText : String -> Task ( String, String ) String


readLines : String -> Task ( String, String ) (List String)


{-| Tries once to take the lock, and lets go of it however the work ends.
-}
whileLocked : String -> Task ( String, String ) value -> Task ( String, String ) value


writeAllBytes : String -> Bytes -> Task ( String, String ) ()


writeAllTextAtomic : String -> String -> Task ( String, String ) ()
