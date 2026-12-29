foreign module FileSystem.Raw exposing
    ( appendLine
    , deleteFile
    , exists
    , getFullPath
    , getParent
    , names
    , readAllText
    , readLines
    , whileLocked
    , writeAllTextAtomic
    )

{-| What the system does. A failure is the name of a case of `FileSystem.Error`, and the reason in words.
-}

import Task exposing (Task)


appendLine : String -> String -> Task ( String, String ) ()


deleteFile : String -> Task ( String, String ) ()


exists : String -> Task ( String, String ) Bool


getFullPath : String -> Task ( String, String ) String


getParent : String -> Task ( String, String ) (Maybe String)


names : String -> Task ( String, String ) (List String)


readAllText : String -> Task ( String, String ) String


readLines : String -> Task ( String, String ) (List String)


{-| Tries once to take the lock, and lets go of it however the work ends.
-}
whileLocked : String -> Task ( String, String ) value -> Task ( String, String ) value


writeAllTextAtomic : String -> String -> Task ( String, String ) ()
