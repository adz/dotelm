module Count exposing (words)

import Task exposing (Task)
import TextFile


{-| How many words a file has, or why it cannot say.
-}
words : String -> Task String Int
words path =
    TextFile.read path
        |> Task.map (String.words >> List.filter ((/=) "") >> List.length)
        |> Task.mapError TextFile.describe
