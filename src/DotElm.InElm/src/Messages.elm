module Messages exposing (made)

{-| `dotelm messages`: from the text of a grammar to an Elm module that reads and writes its messages.
-}

import Messages.Grammar exposing (Problem)
import Messages.Module
import Messages.Rules
import Messages.Written


{-| The name of the module and its text, which is not formatted yet.
-}
made : String -> String -> Result Problem ( String, String )
made source text =
    Messages.Written.read text
        |> Result.andThen Messages.Rules.checked
        |> Result.andThen
            (\grammar -> Messages.Module.written source grammar |> Result.map (Tuple.pair grammar.name))
