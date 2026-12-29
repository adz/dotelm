module RuleWords exposing (meant)

{-| Words that are nearly those of a rule, or that have something after them which can't be read.
-}


{-| What to write instead.
-}
meant : String -> Maybe String
meant word =
    case word of
        "require" ->
            Just "Write requires."

        "ensure" ->
            Just "Write ensures."

        "return" ->
            Just "To name the result, write returns. The value of the function is its last line, without a word."

        "returns" ->
            Just "Write one pattern after returns, such as returns ( first, second ), with rules and the body below it."

        "need" ->
            Just "Write needs."

        "needs" ->
            Just "Write names with a capital and commas between them, as in needs FileSystem, Terminal, then the body."

        _ ->
            Nothing
