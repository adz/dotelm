module Proof.Explained exposing (attempt, isAbout)

{-| Tells what the prover tried, for `dotelm prove --why`. Each try says what was known and asked in the words of the
source, and what came of it. Without `--why` nothing here does any work, and no question changes.
-}

import Checked exposing (GlobalName, TypeName, typeName)
import Core exposing (Definition, Expr(..))
import Dict exposing (Dict)
import Proof.Asking as Asking exposing (Asking(..), Question(..))
import Proof.Model exposing (Explaining)
import Proof.Readable as Readable
import Told


{-| `how` says what is tried, and `outcome` what came of it.
-}
attempt :
    Maybe Explaining
    -> Dict TypeName Definition
    -> Definition
    -> String
    -> (value -> String)
    -> Asking value
    -> Asking value
attempt explaining definitions definition how outcome asking =
    case explaining of
        Nothing ->
            asking

        Just wanted ->
            if wanted.isWanted definition.name then
                watched [] asking
                    |> Asking.andThen
                        (\( value, asked ) ->
                            Asking.ask (Tell (noteOf wanted definitions definition how (outcome value) asked))
                                |> Asking.map (\_ -> value)
                        )

            else
                asking


{-| The same work, with each question to the solver and its answer.
-}
watched : List ( String, String ) -> Asking value -> Asking ( value, List ( String, String ) )
watched before asking =
    case asking of
        Answered value ->
            Answered ( value, List.reverse before )

        Waiting questions go ->
            let
                scriptOf question answer =
                    case question of
                        Solve _ script ->
                            Just ( script, answer )

                        _ ->
                            Nothing
            in
            Waiting questions
                (\answers ->
                    let
                        asked =
                            List.map2 scriptOf questions answers |> List.filterMap identity
                    in
                    watched (List.reverse asked ++ before) (go answers)
                )


{-| Lines of a word and what it is about. `end` starts another end of the condition, with what is known there.
-}
noteOf : Explaining -> Dict TypeName Definition -> Definition -> String -> String -> List ( String, String ) -> String
noteOf { place, rules } definitions { name, body } how outcome asked =
    let
        -- What a function requires or ensures is a definition that nobody wrote.
        conditionsOf global =
            if String.startsWith "$requires/" global.name || String.startsWith "$ensures/" global.name then
                Dict.get (typeName global) definitions |> Maybe.map .body

            else
                Nothing

        (Expr _ site _) =
            body

        line word texts =
            String.join "\t" (word :: List.map Told.escaped texts)

        -- What a function promises is told as the rule that it is, with what the function requires.
        condition =
            Dict.get (typeName name) definitions |> Maybe.map .body |> Maybe.withDefault body

        names =
            { locals = Dict.empty, rules = rules, conditions = conditionsOf }

        endOf way =
            line "end" [ way.asked ] :: List.map (List.singleton >> line "known") way.known
    in
    [ line "about" [ name.name ]
    , line "at" [ place name.home site ]
    , line "tried" [ how, outcome ]
    ]
        ++ List.concatMap endOf (Readable.waysTo names condition)
        ++ List.map (\( script, answer ) -> line "question" [ script, answer ]) asked
        |> String.join "\n"


{-| Whether something is about what the user named: a definition with or without its module, or one rule of it as the
messages write it. The prover's own names have the definition's behind a word of theirs.
-}
isAbout : String -> GlobalName -> Bool
isAbout wanted { home, name } =
    let
        own =
            if String.startsWith "$" name then
                String.split "/" name |> List.drop 1 |> String.join "/"

            else
                name

        matches full =
            full == wanted || String.startsWith (wanted ++ "/") full
    in
    matches own || matches (String.join "." home.name ++ "." ++ own)
