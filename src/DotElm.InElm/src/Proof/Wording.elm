module Proof.Wording exposing
    ( answer
    , bounded
    , diagnostic
    , finish
    , flagsHint
    , incompleteAnswer
    , ofLibrary
    , programHint
    , quoted
    , reasonText
    , standingAlone
    , untested
    )

{-| What the answers about rules say.
-}

import Checked exposing (GlobalName)
import Core exposing (Definition, Expr(..), Module)
import Dict exposing (Dict)
import Proof.Model exposing (Answer, ForeignExample, Modules, Place, Reason(..), Verdict(..), placeOf)
import Syntax exposing (ConditionKind(..))


reasonText : Reason -> String
reasonText reason =
    case reason of
        TermBudget characters terms ->
            "SMT term-size bound exhausted ("
                ++ String.fromInt (characters // 1048576)
                ++ " MiB / "
                ++ String.fromInt terms
                ++ " terms); simplify the property"

        SolverTimeout ->
            "z3 exceeded its per-property time limit"

        SolverUndecided ->
            "z3 could not decide the query within its time limit"

        FunctionModelUnconfirmed ->
            "the proof found a possible failure for a function, but none of the functions tried failed"

        Unsupported detail ->
            detail

        SolverFailure detail ->
            detail

        ProverBug detail ->
            "prover bug: " ++ detail


{-| What an answer says that nobody has a better hint for.
-}
usualHint : String
usualHint =
    "Simplify the property, add bounds, or check the unsupported dependency separately."


{-| The words for a rule at a site of this module.
-}
diagnostic : Module -> Int -> String -> Verdict -> String -> Answer -> Answer
diagnostic owner site name verdict reason before =
    let
        ( code, word, hint ) =
            case verdict of
                Proved ->
                    ( "Q001", "proved", "Keep this property when changing its dependencies." )

                Refuted ->
                    ( "Q002", "refuted", refutedHint )

                Refused ->
                    ( "Q006", "not checked", usualHint )

                Unknown ->
                    ( "Q003", "unknown", usualHint )
    in
    { before
        | place = placeOf owner site
        , code = code
        , expected = name ++ " returns True without a fault for all its arguments"
        , found = word ++ ": " ++ reason
        , hint = hint
    }


{-| The flags of a program are what it is given when it starts.
-}
flagsHint : String
flagsHint =
    "The flags come from outside, where nothing checks a rule. Give them a type without one, such as a Json value, "
        ++ "and read or test them in init."


{-| The other values that a program gives to its functions are its model and its messages.
-}
programHint : String
programHint =
    "Nothing asks whether what this program holds keeps the rule. Say the type in the signature of the program, "
        ++ "as in Program () Model Msg, and it is asked where it is made."


refutedHint : String
refutedHint =
    "Correct the function or guard its inputs; keep this counterexample as a regression test."


answer : Module -> Definition -> Verdict -> Maybe String -> String -> Answer
answer owner { name, body } verdict example reason =
    let
        (Expr _ site _) =
            body
    in
    diagnostic owner
        site
        name.name
        verdict
        reason
        { property = name
        , verdict = verdict
        , counterexample = example
        , place = placeOf owner site
        , code = ""
        , expected = ""
        , found = ""
        , hint = ""
        , samples = 0
        , met = 0
        , bound = Nothing
        , reason = Nothing
        , lemmas = []
        , standsAlone = False
        }


standingAlone : Module -> Definition -> String -> Answer
standingAlone owner definition basis =
    let
        proved =
            answer owner definition Proved Nothing basis
    in
    { proved | standsAlone = True }


{-| A rule that rests on what a .NET function gives, which can be any value of its type.
-}
untested : Module -> Definition -> String -> Maybe ForeignExample -> Answer
untested owner definition function example =
    let
        ( description, functions ) =
            case example of
                Just model ->
                    describeForeign model

                Nothing ->
                    ( "does not hold for every value that "
                        ++ function
                        ++ " can give: it is written in .NET, and nothing tests it"
                    , function
                    )

        refuted =
            answer owner definition Refuted Nothing description
    in
    { refuted
        | hint =
            "Test the results from "
                ++ functions
                ++ " before this rule depends on them, and say what happens otherwise."
    }


describeForeign : ForeignExample -> ( String, String )
describeForeign model =
    let
        results =
            List.map (\call -> call.name ++ " gives " ++ call.result) model.calls

        functions =
            model.calls |> List.map .name |> uniqueNames

        inputs =
            if List.isEmpty model.inputs then
                ""

            else
                ", with " ++ String.join ", " model.inputs

        cause =
            case functions of
                [ one ] ->
                    one ++ " is written in .NET, and nothing tests what it gives"

                _ ->
                    String.join " and " functions ++ " are written in .NET, and nothing tests what they give"

        arguments call =
            if List.isEmpty call.arguments then
                Nothing

            else
                Just (call.name ++ " was given " ++ String.join ", " call.arguments)

        details =
            case List.filterMap arguments model.calls of
                [] ->
                    ""

                given ->
                    ". In this case, " ++ String.join "; " given

        otherCalls =
            if model.omitsCalls then
                ". Other calls in this case are not shown"

            else
                ""
    in
    ( "does not hold when " ++ String.join "; " results ++ inputs ++ ": " ++ cause ++ details ++ otherCalls
    , String.join " and " functions
    )


uniqueNames : List String -> List String
uniqueNames names =
    case names of
        [] ->
            []

        first :: rest ->
            first :: uniqueNames (List.filter ((/=) first) rest)


incompleteAnswer : Module -> Definition -> Reason -> Answer
incompleteAnswer owner definition reason =
    let
        unknown =
            answer owner definition Unknown Nothing (reasonText reason)
    in
    { unknown | reason = Just reason }


bounded : Module -> Definition -> Answer
bounded owner definition =
    let
        unknown =
            answer owner
                definition
                Unknown
                Nothing
                "proved up to 3 list elements (bounded); not a proof for arbitrary lists"
    in
    { unknown | bound = Just 3 }


{-| An answer about a condition shows where the condition is written, and its words. There can be thousands of rules, so
the conditions are looked at once.
-}
quoted : Modules -> List Answer -> List Answer
quoted modules answers =
    let
        known =
            conditions modules
    in
    answers
        |> List.map
            (\result ->
                case conditionOf known result.property of
                    Just ( place, text ) ->
                        { result | place = place, found = withQuote text result.found }

                    Nothing ->
                        result
            )


withQuote : String -> String -> String
withQuote text found =
    let
        quote =
            "; condition: `" ++ text ++ "`"
    in
    if String.endsWith quote found then
        found

    else
        found ++ quote


conditionOf : Dict String ( Place, String ) -> GlobalName -> Maybe ( Place, String )
conditionOf known property =
    case Dict.get (qualified property) known of
        Just found ->
            Just found

        Nothing ->
            -- An invariant is named after any of the slashes, since the name of a package has one too.
            afterSlashes property.name
                |> List.filterMap (\label -> Dict.get label known)
                |> List.head


afterSlashes : String -> List String
afterSlashes name =
    String.indexes "/" name |> List.map (\at -> String.dropLeft (at + 1) name)


qualified : GlobalName -> String
qualified { home, name } =
    home.package ++ "::" ++ String.join "." (home.name ++ [ name ])


{-| The first of two with the same name counts.
-}
conditions : Modules -> Dict String ( Place, String )
conditions modules =
    Dict.values modules
        |> List.concatMap (\owner -> promises owner ++ invariants owner)
        |> List.reverse
        |> Dict.fromList


promises : Module -> List ( String, ( Place, String ) )
promises owner =
    owner.conditions
        |> List.filter (\{ function, kind } -> kind == Ensures && function.home == owner.home)
        |> List.map
            (\{ function, number, range, text } ->
                ( qualified { function | name = function.name ++ "/ensures" ++ String.fromInt number }
                , ( { home = owner.home, range = range }, text )
                )
            )


invariants : Module -> List ( String, ( Place, String ) )
invariants owner =
    owner.invariants
        |> List.concatMap
            (\{ definition, text } ->
                let
                    { name, body } =
                        definition

                    (Expr _ site _) =
                        body

                    found =
                        ( placeOf owner site, text )
                in
                [ name.name, String.join "." (name.home.name ++ [ name.name ]), qualified name ]
                    |> List.map (\label -> ( label, found ))
            )


{-| Nobody wrote the function that a library made for a type, so an answer about it speaks of the type. The rule itself
is at fault when it can't be worked out for some values. Anything else is a mistake of the library.
-}
ofLibrary : Modules -> Answer -> Answer
ofLibrary modules result =
    let
        { property, found, verdict } =
            result

        about =
            property.name |> String.split "/" |> List.head |> Maybe.withDefault ""

        ownerOf { home } =
            Dict.get ( home.package, home.name ) modules

        ruleOf owner =
            owner.conditions
                |> List.filter
                    (\{ function, kind, number } ->
                        kind == Ensures && function.name ++ "/ensures" ++ String.fromInt number == property.name
                    )
                |> List.head
                |> Maybe.andThen
                    (\{ text } ->
                        String.split " of " text
                            |> List.head
                            |> Maybe.andThen
                                (\label ->
                                    Dict.toList owner.ruleTexts
                                        |> List.filter (\( ( _, name ), _ ) -> name == "$rule/" ++ label)
                                        |> List.head
                                )
                    )
                |> Maybe.map Tuple.second

        -- The case, without the place in code that nobody can see.
        shortened =
            found
                |> String.split "; "
                |> List.filter (\part -> not (String.startsWith "condition: " part))
                |> List.map
                    (\part ->
                        case String.split " at " part of
                            [ start, place ] ->
                                if String.contains ("." ++ about ++ ":") place then
                                    start

                                else
                                    part

                            _ ->
                                part
                    )
                |> String.join "; "

        worded { library, typeName } rule =
            if String.startsWith "fails: F" found then
                { result
                    | expected = $"the rule `{rule}` of {typeName} to give True or False for all values"
                    , found = shortened
                    , hint =
                        "Test in the rule itself what the calculation needs, before it: "
                            ++ "`by /= 0 && modBy by count == 0`, or `count < 1000 && count * 2 < size`."
                }

            else
                { result
                    | expected = $"the code that {library} writes for {typeName} to keep `{rule}`"
                    , found = shortened
                    , hint =
                        if verdict == Refuted then
                            $"The mistake is in what {library} writes, not in {typeName}. "
                                ++ $"`dotelm derived {typeName}` shows it."

                        else
                            result.hint
                }
    in
    if verdict == Proved then
        result

    else
        ownerOf property
            |> Maybe.andThen
                (\owner -> Maybe.map2 worded (Dict.get about owner.derived) (ruleOf owner))
            |> Maybe.withDefault result


{-| Each outcome has its own code, so that nobody has to read a reason to tell them apart.
-}
finish : Answer -> Answer
finish result =
    let
        isUnmet =
            code
                == "Q006"
                && result.samples
                > 0
                && not (String.contains "none met the assumptions" result.found)

        ( code, word, hint ) =
            lastWord result

        reason =
            if isUnmet then
                "none of the " ++ String.fromInt result.samples ++ " cases that were tried met the assumptions"

            else
                case String.indexes ": " result.found of
                    colon :: _ ->
                        String.dropLeft (colon + 2) result.found

                    [] ->
                        result.found

        -- One that is only about this rule says more.
        hasOwnHint =
            (result.verdict == Unknown && not isUnmet && result.hint /= usualHint)
                || (result.verdict == Refuted && result.hint /= refutedHint)
    in
    { result
        | code = code
        , found = word ++ ": " ++ reason
        , hint =
            if hasOwnHint then
                result.hint

            else
                hint
    }


lastWord : Answer -> ( String, String, String )
lastWord { verdict, reason, met } =
    case ( verdict, reason ) of
        ( Proved, _ ) ->
            ( "Q001", "proved", "Keep this property when changing its dependencies." )

        ( Refuted, _ ) ->
            ( "Q002", "fails", refutedHint )

        ( Refused, _ ) ->
            ( "Q006", "not checked", "Make the value in a separate step that checks the rule." )

        ( Unknown, Just (ProverBug _) ) ->
            ( "Q003", "unknown", "Report the prover bug; the sampled cases are not a proof." )

        ( Unknown, _ ) ->
            if met == 0 then
                ( "Q006"
                , "not checked"
                , "No case was tried that it is about, so also write a test of what it says."
                )

            else
                ( "Q004"
                , "tested, not proved"
                , "The rule is useful as it is. Only a release asks for a proof, or for an approved exception."
                )
