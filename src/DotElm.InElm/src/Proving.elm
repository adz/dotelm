module Proving exposing (Earlier, Request, Said(..), asking, conversation, converse, linesOf, worldOf)

{-| The conversation about the rules of a project, as lines of text. The last thing it says is the answers.

A question is a line: `solve MILLISECONDS SCRIPT`, `load PROGRAM`, or `run PROGRAM FUNCTION apart|here MILLISECONDS
CASES`,
where a case is numbers with a comma between, and there is a semicolon between two. In texts a new line is written `\n`,
as `Told` does. There is an answer for each question, in the same order.

-}

import Checked exposing (GlobalName, ModuleId, TypeName)
import Core exposing (Module)
import Dict exposing (Dict)
import Proof.Answers as Answers exposing (Report)
import Proof.Asking as Asking exposing (Asking(..), Question(..))
import Proof.Model exposing (Answer, Verdict(..))
import Proof.Primitives as Primitives
import Proof.Reaching exposing (World)
import Proof.Review as Review
import Proof.Wording as Wording
import Provided exposing (Provided)
import Set exposing (Set)
import Told


{-| `make` writes a .NET program of modules in which these functions can be called, `contents` the types that hold
another
one of .NET, and `paths` where each module is.
-}
type alias Request =
    { contents : Dict TypeName GlobalName
    , paths : Dict ( String, List String ) String
    , make : List Module -> List GlobalName -> String
    , review : Maybe Earlier
    }


{-| What a review compares the rules with: `texts` has the source of each module.
-}
type alias Earlier =
    { title : String, before : List Review.Entry, texts : Review.Sources }


type Said
    = Asks String (List String -> Said)
    | Says String


asking : Request -> Provided -> List Module -> Said
asking request given modules =
    let
        named =
            modules |> List.map (\owner -> ( ( owner.home.package, owner.home.name ), owner )) |> Dict.fromList

        reviewed answers =
            case request.review of
                Nothing ->
                    ""

                Just { title, before, texts } ->
                    let
                        ( text, payload ) =
                            Review.review { title = title, before = before } texts named answers
                    in
                    "review\t" ++ Told.escaped text ++ "\t" ++ Told.escaped payload ++ "\n"
    in
    named
        |> Answers.prove (worldOf request given)
        |> said (\answers -> linesOf request.paths answers ++ reviewed answers)


said : (Report -> String) -> Asking Report -> Said
said written asked =
    conversation written asked


{-| Has the conversation, writing its last word with `written`.
-}
conversation : (value -> String) -> Asking value -> Said
conversation written =
    converse Asks (written >> Says)


{-| The same for another who asks: `asks` is given the questions and what to do with their answers.
-}
converse : (String -> (List String -> said) -> said) -> (value -> said) -> Asking value -> said
converse asks says asked =
    case asked of
        Answered value ->
            says value

        Waiting questions go ->
            asks (questions |> List.map (textOf >> (\text -> text ++ "\n")) |> String.concat)
                (List.map Told.unescaped >> go >> converse asks says)


textOf : Question -> String
textOf question =
    case question of
        Solve milliseconds script ->
            "solve " ++ String.fromInt milliseconds ++ " " ++ Told.escaped script

        Load program ->
            "load " ++ Told.escaped program

        Run program function isApart milliseconds cases ->
            [ "run"
            , program
            , function
            , if isApart then
                "apart"

              else
                "here"
            , String.fromInt milliseconds
            , cases |> List.map (String.join ",") |> String.join ";"
            ]
                |> String.join " "

        Tests program ->
            "tests " ++ Told.escaped program

        Pause ->
            "pause"


linesOf : Dict ( String, List String ) String -> Report -> String
linesOf paths answers =
    answers |> List.map (lineOf paths) |> String.concat


lineOf : Dict ( String, List String ) String -> Answer -> String
lineOf paths answer =
    let
        verdict =
            case answer.verdict of
                Proved ->
                    "proved"

                Refuted ->
                    "refuted"

                Refused ->
                    "refused"

                Unknown ->
                    "unknown"

        nameOf { home, name } =
            home.package ++ " " ++ String.join "." home.name ++ " " ++ name

        path =
            Dict.get ( answer.place.home.package, answer.place.home.name ) paths |> Maybe.withDefault ""

        optional write value =
            value |> Maybe.map write |> Maybe.withDefault ""
    in
    ([ "answer"
     , nameOf answer.property
     , verdict
     , answer.code
     , Told.escaped path
     ]
        ++ Told.places answer.place.range
        ++ [ Told.escaped answer.expected
           , Told.escaped answer.found
           , Told.escaped answer.hint
           , String.fromInt answer.samples
           , String.fromInt answer.met
           , optional String.fromInt answer.bound
           , optional (Wording.reasonText >> Told.escaped) answer.reason
           , optional Told.escaped answer.counterexample
           , answer.lemmas |> List.map nameOf |> String.join ";"
           ]
    )
        |> String.join "\t"
        |> (\line -> line ++ "\n")


{-| What the prover may take for granted about the project and about what .NET provides.
-}
worldOf :
    { request
        | contents : Dict TypeName GlobalName
        , paths : Dict ( String, List String ) String
        , make : List Module -> List GlobalName -> String
    }
    -> Provided
    -> World
worldOf { contents, paths, make } { outside, effects } =
    let
        -- Our own functions have been looked at, and what they do has been tested against what the prover takes them
        -- for.
        isOurs class =
            String.startsWith "DotElm.Core." class

        ours =
            outside.functions |> Dict.filter (\_ { method } -> isOurs method)

        calculates view { needs } =
            List.isEmpty needs && not (Dict.member view effects) && view /= "Elm.Kernel.Debug.log"

        foreign =
            outside.classes |> Dict.filter (\_ class -> not (isOurs class)) |> Dict.keys |> Set.fromList

        isCheck { package, name } =
            package
                == "app"
                && (Dict.get ( package, name ) paths
                        |> Maybe.withDefault ""
                        |> String.replace "\\" "/"
                        |> String.split "/"
                        |> List.any (\folder -> folder == "checks" || folder == "tests")
                   )
    in
    { isCheck = isCheck
    , pathOf = \{ package, name } -> Dict.get ( package, name ) paths |> Maybe.withDefault (String.join "." name)
    , trusted = Dict.keys ours |> Set.fromList |> Set.intersect Primitives.views
    , runnable = Dict.filter calculates ours |> Dict.keys |> Set.fromList
    , reviewed = Dict.keys ours |> Set.fromList
    , foreign = Set.union foreign (Dict.keys contents |> Set.fromList)
    , listed = Dict.keys contents |> Set.fromList
    , outside = Dict.keys outside.classes |> Set.fromList
    , runsAll = False
    , make = make
    }
