module MissingTests exposing (all)

{-| Checks of the small parts that name changes and choose their order.
-}

import Changes
import Checked exposing (GlobalName, Type(..), typeName)
import Core exposing (Constant(..), Definition, Expr(..), Form(..))
import Dict
import Missing
import Proof.Differing as Differing
import Proof.Model exposing (Plan)


all : List ( String, Bool )
all =
    [ ( "missing.randomValues follows the seeded generator", randomValuesMatch )
    , ( "missing.partsOfSource names each declaration as a change does", partsMatchChanges )
    , ( "differing.numbersIn finds the constants a definition reaches", numbersFound )
    , ( "differing.mutationCases includes the numbers in the code", numbersTried )
    ]


randomValuesMatch : Bool
randomValuesMatch =
    Missing.randomValues 0 6
        == [ 1559595546, 1755192844, 1649316166, 1198642031, 442452829, 1200195957 ]
        && Missing.randomValues 217 3
        == [ 198720511, 1050474647, 962967365 ]


sourceText : String
sourceText =
    "module One exposing (one)\n\n\none =\n    1\n"


partsMatchChanges : Bool
partsMatchChanges =
    let
        parts =
            Missing.partsOfSource "src/One.elm" sourceText

        firstPart =
            Changes.lines [ ( "src/One.elm", sourceText ) ]
                |> String.split "\n"
                |> List.filter ((/=) "")
                |> List.head
                |> Maybe.andThen
                    (\line -> String.split "\t" line |> List.drop 5 |> List.head)
    in
    List.length parts
        == 1
        && (List.head parts == firstPart)


intType : Type
intType =
    Named { home = { package = "elm/core@1.0.5", name = [ "Basics" ] }, name = "Int" } []


appName : String -> GlobalName
appName name =
    { home = { package = "app", name = [ "One" ] }, name = name }


definitionWith : List Int -> Definition
definitionWith numbers =
    let
        term number =
            Expr intType 0 (Constant (Number (String.fromInt number)))

        combine number rest =
            Expr intType 0 (Apply (term number) [ rest ])
    in
    { name = appName "one"
    , quantified = []
    , body =
        case List.reverse numbers of
            last :: earlier ->
                List.foldl combine (term last) earlier

            [] ->
                term 0
    }


numbersFound : Bool
numbersFound =
    let
        definition =
            definitionWith [ 73192, 5, 73192 ]
    in
    Differing.numbersIn (Dict.singleton (typeName definition.name) definition) definition
        == [ 73192, 5 ]


numbersTried : Bool
numbersTried =
    let
        plan =
            { arguments = [], bits = [ True, False ], isBounded = False, sizes = [] }

        cases =
            Differing.mutationCases plan [ 73192 ] 0
    in
    List.member [ "1", "73192" ] cases
        && List.member [ "0", "73192" ] cases
        && List.member [ "1", "-1" ] cases
        && List.member [ "1", "73191" ] cases
        && List.member [ "1", "73193" ] cases
