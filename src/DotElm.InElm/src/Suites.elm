module Suites exposing (hasRules, path, roots, source, told)

{-| How the tests of a project get to run. A small module is written that names all of them, and Test.DotElm, which
dotelm adds to the test library, runs the one that is asked for.
-}

import Array
import Checked exposing (GlobalName, ModuleId, Type(..))
import Core exposing (Definition, Expr(..), Module)
import Dict exposing (Dict)
import Set exposing (Set)
import Syntax exposing (Range(..))


{-| Its last folder is no `src`, so the module's name is all of it.
-}
path : String
path =
    "Generated/Tests.elm"


{-| The names of all exposed values of type `Test` in the project's tests.
-}
roots : (ModuleId -> String) -> List Module -> List GlobalName
roots pathOf modules =
    testsIn pathOf modules |> .exposed |> List.map (.definition >> .name)


{-| The module that runs the wanted ones of the exposed `Test`s of the project's tests, and that has the tests that
nobody runs. `pathOf` is where the source of a module is.
-}
source : (GlobalName -> Bool) -> (ModuleId -> String) -> List Module -> String
source isWanted pathOf modules =
    let
        { exposed, unused } =
            testsIn pathOf modules

        wanted =
            exposed |> List.filter (.definition >> .name >> isWanted)
    in
    text
        (wanted |> List.map (root pathOf))
        (unused |> List.map (place pathOf))
        (homes wanted)


{-| The same tests for the tool, one on each line, so that it knows them without running anything. The roots are in the
order in which the program has them. Those that are not wanted are not in it, and say what they said before.
-}
told : (GlobalName -> Bool) -> (ModuleId -> String) -> List Module -> List String
told isWanted pathOf modules =
    let
        { exposed, unused } =
            testsIn pathOf modules

        kindOf { definition } =
            if isWanted definition.name then
                "root"

            else
                "same"

        line kind item =
            [ ".test"
            , kind
            , numbersOf item.range |> List.map String.fromInt |> String.join ","
            , fullName item
            , pathOf item.home
            ]
                |> String.join " "
    in
    List.map (\item -> line (kindOf item) item) exposed ++ List.map (line "unused") unused


{-| The exposed tests of the project, and values with tests that none of those gets to.
-}
testsIn : (ModuleId -> String) -> List Module -> { exposed : List Written, unused : List Written }
testsIn pathOf modules =
    let
        written =
            modules
                |> List.filter (\{ home } -> home.package == "app" && String.startsWith "tests/" (pathOf home))
                |> List.concatMap definitionsOf

        exposed =
            written |> List.filter (\{ isExposed, definition } -> isExposed && isTest (typeOf definition.body))

        bodies =
            written |> List.map (\{ definition } -> ( keyOf definition.name, definition.body )) |> Dict.fromList

        reached =
            exposed |> List.map (.definition >> .name >> keyOf) |> reach bodies Set.empty

        isUnused { definition } =
            not (Set.member (keyOf definition.name) reached) && holdsTests (typeOf definition.body)
    in
    { exposed = exposed, unused = List.filter isUnused written }


{-| Whether anything has to be proved: a condition or an invariant of the project, one of a library whose functions the
project uses, or an exposed property.
-}
hasRules : (ModuleId -> String) -> List Module -> Bool
hasRules pathOf modules =
    let
        ( own, libraries ) =
            List.partition (\{ home } -> home.package == "app") modules

        isProperty { isExposed, definition } =
            isExposed && givesBool (typeOf definition.body)

        isForRules home =
            pathOf home |> String.split "/" |> List.any (\part -> part == "checks" || part == "tests")

        isRuled item =
            not (List.isEmpty item.conditions && List.isEmpty item.invariants)

        hasProperty item =
            isForRules item.home && List.any isProperty (definitionsOf item)

        ruled =
            libraries |> List.filter isRuled |> List.map (.home >> .name) |> Set.fromList

        isUsing item =
            definitionsOf item
                |> List.concatMap (.definition >> .body >> namesIn)
                |> List.any (\( home, _ ) -> Set.member home ruled)
    in
    List.any isRuled own || List.any hasProperty own || (not (Set.isEmpty ruled) && List.any isUsing own)


givesBool : Type -> Bool
givesBool kind =
    case kind of
        Function _ result ->
            givesBool result

        Named { home, name } [] ->
            home.name == [ "Basics" ] && name == "Bool"

        _ ->
            False


type alias Written =
    { home : ModuleId, range : Maybe Range, isExposed : Bool, definition : Definition }


definitionsOf : Module -> List Written
definitionsOf { home, definitions, exports, sites } =
    let
        ranges =
            Array.fromList sites

        one definition =
            { home = home
            , range = Array.get (siteOf definition.body) ranges
            , isExposed = Set.member definition.name.name exports
            , definition = definition
            }
    in
    definitions |> List.concatMap Tuple.second |> List.map one


typeOf : Expr -> Type
typeOf (Expr kind _ _) =
    kind


siteOf : Expr -> Int
siteOf (Expr _ site _) =
    site


isTest : Type -> Bool
isTest kind =
    case kind of
        Named { home, name } [] ->
            (home.name == [ "Test", "Internal" ] && name == "Test")
                && String.startsWith "elm-explorations/test@" home.package

        _ ->
            False


{-| Whether a value of this type holds tests. A function only makes them, so it may stay unused.
-}
holdsTests : Type -> Bool
holdsTests kind =
    case kind of
        Named _ arguments ->
            isTest kind || List.any holdsTests arguments

        Tuple items ->
            List.any holdsTests items

        Record fields _ ->
            Dict.values fields |> List.any holdsTests

        _ ->
            False


type alias Key =
    ( List String, String )


keyOf : GlobalName -> Key
keyOf { home, name } =
    ( home.name, name )


{-| The definitions with these names and all that they use.
-}
reach : Dict Key Expr -> Set Key -> List Key -> Set Key
reach bodies found names =
    case names of
        [] ->
            found

        name :: others ->
            if Set.member name found then
                reach bodies found others

            else
                reach bodies
                    (Set.insert name found)
                    ((Dict.get name bodies |> Maybe.map namesIn |> Maybe.withDefault []) ++ others)


namesIn : Expr -> List Key
namesIn (Expr _ _ form) =
    case form of
        Core.Global name _ ->
            [ keyOf name ]

        _ ->
            Core.children form |> List.concatMap namesIn


homes : List Written -> List String
homes items =
    items |> List.map (.home >> .name >> String.join ".") |> Set.fromList |> Set.toList


root : (ModuleId -> String) -> Written -> String
root pathOf item =
    "{ id = "
        ++ quoted (fullName item)
        ++ ", place = "
        ++ placeOf pathOf item
        ++ ", test = \\_ -> "
        ++ fullName item
        ++ " }"


place : (ModuleId -> String) -> Written -> String
place pathOf item =
    "( " ++ quoted (fullName item) ++ ", " ++ placeOf pathOf item ++ " )"


fullName : Written -> String
fullName { definition } =
    String.join "." (definition.name.home.name ++ [ definition.name.name ])


placeOf : (ModuleId -> String) -> Written -> String
placeOf pathOf { home, range } =
    "{ path = "
        ++ quoted (pathOf home)
        ++ ", range = [ "
        ++ String.join ", " (List.map String.fromInt (numbersOf range))
        ++ " ] }"


numbersOf : Maybe Range -> List Int
numbersOf range =
    case range of
        Just (Range start line column finish lastLine lastColumn) ->
            [ start, line, column, finish, lastLine, lastColumn ]

        Nothing ->
            [ 0, 1, 1, 0, 1, 1 ]


quoted : String -> String
quoted text_ =
    "\"" ++ (text_ |> String.replace "\\" "\\\\" |> String.replace "\"" "\\\"") ++ "\""


text : List String -> List String -> List String -> String
text wanted unused modules =
    let
        listed items =
            "        [ " ++ String.join "\n        , " items ++ "\n        ]"
    in
    [ "module Generated.Tests exposing (program)", "", "import Test.DotElm" ]
        ++ List.map ((++) "import ") modules
        ++ [ ""
           , ""
           , "program ="
           , "    Test.DotElm.program"
           , listed wanted
           , listed unused
           , ""
           ]
        |> String.join "\n"
