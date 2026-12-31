module Deriving exposing (Request, Written, added, answered, codeOf, placed, reasonOf, requests, told)

{-| The lines `deriving` of a module: what each asks of a library, and what the library's function answers.

The values made here have the shape of the types in packages/derive/src/Derive.elm.

-}

import Array
import Checked exposing (ModuleId)
import Core
import Dict
import Evaluator exposing (Value(..))
import Parsing
import Set
import Syntax exposing (..)


{-| `range` is where the library's module is named, which is where its mistakes are told.
-}
type alias Request =
    { library : List String, typeName : String, range : Range, described : Result String Value }


{-| What was added to a module for one request, from `start` in its text on, or why nothing was.
-}
type alias Written =
    { range : Range, library : String, typeName : String, start : Int, fault : Maybe String }


requests : String -> Parsing.Report -> List Request
requests text { declarations } =
    let
        rules =
            declarations |> List.filterMap (ruleIn text)

        shapes =
            declarations |> List.filterMap (shapeIn rules) |> Dict.fromList

        asked (At _ declaration) =
            case declaration of
                Deriving (At _ name) libraries ->
                    libraries |> List.map (request name)

                _ ->
                    []

        request name (At range library) =
            { library = String.split "." library
            , typeName = name
            , range = range
            , described = Dict.get name shapes |> Maybe.withDefault (Err "This type can't be read.")
            }
    in
    declarations |> List.concatMap asked


{-| The code that the library writes, or why it has none.
-}
answered : Evaluator.Program -> ModuleId -> Request -> Result String String
answered program home { library, described } =
    let
        ask value =
            Evaluator.call program { home = home, name = "derive" } [ value ]
    in
    case described |> Result.andThen ask of
        Ok (Made { name } [ Words found ]) ->
            if name == "Ok" then
                Ok found

            else
                Err found

        Ok _ ->
            Err (String.join "." library ++ ".derive has to give a Result String String.")

        Err reason ->
            Err reason


{-| Adds what a library writes below the module, as if someone had written it there. What it declares is exposed when
the type is.
-}
added :
    Request
    -> Result String String
    -> { source | text : String, tree : Parsing.Report, derived : List Written }
    -> { source | text : String, tree : Parsing.Report, derived : List Written }
added request answer source =
    let
        start =
            String.length source.text

        with fault =
            { range = request.range
            , library = String.join "." request.library
            , typeName = request.typeName
            , start = start
            , fault = fault
            }

        refused reason =
            { source | derived = source.derived ++ [ with (Just reason) ] }
    in
    case answer of
        Err reason ->
            refused reason

        Ok code ->
            let
                -- The empty lines give everything the place in the text that it has in the whole.
                more =
                    Parsing.parse (String.repeat (start + 3) "\n" ++ code)

                tree =
                    source.tree
            in
            case more.errors of
                { problem } :: _ ->
                    refused ("code with a mistake: expected " ++ problem.expected ++ ", found " ++ problem.found)

                [] ->
                    { source
                        | text = source.text ++ "\n\n\n" ++ code
                        , tree =
                            { tree
                                | header = Maybe.map (exposing_ request.typeName more.declarations) tree.header
                                , imports = tree.imports ++ more.imports
                                , declarations = tree.declarations ++ more.declarations
                                , end = more.end
                            }
                        , derived = source.derived ++ [ with Nothing ]
                    }


exposing_ : String -> List (Located Declaration) -> Located Header -> Located Header
exposing_ typeName declarations (At range (Header kind name (At place exports))) =
    let
        isType (At _ exported) =
            case exported of
                ExposedType (At _ one) _ ->
                    one == typeName

                _ ->
                    False

        value (At _ declaration) =
            case declaration of
                TypeAnnotation valueName _ ->
                    Just (At place (ExposedValue valueName))

                _ ->
                    Nothing

        more =
            case exports of
                Explicit items ->
                    if List.any isType items then
                        Explicit (items ++ List.filterMap value declarations)

                    else
                        exports

                ExposeAll ->
                    exports
    in
    At range (Header kind name (At place more))


{-| Why nothing was written, and what to do. A library can say that itself, on the lines below the reason.
-}
reasonOf : Written -> Maybe { found : String, hint : String }
reasonOf { library, typeName, fault } =
    let
        apart reason =
            case String.split "\n" reason of
                found :: ((_ :: _) as rest) ->
                    { found = found, hint = String.join " " rest }

                _ ->
                    { found = reason, hint = $"Correct {typeName}, or take {library} out of the line deriving." }
    in
    Maybe.map apart fault


type alias Told error =
    { error | code : String, range : Range, expected : String, found : String, hint : String }


{-| A function that the written code uses and that is not there, for a type inside this one.
-}
type alias Missing =
    { writer : Written, place : Place, name : String }


{-| `at` says where in a type another one is named, such as `the field line`.
-}
type alias Place =
    { at : String, typeName : String }


{-| A mistake in what a library wrote is told where the library is named, because nobody can see the place it is in. One
cause is told once: the functions that are not there for a type, and otherwise the first mistake in the code for a type.
What is wrong in the type itself too, such as a name in its rule, is told there alone.
-}
told :
    { source | text : String, tree : Parsing.Report, derived : List Written }
    -> List (Told error)
    -> List (Told error)
told { text, tree, derived } errors =
    let
        ( inside, own ) =
            errors |> List.partition (\error -> writerOf derived error.range /= Nothing)

        missing error =
            Maybe.map2
                (\writer name ->
                    placeFor (tree.declarations |> List.concatMap (placesIn writer.typeName)) name
                        |> Maybe.map (\place -> { writer = writer, place = place, name = name })
                )
                (writerOf derived error.range)
                (unknownName error)
                |> Maybe.andThen identity

        allMissing =
            List.filterMap missing inside

        isTold error =
            List.any (\other -> other.code == error.code && other.found == error.found) own

        cause error =
            case ( writerOf derived error.range, missing error ) of
                ( Nothing, _ ) ->
                    Nothing

                ( Just writer, Just one ) ->
                    Just ( writer.start, one.place.typeName, notThere (List.filter (isAlike one) allMissing) one error )

                ( Just writer, Nothing ) ->
                    if isTold error then
                        Nothing

                    else
                        Just ( writer.start, "", inCode text writer error )

        isAlike one other =
            one.writer.start == other.writer.start && one.place.typeName == other.place.typeName

        once ( start, about, error ) kept =
            if List.any (\( otherStart, otherAbout, _ ) -> start == otherStart && about == otherAbout) kept then
                kept

            else
                ( start, about, error ) :: kept
    in
    if List.isEmpty inside then
        errors

    else
        inside
            |> List.filterMap cause
            |> List.foldl once []
            |> List.reverse
            |> List.map (\( _, _, error ) -> error)
            |> List.append own


unknownName : { error | code : String, found : String } -> Maybe String
unknownName { code, found } =
    case ( code, String.split "'" found ) of
        ( "R001", [ "unknown value ", name, "" ] ) ->
            Just name

        ( "R002", [ "unexposed value ", name, "" ] ) ->
            Just name

        _ ->
            Nothing


{-| The functions for a type begin with its name, as `lineFromJson` for `Line`.
-}
placeFor : List Place -> String -> Maybe Place
placeFor places name =
    let
        isFor { typeName } =
            let
                start =
                    startOf typeName
            in
            String.startsWith start name
                && (String.dropLeft (String.length start) name |> String.toList |> List.head |> Maybe.map Char.isUpper)
                == Just True
    in
    places |> List.filter isFor |> List.head


startOf : String -> String
startOf typeName =
    case String.split "." typeName |> List.reverse of
        last :: path ->
            List.reverse ((String.toLower (String.left 1 last) ++ String.dropLeft 1 last) :: path) |> String.join "."

        [] ->
            typeName


notThere : List Missing -> Missing -> Told error -> Told error
notThere all { writer, place } error =
    let
        { typeName, at } =
            place

        names =
            case all |> List.map .name |> Set.fromList |> Set.toList |> List.reverse of
                last :: ((_ :: _) as others) ->
                    String.join ", " (List.reverse others) ++ " and " ++ last

                only ->
                    String.concat only
    in
    { error
        | range = writer.range
        , expected = $"functions of {writer.library} for {typeName}, in {at} of {writer.typeName}"
        , found = "no " ++ names
        , hint =
            if String.contains "." typeName then
                $"Add the line deriving {writer.library} to {typeName} if it is yours. "
                    ++ $"If not, give {at} a type of your own."

            else
                $"Add the line deriving {writer.library} to {typeName}, which writes all of them, "
                    ++ $"or write {names} for it."
    }


inCode : String -> Written -> Told error -> Told error
inCode text { range, library, typeName } error =
    let
        (Range from _ _ _ _ _) =
            error.range

        before =
            String.left from text |> String.split "\n" |> List.reverse |> List.head |> Maybe.withDefault ""

        after =
            String.dropLeft from text |> String.split "\n" |> List.head |> Maybe.withDefault ""
    in
    { error
        | range = range
        , found =
            $"{error.found}, in the code that {library} writes for {typeName}: `{String.trim (before ++ after)}`"
        , hint =
            if error.code == "R004" then
                $"Rename yours, or take {library} out of the line deriving of {typeName}."

            else
                $"Correct what this code uses of yours, or take {library} out of the line deriving. "
                    ++ $"`dotelm derived {typeName}` shows all of the code."
    }


placesIn : String -> Located Declaration -> List Place
placesIn typeName (At _ declaration) =
    let
        place at kind =
            typesIn kind |> List.map (Place at)
    in
    case declaration of
        TypeAlias (At _ name) _ (At _ (RecordType _ fields)) ->
            if name == typeName then
                fields
                    |> List.concatMap (\(At _ (TypeField (At _ label) kind)) -> place ("the field " ++ label) kind)

            else
                []

        CustomType (At _ name) _ cases ->
            if name == typeName then
                cases
                    |> List.concatMap
                        (\(At _ (Constructor (At _ label) kinds)) ->
                            List.concatMap (place ("the case " ++ label)) kinds
                        )

            else
                []

        _ ->
            []


typesIn : Located TypeSyntax -> List String
typesIn (At _ syntax) =
    case syntax of
        TypeName (At _ name) ->
            [ String.join "." name ]

        TypeApplication head kinds ->
            typesIn head ++ List.concatMap typesIn kinds

        TupleType kinds ->
            List.concatMap typesIn kinds

        RecordType _ fields ->
            fields |> List.concatMap (\(At _ (TypeField _ kind)) -> typesIn kind)

        FunctionType from to ->
            typesIn from ++ typesIn to

        _ ->
            []


{-| What libraries wrote for the types of a module, each with the name of the type and of the library.
-}
codeOf :
    { source | text : String, derived : List Written }
    -> List { typeName : String, library : String, code : String }
codeOf { text, derived } =
    let
        good =
            derived |> List.filter (.fault >> (==) Nothing)

        ends =
            (good |> List.drop 1 |> List.map .start) ++ [ String.length text ]

        code one end =
            { typeName = one.typeName, library = one.library, code = String.slice one.start end text |> String.trim }
    in
    List.map2 code good ends


{-| The same for what the prover and the program say.
-}
placed : List Written -> Core.Module -> Core.Module
placed derived found =
    let
        place range =
            writerOf derived range |> Maybe.map .range |> Maybe.withDefault range

        ranges =
            Array.fromList found.sites

        origin { name, body } =
            let
                (Core.Expr _ site _) =
                    body
            in
            Array.get site ranges
                |> Maybe.andThen (writerOf derived)
                |> Maybe.map (\one -> ( name.name, { library = one.library, typeName = one.typeName } ))
    in
    if List.isEmpty derived then
        found

    else
        { found
            | sites = List.map place found.sites
            , derived =
                found.definitions
                    |> List.concatMap Tuple.second
                    |> List.filterMap origin
                    |> Dict.fromList
            , conditions = found.conditions |> List.map (\condition -> { condition | range = place condition.range })
        }


writerOf : List Written -> Range -> Maybe Written
writerOf derived (Range from _ _ _ _ _) =
    derived |> List.filter (\one -> one.fault == Nothing && one.start <= from) |> List.reverse |> List.head


ruleIn : String -> Located Declaration -> Maybe ( String, Value )
ruleIn text (At _ declaration) =
    case declaration of
        InvariantDeclaration (At _ name) (At pattern _) (At condition _) ->
            Just
                ( name
                , record
                    [ ( "pattern", Words (written text pattern) )
                    , ( "condition", Words (written text condition) )
                    ]
                )

        _ ->
            Nothing


written : String -> Range -> String
written text (Range from _ _ to _ _) =
    String.slice from to text


shapeIn : List ( String, Value ) -> Located Declaration -> Maybe ( String, Result String Value )
shapeIn rules (At _ declaration) =
    let
        described name variables shape =
            ( name
            , if List.isEmpty variables then
                shape
                    |> Result.map
                        (\found ->
                            record
                                [ ( "name", Words name )
                                , ( "shape", found )
                                , ( "rules"
                                  , rules |> List.filter (Tuple.first >> (==) name) |> List.map Tuple.second |> Items
                                  )
                                ]
                        )

              else
                Err
                    ($"the variable {variables |> List.map (\(At _ one) -> one) |> String.join ", "} in {name}\n"
                        ++ $"Write {name} without variables, with the type that each stands for."
                    )
            )
    in
    case declaration of
        TypeAlias (At _ name) variables (At _ (RecordType Nothing fields)) ->
            Just (described name variables (Ok (made "Shape" 0 "Record" [ Items (List.map field fields) ])))

        TypeAlias (At _ name) variables _ ->
            let
                reason =
                    $"{name}, which is neither a record nor a type with cases\n"
                        ++ "Move the line deriving to one that is."
            in
            Just (described name variables (Err reason))

        CustomType (At _ name) variables cases ->
            Just (described name variables (Ok (made "Shape" 1 "Cases" [ Items (List.map caseOf cases) ])))

        _ ->
            Nothing


record : List ( String, Value ) -> Value
record =
    Dict.fromList >> Fields


made : String -> Int -> String -> List Value -> Value
made owner index name arguments =
    Made
        { owner = { home = { package = "dotelm/derive@1.0.0", name = [ "Derive" ] }, name = owner }
        , index = index
        , name = name
        , arity = List.length arguments
        }
        arguments


field : Located TypeField -> Value
field (At _ (TypeField (At _ name) kind)) =
    record [ ( "name", Words name ), ( "kind", kindOf kind ) ]


caseOf : Located Constructor -> Value
caseOf (At _ (Constructor (At _ name) kinds)) =
    record [ ( "name", Words name ), ( "kinds", Items (List.map kindOf kinds) ) ]


kindOf : Located TypeSyntax -> Value
kindOf (At _ syntax) =
    let
        named name kinds =
            made "Kind" 0 "Named" [ Words name, Items (List.map kindOf kinds) ]
    in
    case syntax of
        TypeVariable (At _ name) ->
            named name []

        TypeName (At _ name) ->
            named (String.join "." name) []

        TypeApplication (At _ (TypeName (At _ name))) kinds ->
            named (String.join "." name) kinds

        TypeApplication head _ ->
            kindOf head

        TupleType kinds ->
            made "Kind" 1 "Tuple" [ Items (List.map kindOf kinds) ]

        RecordType _ fields ->
            made "Kind" 2 "Nested" [ Items (List.map field fields) ]

        UnitType ->
            made "Kind" 3 "Unit" []

        FunctionType _ _ ->
            made "Kind" 4 "Function" []
