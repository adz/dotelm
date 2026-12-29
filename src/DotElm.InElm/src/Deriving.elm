module Deriving exposing (Request, Written, added, answered, codeOf, placed, requests, told)

{-| The lines `deriving` of a module: what each asks of a library, and what the library's function answers.

The values made here have the shape of the types in packages/derive/src/Derive.elm.

-}

import Checked exposing (ModuleId)
import Core
import Dict
import Evaluator exposing (Value(..))
import Parsing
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


{-| A mistake in what a library wrote is told where the library is named, because nobody can see the place it is in.
-}
told : List Written -> { error | range : Range, found : String } -> { error | range : Range, found : String }
told derived error =
    case writerOf derived error.range of
        Just one ->
            { error | range = one.range, found = error.found ++ ", in the code that " ++ one.library ++ " writes" }

        Nothing ->
            error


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
    in
    if List.isEmpty derived then
        found

    else
        { found
            | sites = List.map place found.sites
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
                Err "A type with variables can't have deriving yet."
            )
    in
    case declaration of
        TypeAlias (At _ name) variables (At _ (RecordType Nothing fields)) ->
            Just (described name variables (Ok (made "Shape" 0 "Record" [ Items (List.map field fields) ])))

        TypeAlias (At _ name) variables _ ->
            Just (described name variables (Err "Only a record and a type with cases can have deriving."))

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
