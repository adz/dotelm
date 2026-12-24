module ShownTypes exposing (declared, hint)

{-| What the Elm version makes of the types in a source text, as lines for a test to compare.
-}

import Checked exposing (..)
import Codes
import Dict
import Parsing
import Reports exposing (Reports, report)
import ResolveTypes exposing (Declared)
import Syntax exposing (Declaration(..), Located(..), Range(..))


hint : String -> String
hint =
    Codes.hint


declared : String -> String
declared source =
    let
        tree =
            Parsing.parse source

        home =
            { package = "app", name = [ "M" ] }

        ( known, reports ) =
            ResolveTypes.declare home tree.declarations imported (Reports.empty "src/M.elm")

        ( annotations, last ) =
            tree.declarations |> List.foldl (annotated known) ( [], reports )

        types =
            Dict.values known.types |> List.map info

        constructors =
            Dict.toList known.constructors
                |> List.map (\( name, ( made, At place _ ) ) -> name ++ " = " ++ value made ++ " at " ++ range place)
    in
    [ types
    , constructors
    , List.reverse annotations
    , List.reverse last.errors |> List.map error
    , List.reverse last.mentions |> List.filterMap mentioned
    ]
        |> List.concat
        |> String.join "\n"


annotated : Declared -> Located Declaration -> ( List String, Reports ) -> ( List String, Reports )
annotated known (At _ declaration) ( lines, reports ) =
    case declaration of
        TypeAnnotation (At _ name) written ->
            let
                ( made, next ) =
                    ResolveTypes.annotation known written reports

                names =
                    Dict.toList made.names |> List.map (\( id, text ) -> String.fromInt id ++ "=" ++ text)
            in
            ( String.join " " ([ name, ":", scheme made.scheme ] ++ names ++ made.problems) :: lines, next )

        _ ->
            ( lines, reports )


{-| A few types that the module might import, one of them an alias for part of a record.
-}
imported : ResolveTypes.Imported
imported ((At place parts) as name) reports =
    let
        text =
            parts |> List.reverse |> List.head |> Maybe.withDefault ""

        core =
            { package = "elm/core@1.0.5", name = [ text ] }

        found count shape =
            let
                parameters =
                    List.range 0 (count - 1)
                        |> List.map (\id -> { id = id, constraint = Unconstrained, recordOnly = False })
            in
            ( Ok { name = { home = core, name = text }, parameters = parameters, shape = shape }
            , reports |> Reports.mention name (TypeKey { home = core, name = text })
            )
    in
    if List.member text [ "Int", "String", "Bool", "Float", "Char" ] then
        found 0 Intrinsic

    else if List.member text [ "List", "Maybe", "Set" ] then
        found 1 Opaque

    else if List.member text [ "Dict", "Result" ] then
        found 2 Opaque

    else if text == "Extended" then
        found 1 (Alias (Record (Dict.fromList [ ( "x", Unit ), ( "more", Variable 0 ) ]) (Just 0)))

    else
        reports
            |> report "R001" place "type in scope" ("unknown type '" ++ text ++ "'") []
            |> Tuple.mapFirst (List.singleton >> Err)


mentioned : Mention -> Maybe String
mentioned item =
    case item.meaning of
        Global (TypeKey name) ->
            Just ("mentions " ++ global name)

        _ ->
            Nothing


global : GlobalName -> String
global name =
    name.home.package ++ ":" ++ String.join "." name.home.name ++ "." ++ name.name


range : Range -> String
range (Range offset line column stop lastLine lastColumn) =
    [ offset, line, column, stop, lastLine, lastColumn ] |> List.map String.fromInt |> String.join ","


kind : Type -> String
kind shown =
    case shown of
        Variable id ->
            "v" ++ String.fromInt id

        Named name items ->
            "(" ++ String.join " " (global name :: List.map kind items) ++ ")"

        Function argument result ->
            "(" ++ kind argument ++ " -> " ++ kind result ++ ")"

        Unit ->
            "()"

        Tuple items ->
            "(" ++ String.join ", " (List.map kind items) ++ ")"

        Record fields tail ->
            let
                rest =
                    tail |> Maybe.map (\id -> "v" ++ String.fromInt id) |> Maybe.withDefault "none"

                field ( name, item ) =
                    " " ++ name ++ ":" ++ kind item
            in
            "{" ++ rest ++ String.concat (Dict.toList fields |> List.map field) ++ "}"

        Poison ids ->
            "?" ++ String.join "," ids


variable : VariableInfo -> String
variable shown =
    let
        constraint =
            case shown.constraint of
                Unconstrained ->
                    "Any"

                Number ->
                    "Number"

                Comparable ->
                    "Comparable"

                Appendable ->
                    "Appendable"

                CompAppend ->
                    "CompAppend"
    in
    String.fromInt shown.id
        ++ constraint
        ++ (if shown.recordOnly then
                "+"

            else
                ""
           )


scheme : Scheme -> String
scheme shown =
    "[" ++ String.join " " (List.map variable shown.variables) ++ "] " ++ kind shown.body


info : TypeInfo -> String
info shown =
    let
        constructor made =
            String.fromInt made.index
                ++ global made.name
                ++ " "
                ++ String.join " " (List.map kind made.arguments)
                ++ " "
                ++ scheme made.scheme

        shape =
            case shown.shape of
                Union cases ->
                    "union " ++ String.join " | " (List.map constructor cases)

                Alias body ->
                    "alias " ++ kind body

                Opaque ->
                    "opaque"

                Intrinsic ->
                    "intrinsic"
    in
    global shown.name ++ " [" ++ String.join " " (List.map variable shown.parameters) ++ "] " ++ shape


value : ValueInfo -> String
value shown =
    let
        sort =
            case shown.kind of
                Definition ->
                    "definition"

                Constructor name index ->
                    "constructor " ++ String.fromInt index ++ " of " ++ global name

                RecordConstructor fields ->
                    "record " ++ String.join " " fields

                External view ->
                    "external " ++ view
    in
    global shown.name ++ " " ++ scheme shown.scheme ++ " " ++ sort


error : Reports.Diagnostic -> String
error shown =
    let
        related item =
            " / " ++ item.path ++ " " ++ range item.range ++ " " ++ item.message
    in
    String.join "|" [ shown.id, shown.code, shown.path, range shown.range, shown.expected, shown.found, shown.hint ]
        ++ String.concat (List.map related shown.related)
