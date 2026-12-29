module Lookup exposing (Answer(..), importedType, outside, valueAdvice)

{-| What a name from outside the module means.
-}

import Checked exposing (..)
import Context exposing (Context, damaged)
import Dict
import Imports exposing (Imported, moduleKey, reportUnexposed)
import Reports exposing (Reports, report)
import Scope exposing (Candidate(..), Scope)
import Suggestions
import Syntax exposing (Located(..), QualifiedName, Range)


{-| `Missing` is a name without a module before it that nothing brings in.
-}
type Answer a
    = Found a
    | Doubtful (List String)
    | Missing


dotted : List String -> String
dotted parts =
    String.join "." parts


importedType : Context -> Imported -> QualifiedName -> Reports -> ( Result (List String) TypeInfo, Reports )
importedType context imported ((At range parts) as name) reports =
    let
        asked text =
            ( damaged (\damage -> List.member text damage.types) context
            , Scope.unqualified text imported.types
            , Dict.get text context.primitives
            )

        look () =
            case reports |> outside context imported "type" TypeKey imported.types name of
                ( Found info, next ) ->
                    ( Ok info, next )

                ( Doubtful ids, next ) ->
                    ( Err ids, next )

                ( Missing, next ) ->
                    next
                        |> report "R001" range "type in scope" ("unknown type '" ++ dotted parts ++ "'") []
                        |> Tuple.mapBoth (\id -> Err [ id ]) (typeAdvice context imported (dotted parts))
    in
    case parts of
        [ text ] ->
            case asked text of
                ( first :: rest, _, _ ) ->
                    ( Err (first :: rest), reports )

                ( [], [], Just info ) ->
                    ( Ok info, reports |> Reports.mention name (TypeKey info.name) )

                _ ->
                    look ()

        _ ->
            look ()


{-| The words before the dot with which the imports here reach a name. What can be reached in two ways, as through an
alias, is named once, in the shorter way.
-}
reaching : (Interface -> Maybe GlobalName) -> Context -> Imported -> List String
reaching nameIn context imported =
    let
        found id =
            case Dict.get (moduleKey id) context.dependencies of
                Just (Ready interface) ->
                    nameIn interface

                _ ->
                    Nothing

        shorter qualifier id chosen =
            case found id of
                Just { home, name } ->
                    chosen |> Dict.update ( moduleKey home, name ) (shortest qualifier >> Just)

                Nothing ->
                    chosen

        shortest qualifier before =
            case before of
                Just other ->
                    if String.length other <= String.length qualifier then
                        other

                    else
                        qualifier

                Nothing ->
                    qualifier
    in
    imported.qualifiers |> Dict.foldl shorter Dict.empty |> Dict.values


advised : Maybe String -> Reports -> Reports
advised advice reports =
    advice |> Maybe.map (\text -> Reports.advise text reports) |> Maybe.withDefault reports


{-| Many modules are named after their type. So one that isn't imported is found by that, and of several that are, it is
the one that is meant: `Task` rather than `Platform`.
-}
typeAdvice : Context -> Imported -> String -> Reports -> Reports
typeAdvice context imported name =
    let
        qualifiers =
            reaching (\interface -> Dict.get name interface.types |> Maybe.map .name) context imported

        isNew home =
            home /= context.home.name && not (Dict.member (dotted home) imported.qualifiers)

        homes =
            Dict.keys context.visible
                |> List.filter (\home -> (List.reverse home |> List.head) == Just name && isNew home)
                |> List.map dotted
    in
    if List.member name qualifiers then
        Suggestions.forName False name [ name ] homes |> advised

    else
        Suggestions.forName False name qualifiers homes |> advised


valueAdvice : Context -> Imported -> String -> Reports -> Reports
valueAdvice context imported name =
    let
        qualifiers =
            reaching (\interface -> Dict.get name interface.values |> Maybe.map .name) context imported
    in
    Suggestions.forName (startsUpper name) name qualifiers [] |> advised


startsUpper : String -> Bool
startsUpper name =
    name |> String.uncons |> Maybe.map (Tuple.first >> Char.isUpper) |> Maybe.withDefault False


outside :
    Context
    -> Imported
    -> String
    -> (GlobalName -> OriginKey)
    -> Scope { info | name : GlobalName }
    -> QualifiedName
    -> Reports
    -> ( Answer { info | name : GlobalName }, Reports )
outside context imported kind key scope ((At range parts) as name) reports =
    case parts of
        [ text ] ->
            let
                candidates =
                    Scope.unqualified text scope
            in
            case reports |> mentionOnly key name candidates |> choose kind range text candidates of
                ( Missing, next ) ->
                    ( unqualifiedDoubts context imported text, next )

                answer ->
                    answer

        _ ->
            outsideQualified context imported kind key scope name reports


outsideQualified :
    Context
    -> Imported
    -> String
    -> (GlobalName -> OriginKey)
    -> Scope { info | name : GlobalName }
    -> QualifiedName
    -> Reports
    -> ( Answer { info | name : GlobalName }, Reports )
outsideQualified context imported kind key scope ((At range parts) as name) reports =
    case List.reverse parts of
        text :: before ->
            let
                written =
                    dotted parts

                qualifier =
                    dotted (List.reverse before)

                candidates =
                    Scope.qualified qualifier text scope
            in
            case reports |> mentionOnly key name candidates |> choose kind range written candidates of
                ( Missing, next ) ->
                    next |> missingFrom context imported qualifier kind range written

                answer ->
                    answer

        [] ->
            ( Missing, reports )


{-| A type that could not be read may have had a case of this name, but no function.
-}
unqualifiedDoubts : Context -> Imported -> String -> Answer info
unqualifiedDoubts context imported name =
    let
        isCase =
            startsUpper name

        doubts =
            damaged (\damage -> damage.unknownBindings || damage.imports || (isCase && damage.unknownCases)) context
                ++ (imported.uncertain |> Dict.get "" |> Maybe.withDefault [])
    in
    if List.isEmpty doubts then
        Missing

    else
        Doubtful (distinct doubts)


missingFrom : Context -> Imported -> String -> String -> Range -> String -> Reports -> ( Answer info, Reports )
missingFrom context imported qualifier kind range written reports =
    let
        damagedImports =
            damaged .imports context

        doubtful ( id, next ) =
            ( Doubtful [ id ], next )
    in
    case ( Dict.get qualifier imported.uncertain, damagedImports, Dict.get qualifier imported.qualifiers ) of
        ( Just ids, _, _ ) ->
            ( Doubtful ids, reports )

        ( Nothing, _ :: _, _ ) ->
            ( Doubtful damagedImports, reports )

        ( Nothing, [], Nothing ) ->
            reports
                |> report "R001" range "module qualifier in scope" ("unknown qualifier '" ++ qualifier ++ "'") []
                |> Tuple.mapSecond
                    (Reports.advise
                        (Suggestions.forQualifier (String.split "." qualifier) (Dict.keys context.visible))
                    )
                |> doubtful

        ( Nothing, [], Just home ) ->
            reports |> reportUnexposed context home range kind written |> doubtful


{-| The name is known even when what it stands for has errors.
-}
mentionOnly : (GlobalName -> OriginKey) -> QualifiedName -> List (Candidate info) -> Reports -> Reports
mentionOnly key name candidates reports =
    case candidates of
        [ only ] ->
            reports |> Reports.mention name (key (Scope.nameOf only))

        _ ->
            reports


choose : String -> Range -> String -> List (Candidate info) -> Reports -> ( Answer info, Reports )
choose kind range written candidates reports =
    let
        errorsOf candidate =
            case candidate of
                Known _ _ ->
                    []

                Unusable _ ids ->
                    ids

        fullName candidate =
            let
                { home, name } =
                    Scope.nameOf candidate
            in
            dotted home.name ++ "." ++ name
    in
    case candidates of
        [] ->
            ( Missing, reports )

        [ Known _ info ] ->
            ( Found info, reports )

        several ->
            case several |> List.concatMap errorsOf of
                [] ->
                    let
                        names =
                            several |> List.map fullName |> List.sort |> String.join ", "
                    in
                    reports
                        |> report "R003"
                            range
                            ("one " ++ kind ++ " in scope")
                            (String.concat [ "ambiguous ", kind, " '", written, "': ", names ])
                            []
                        |> Tuple.mapFirst (\id -> Doubtful [ id ])

                ids ->
                    ( Doubtful (distinct ids), reports )
