module Lookup exposing (Answer(..), importedType, outside)

{-| What a name from outside the module means.
-}

import Checked exposing (..)
import Context exposing (Context, damaged)
import Dict
import Imports exposing (Imported, reportUnexposed)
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
                        |> Tuple.mapFirst (\id -> Err [ id ])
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


outside :
    Context
    -> Imported
    -> String
    -> (GlobalName -> OriginKey)
    -> Scope info
    -> QualifiedName
    -> Reports
    -> ( Answer info, Reports )
outside context imported kind key scope ((At range parts) as name) reports =
    case parts of
        [ text ] ->
            let
                candidates =
                    Scope.unqualified text scope
            in
            case reports |> mentionOnly key name candidates |> choose kind range text candidates of
                ( Missing, next ) ->
                    ( unqualifiedDoubts context imported, next )

                answer ->
                    answer

        _ ->
            outsideQualified context imported kind key scope name reports


outsideQualified :
    Context
    -> Imported
    -> String
    -> (GlobalName -> OriginKey)
    -> Scope info
    -> QualifiedName
    -> Reports
    -> ( Answer info, Reports )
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


unqualifiedDoubts : Context -> Imported -> Answer info
unqualifiedDoubts context imported =
    let
        doubts =
            damaged (\damage -> damage.unknownBindings || damage.imports) context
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
