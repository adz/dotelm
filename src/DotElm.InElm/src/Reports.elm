module Reports exposing (Diagnostic, Related, Reports, declares, duplicate, empty, firstBinding, mention, report)

{-| Gathers what is wrong in one file and what its names mean.
-}

import Checked exposing (GlobalName, Meaning(..), Mention, OriginKey(..))
import Codes
import Dict exposing (Dict)
import Syntax exposing (Located(..), Name, QualifiedName, Range(..))


type alias Related =
    { path : String, range : Range, message : String, origin : Maybe OriginKey }


type alias Diagnostic =
    { id : String
    , code : String
    , path : String
    , range : Range
    , expected : String
    , found : String
    , hint : String
    , related : List Related
    }


{-| Errors and mentions have the last first. `counts` numbers errors that share a code and a place.
-}
type alias Reports =
    { path : String, errors : List Diagnostic, counts : Dict ( String, Int ) Int, mentions : List Mention }


empty : String -> Reports
empty path =
    { path = path, errors = [], counts = Dict.empty, mentions = [] }


{-| Records an error by its code, place, what was expected, what was found and related places, and gives its ID.
-}
report : String -> Range -> String -> String -> List Related -> Reports -> ( String, Reports )
report code ((Range offset _ _ _ _ _) as range) expected found related reports =
    let
        index =
            reports.counts |> Dict.get ( code, offset ) |> Maybe.withDefault 0

        id =
            String.join ":" [ reports.path, String.fromInt offset, code, String.fromInt index ]
    in
    ( id
    , { reports
        | counts = Dict.insert ( code, offset ) (index + 1) reports.counts
        , errors =
            { id = id
            , code = code
            , path = reports.path
            , range = range
            , expected = expected
            , found = found
            , hint = Codes.hint code
            , related = related
            }
                :: reports.errors
      }
    )


firstBinding : String -> Name -> Related
firstBinding path (At range name) =
    { path = path, range = range, message = "First binding of '" ++ name ++ "'.", origin = Nothing }


{-| Reports a name that was bound before, by `first`.
-}
duplicate : String -> Name -> Name -> Reports -> ( String, Reports )
duplicate expected (At range name) first reports =
    reports |> report "R004" range expected ("duplicate '" ++ name ++ "'") [ firstBinding reports.path first ]


declares : Name -> Meaning -> Reports -> Reports
declares (At range _) meaning reports =
    { reports | mentions = { range = range, meaning = meaning, declares = True, isField = False } :: reports.mentions }


{-| Records what a name stands for, and the module written before it.
-}
mention : QualifiedName -> OriginKey -> Reports -> Reports
mention (At ((Range offset line column stop lastLine lastColumn) as range) parts) key reports =
    let
        add place meaning now =
            { now | mentions = { range = place, meaning = meaning, declares = False, isField = False } :: now.mentions }
    in
    case List.reverse parts of
        text :: _ :: _ ->
            -- A name is never broken over two lines.
            let
                start =
                    stop - String.length text

                startColumn =
                    lastColumn - String.foldl (\_ count -> count + 1) 0 text
            in
            reports
                |> add (Range start lastLine startColumn stop lastLine lastColumn) (Global key)
                |> add (Range offset line column (start - 1) lastLine (startColumn - 1)) (Home (nameOf key).home)

        _ ->
            reports |> add range (Global key)


nameOf : OriginKey -> GlobalName
nameOf key =
    case key of
        ValueKey name ->
            name

        TypeKey name ->
            name

        OperatorKey name ->
            name
