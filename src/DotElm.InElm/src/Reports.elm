module Reports exposing
    ( Diagnostic
    , Related
    , Reports
    , advise
    , arrange
    , arranged
    , declares
    , duplicate
    , empty
    , firstBinding
    , from
    , homeMention
    , mention
    , nowhere
    , offsetOf
    , relate
    , report
    )

{-| Gathers what is wrong in one file and what its names mean.
-}

import Checked exposing (GlobalName, Meaning(..), Mention, ModuleId, OriginKey(..))
import Codes
import Dict exposing (Dict)
import Set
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


{-| What a step hands on that gathers mentions.
-}
type alias Mentioning found =
    { found | mentions : List Mention }


{-| Goes on from the errors that an earlier stage found, which are given in order.
-}
from : String -> List Diagnostic -> Reports
from path inherited =
    let
        next error counts =
            if error.path == path then
                Dict.update ( error.code, offsetOf error.range ) (Maybe.withDefault 0 >> (+) 1 >> Just) counts

            else
                counts
    in
    { path = path
    , errors = List.reverse inherited
    , counts = List.foldl next Dict.empty inherited
    , mentions = []
    }


{-| The start of a file, for what has no place of its own.
-}
nowhere : Range
nowhere =
    Range 0 1 1 0 1 1


offsetOf : Range -> Int
offsetOf (Range offset _ _ _ _ _) =
    offset


{-| Gives the last error another hint.
-}
advise : String -> Reports -> Reports
advise hint reports =
    case reports.errors of
        last :: earlier ->
            { reports | errors = { last | hint = hint } :: earlier }

        [] ->
            reports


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


{-| Adds related places to those of the last `count` errors that cover exactly this range.
-}
relate : Int -> Range -> List Related -> Reports -> Reports
relate count range related reports =
    let
        change error =
            if error.range == range then
                { error | related = error.related ++ related }

            else
                error
    in
    { reports
        | errors = List.map change (List.take count reports.errors) ++ List.drop count reports.errors
    }


firstBinding : String -> Name -> Related
firstBinding path (At range name) =
    { path = path, range = range, message = "First binding of '" ++ name ++ "'.", origin = Nothing }


{-| Reports a name that was bound before, by `first`.
-}
duplicate : String -> Name -> Name -> Reports -> ( String, Reports )
duplicate expected (At range name) first reports =
    reports |> report "R004" range expected ("duplicate '" ++ name ++ "'") [ firstBinding reports.path first ]


declares : Name -> Meaning -> Mentioning found -> Mentioning found
declares (At range _) meaning reports =
    { reports | mentions = { range = range, meaning = meaning, declares = True, isField = False } :: reports.mentions }


homeMention : Range -> ModuleId -> Mentioning found -> Mentioning found
homeMention range home reports =
    { reports
        | mentions = { range = range, meaning = Home home, declares = False, isField = False } :: reports.mentions
    }


{-| Records what a name stands for, and the module written before it.
-}
mention : QualifiedName -> OriginKey -> Mentioning found -> Mentioning found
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


{-| The errors by path, place and code. Those at one place with one code stay in the order they were found.
-}
arranged : Reports -> List Diagnostic
arranged reports =
    reports.errors |> List.reverse |> arrange


{-| Every error once, in the order of the source.
-}
arrange : List Diagnostic -> List Diagnostic
arrange errors =
    let
        step error ( seen, made ) =
            let
                same =
                    -- What is wrong in a name beside several rules is found once for each.
                    [ error.path, String.fromInt (offsetOf error.range), error.code, error.expected, error.found ]
                        |> String.join "\n"
            in
            if Set.member error.id seen || Set.member same seen then
                ( seen, made )

            else
                ( seen |> Set.insert error.id |> Set.insert same, error :: made )
    in
    errors
        |> List.foldl step ( Set.empty, [] )
        |> Tuple.second
        |> List.reverse
        |> List.sortBy (\error -> ( error.path, offsetOf error.range, error.code ))
