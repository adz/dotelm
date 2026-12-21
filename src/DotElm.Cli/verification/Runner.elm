module DotElmRunnerBridge exposing (entry, root)

import Json.Encode as Encode
import Random
import Test exposing (Test)
import Test.Internal as Internal
import Test.Runner as Runner
import Test.Runner.Failure as Failure exposing (Reason(..))


type alias Leaf =
    { test : Test
    , labels : List String
    , given : List String
    , skipped : Bool
    , fuzz : Bool
    }


root : Test
root =
    Debug.todo "The tooling replaces this typed placeholder before emission."


{-| Each label comes with whether the suite gave it. The package's runner does not know the names made up here.
-}
leaves : Bool -> List ( String, Bool ) -> Test -> List Leaf
leaves skipped labels value =
    case value of
        Internal.UnitTest _ ->
            [ leafOf value labels skipped False ]

        Internal.FuzzTest _ ->
            [ leafOf value labels skipped True ]

        Internal.Labeled label child ->
            leaves skipped (( label, True ) :: labels) child

        Internal.Skipped child ->
            leaves True labels child

        Internal.Only child ->
            leaves skipped labels child

        Internal.Batch children ->
            List.concat (List.indexedMap (\index child -> leaves skipped (named index child labels) child) children)


{-| `todo` makes a test without a label. Its place in the group names it, so that two of them stay apart.
-}
named : Int -> Test -> List ( String, Bool ) -> List ( String, Bool )
named index child labels =
    case child of
        Internal.UnitTest _ ->
            ( "unnamed " ++ String.fromInt (index + 1), False ) :: labels

        Internal.FuzzTest _ ->
            ( "unnamed " ++ String.fromInt (index + 1), False ) :: labels

        Internal.Skipped inner ->
            named index inner labels

        Internal.Only inner ->
            named index inner labels

        _ ->
            labels


leafOf : Test -> List ( String, Bool ) -> Bool -> Bool -> Leaf
leafOf value labels skipped fuzz =
    let
        ordered =
            List.reverse labels
    in
    Leaf value (List.map Tuple.first ordered) (List.map Tuple.first (List.filter Tuple.second ordered)) skipped fuzz


runners : Int -> Int -> Test -> ( String, List Runner.Runner )
runners count seed value =
    case Runner.fromTest count (Random.initialSeed seed) value of
        Runner.Plain found ->
            ( "plain", found )

        Runner.Only found ->
            ( "only", found )

        Runner.Skipping found ->
            ( "skipping", found )

        Runner.Invalid message ->
            ( "invalid: " ++ message, [] )


discover : Encode.Value
discover =
    let
        ( mode, selected ) =
            runners 1 0 root

        metadata index leaf =
            Encode.object
                [ ( "index", Encode.int index )
                , ( "labels", Encode.list Encode.string leaf.labels )
                , ( "skipped", Encode.bool leaf.skipped )
                , ( "fuzz", Encode.bool leaf.fuzz )
                , ( "selected", Encode.bool (List.any (\runner -> List.reverse runner.labels == leaf.given) selected) )
                ]
    in
    Encode.object
        [ ( "mode", Encode.string mode )
        , ( "leaves", Encode.list identity (List.indexedMap metadata (leaves False [] root)) )
        ]


failureJson failure =
    Encode.object
        [ ( "message", Encode.string (Failure.format failure.description failure.reason) )
        , ( "arguments", Maybe.withDefault Encode.null (Maybe.map Encode.string failure.given) )
        , ( "invalid"
          , Encode.bool
                (case failure.reason of
                    Invalid _ ->
                        True

                    _ ->
                        False
                )
          )
        ]


execute : Leaf -> Int -> Int -> Encode.Value
execute leaf seed count =
    let
        ( _, selected ) =
            runners count seed leaf.test

        expectations =
            List.concatMap (\runner -> runner.run ()) selected

        failures =
            List.filterMap Runner.getFailureReason expectations

        code =
            if List.isEmpty expectations then
                "V011"

            else if List.any Runner.isTodo expectations then
                "V005"

            else if not (List.isEmpty failures) then
                "V002"

            else if leaf.fuzz then
                "Q004"

            else
                "V001"
    in
    Encode.object
        [ ( "code", Encode.string code )
        , ( "failures", Encode.list failureJson failures )
        ]


dispatch : List Int -> Encode.Value
dispatch words =
    case words of
        [ 0 ] ->
            discover

        [ 1, index, seed, count, _ ] ->
            case List.head (List.drop index (leaves False [] root)) of
                Just leaf ->
                    execute leaf seed count

                Nothing ->
                    Encode.object [ ( "code", Encode.string "V011" ), ( "failures", Encode.list identity [] ) ]

        _ ->
            Encode.object [ ( "code", Encode.string "V011" ), ( "failures", Encode.list identity [] ) ]


entry =
    let
        call words =
            Encode.encode 0 (dispatch words)
    in
    call
