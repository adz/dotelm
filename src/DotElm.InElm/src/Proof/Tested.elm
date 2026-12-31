module Proof.Tested exposing (holds)

{-| Whether a condition only asks for what the code itself has tested on the way there. In

    if String.trim name == name then
        Just { name = name }

nobody has to know what `String.trim` does: the rule of the type is the very test. A derived reader is always such code.

The same calculation gives the same value, so this needs no solver. It says nothing about faults: a test that faults
never comes to its branch.

-}

import Checked exposing (GlobalName, typeName)
import Core
    exposing
        ( Binding(..)
        , Branch(..)
        , Constant(..)
        , Expr(..)
        , Form(..)
        , Group(..)
        , Place(..)
        , Step(..)
        , Tree(..)
        )
import Dict exposing (Dict)
import Proof.Lemmas as Lemmas
import Proof.Model exposing (Context)
import Proof.RulePlaces as RulePlaces
import Set exposing (Set)


holds : Context -> Expr -> Bool
holds context condition =
    let
        bodyOf name =
            Dict.get (typeName name) context.definitions |> Maybe.map .body |> Maybe.andThen (written name)

        written name body =
            if String.startsWith "$rule/" name.name || String.startsWith "$requires/" name.name || isSmallTest body then
                Just body

            else
                Nothing
    in
    follows context [] (plain { bodies = bodyOf, inside = 4, locals = Dict.empty, depth = 0 } condition)


{-| A small function that gives a Bool can be the test that the code makes, by a name of its own.
-}
isSmallTest : Expr -> Bool
isSmallTest ((Expr _ _ form) as body) =
    case form of
        Lambda _ ((Expr kind _ _) as result) ->
            Lemmas.isBoolType kind && isSmall body

        _ ->
            False


{-| `known` has what is true here.
-}
follows : Context -> List Expr -> Expr -> Bool
follows context known condition =
    (List.member condition known && isSure context condition) || followsInParts context known condition


followsInParts : Context -> List Expr -> Expr -> Bool
followsInParts context known (Expr _ _ form) =
    case form of
        Constant (Bool True) ->
            True

        If test yes no ->
            if isTruth False no then
                follows context known test && follows context (whenTrue test ++ known) yes

            else
                follows context (whenTrue test ++ known) yes && follows context (whenFalse test ++ known) no

        Match _ _ branches ->
            List.all
                (\(Branch parameters body) -> follows context (without (List.map .local parameters) known) body)
                branches

        Let (Group _ bindings) body ->
            follows context (without (List.map (\(Binding local _ _ _) -> local) bindings) known) body

        _ ->
            False


{-| A condition can be written out twice, with other values for the same names. What was known of the first is not known
of the second.
-}
without : List Int -> List Expr -> List Expr
without locals =
    let
        mentions (Expr _ _ form) =
            case form of
                Local local _ ->
                    List.member local locals

                _ ->
                    List.any mentions (Core.children form)
    in
    List.filter (not << mentions)


whenTrue : Expr -> List Expr
whenTrue ((Expr _ _ form) as test) =
    case form of
        If first second third ->
            if isTruth False third then
                whenTrue first ++ whenTrue second

            else if isTruth False second then
                whenFalse first ++ whenTrue third

            else
                []

        _ ->
            [ test ]


whenFalse : Expr -> List Expr
whenFalse (Expr _ _ form) =
    case form of
        If first second third ->
            if isTruth True second then
                whenFalse first ++ whenFalse third

            else if isTruth True third then
                whenTrue first ++ whenFalse second

            else
                []

        _ ->
            []


isTruth : Bool -> Expr -> Bool
isTruth wanted (Expr _ _ form) =
    form == Constant (Bool wanted)


{-| Only code of ours, and Elm made of it, surely gives the same value each time.
-}
isSure : Context -> Expr -> Bool
isSure context condition =
    let
        go seen left =
            case left of
                [] ->
                    True

                (Expr _ _ form) :: others ->
                    case form of
                        External view _ ->
                            Set.member view context.reviewed && go seen others

                        Global name _ ->
                            let
                                key =
                                    typeName name
                            in
                            if Set.member key seen then
                                go seen others

                            else
                                case Dict.get key context.definitions of
                                    Just { body } ->
                                        go (Set.insert key seen) (body :: others)

                                    Nothing ->
                                        False

                        _ ->
                            go seen (Core.children form ++ others)
    in
    go Set.empty [ condition ]



-- THE SAME TEXT FOR THE SAME CALCULATION


{-| `bodies` has the conditions that are written out, `inside` how often that is done within another one, `locals` what
stands for a name, and `depth` how many names are around: a name made inside gets its number from that, so that two
functions that differ only in names are the same.
-}
type alias Around =
    { bodies : GlobalName -> Maybe Expr, inside : Int, locals : Dict Int Expr, depth : Int }


{-| A larger value keeps its name, because writing each out can take forever.
-}
largest : Int
largest =
    60


plain : Around -> Expr -> Expr
plain around ((Expr _ _ form) as value) =
    let
        inside =
            plain around
    in
    case form of
        Local local _ ->
            Dict.get local around.locals |> Maybe.withDefault (made (Local local []))

        Lambda parameters body ->
            let
                ( within, renamed ) =
                    named parameters around
            in
            made (Lambda renamed (plain within body))

        Apply function items ->
            called around function items

        If test yes no ->
            chosen (inside test) (inside yes) (inside no)

        Part target step ->
            part (inside target) step

        Let (Group False bindings) body ->
            let
                bind (Binding local name variables bound) ( kept, now ) =
                    let
                        meaning =
                            plain around bound
                    in
                    if List.isEmpty variables && isSmall meaning then
                        ( kept, { now | locals = Dict.insert local meaning now.locals } )

                    else
                        ( Binding local name variables meaning :: kept, now )

                ( left, with ) =
                    List.foldl bind ( [], around ) bindings
            in
            if List.isEmpty left then
                plain with body

            else
                made (Let (Group False (List.reverse left)) (plain with body))

        Match subject tree branches ->
            let
                value_ =
                    inside subject

                branch index (Branch parameters body) =
                    let
                        meanings =
                            List.map2 (\{ local } place -> ( local, atPlace value_ place ))
                                parameters
                                (RulePlaces.placesOf index tree)
                                |> Dict.fromList
                    in
                    if isSmall value_ && Dict.size meanings == List.length parameters then
                        Branch [] (plain { around | locals = Dict.union meanings around.locals } body)

                    else
                        Branch (List.map (\parameter -> { parameter | name = "" }) parameters) (inside body)
            in
            case ( tree, List.indexedMap branch branches ) of
                ( Leaf 0 _, [ Branch [] body ] ) ->
                    body

                ( _, all ) ->
                    made (Match value_ tree all)

        _ ->
            made (Core.mapChildren inside form)


{-| Nothing tells two of the same calculation apart: neither where it stands nor its type, which follows from the rest.
-}
made : Form -> Expr
made =
    Expr Checked.Unit 0


named : List Core.Parameter -> Around -> ( Around, List Core.Parameter )
named parameters around =
    let
        rename index parameter =
            { parameter | local = -(around.depth + index + 1), name = "" }

        renamed =
            List.indexedMap rename parameters

        meanings =
            List.map2 (\before now -> ( before.local, made (Local now.local []) )) parameters renamed |> Dict.fromList
    in
    ( { around | locals = Dict.union meanings around.locals, depth = around.depth + List.length parameters }, renamed )


{-| A function that is written in place, and a condition of the prover's own, are written out with what they are given.
What they are given is finished: its names are of what is around it, so none is caught by a name inside.
-}
called : Around -> Expr -> List Expr -> Expr
called around ((Expr _ _ head) as function) items =
    let
        given =
            List.map (plain around) items

        writtenOut name =
            case ( around.inside > 0, around.bodies name ) of
                ( True, Just (Expr _ _ (Lambda parameters body)) ) ->
                    openedWith { around | inside = around.inside - 1, locals = Dict.empty } parameters body

                _ ->
                    made (Apply (plain around function) given)

        openedWith within parameters body =
            if List.length parameters == List.length given && List.all isSmall given then
                let
                    meanings =
                        List.map2 (\{ local } item -> ( local, item )) parameters given |> Dict.fromList
                in
                plain { within | locals = Dict.union meanings within.locals } body

            else
                made (Apply (plain around function) given)
    in
    case ( head, given ) of
        ( Lambda parameters body, _ ) ->
            openedWith around parameters body

        ( Global { home, name } _, [ item ] ) ->
            if name == "not" && home.name == [ "Basics" ] then
                chosen item (truth False) (truth True)

            else
                writtenOut { home = home, name = name }

        ( Global name _, _ ) ->
            writtenOut name

        _ ->
            made (Apply (plain around function) given)


truth : Bool -> Expr
truth value =
    made (Constant (Bool value))


{-| Two times `not` is nothing, and a test of what is known chooses.
-}
chosen : Expr -> Expr -> Expr -> Expr
chosen ((Expr _ _ form) as test) yes no =
    if isTruth True test then
        yes

    else if isTruth False test then
        no

    else if isTruth True yes && isTruth False no then
        test

    else
        case form of
            If inner first second ->
                if isTruth False first && isTruth True second then
                    chosen inner no yes

                else
                    made (If test yes no)

            _ ->
                made (If test yes no)


part : Expr -> Step -> Expr
part ((Expr _ _ form) as target) step =
    let
        otherwise =
            made (Part target step)

        fieldOf label fields =
            fields |> List.filter (\( name, _ ) -> name == label) |> List.head |> Maybe.map Tuple.second
    in
    case ( form, step ) of
        ( Record fields, Label label ) ->
            fieldOf label fields |> Maybe.withDefault otherwise

        ( Update before fields, Label label ) ->
            fieldOf label fields |> Maybe.withDefault (part before step)

        ( Tuple items, Item index ) ->
            items |> List.drop index |> List.head |> Maybe.withDefault otherwise

        ( Apply (Expr _ _ (Constructor found _)) items, Argument wanted index ) ->
            if found == wanted then
                items |> List.drop index |> List.head |> Maybe.withDefault otherwise

            else
                otherwise

        _ ->
            otherwise


atPlace : Expr -> Place -> Expr
atPlace subject place =
    case place of
        SubjectPlace ->
            subject

        PartPlace inner step _ ->
            part (atPlace subject inner) step


isSmall : Expr -> Bool
isSmall value =
    sizeWithin largest [ value ] > 0


{-| What is left of the size after all these.
-}
sizeWithin : Int -> List Expr -> Int
sizeWithin left values =
    case values of
        [] ->
            left

        (Expr _ _ form) :: others ->
            if left <= 0 then
                0

            else
                sizeWithin (left - 1) (Core.children form ++ others)
