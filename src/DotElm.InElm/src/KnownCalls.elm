module KnownCalls exposing (worthKnowing)

{-| Finds the parameters for which it pays to write a method once more for each function that it is given. A loop over a
list then calls that function by its name, and the C compiler can make one piece of both.
-}

import Dict exposing (Dict)
import Flat exposing (Code(..), Method, Op(..))
import NativeLibrary
import Set exposing (Set)


{-| `called` has the locals that are called as functions, and `changed` the parameters that a loop gives another value.
`passed` has the locals that go to a parameter of another method.
-}
type alias Uses =
    { called : Set Int
    , changed : Set Int
    , passed : List ( Int, ( Int, Int ) )
    }


{-| The parameters that are called, or passed on to where they are, by the numbers of the methods.
-}
worthKnowing : Dict Int Method -> Dict Int (Set Int)
worthKnowing methods =
    let
        uses =
            methods |> Dict.map (\_ method -> Flat.fold (look methods method) method.body (Uses Set.empty Set.empty []))

        start =
            uses |> Dict.map (\_ found -> Set.diff found.called found.changed) |> Dict.filter (\_ -> Set.isEmpty >> not)
    in
    spread uses start


spread : Dict Int Uses -> Dict Int (Set Int) -> Dict Int (Set Int)
spread uses known =
    let
        isKnown ( _, ( id, parameter ) ) =
            Dict.get id known |> Maybe.map (Set.member parameter) |> Maybe.withDefault False

        more id found before =
            let
                all =
                    found.passed
                        |> List.filter isKnown
                        |> List.map Tuple.first
                        |> Set.fromList
                        |> (\passed -> Set.diff passed found.changed)
                        |> Set.union (Dict.get id known |> Maybe.withDefault Set.empty)
            in
            if Set.isEmpty all then
                before

            else
                Dict.insert id all before

        next =
            Dict.foldl more Dict.empty uses
    in
    if next == known then
        known

    else
        spread uses next


look : Dict Int Method -> Method -> Code -> Uses -> Uses
look methods method (Code _ _ op) found =
    case op of
        Apply (Code _ _ (Local local)) _ ->
            { found | called = Set.insert local found.called }

        External view _ ((Code _ _ (Local local)) :: _) ->
            if NativeLibrary.withFunction view == Nothing then
                found

            else
                { found | called = Set.insert local found.called }

        Call id _ items ->
            case Dict.get id methods of
                Just other ->
                    let
                        given =
                            List.map2 (\parameter item -> passedTo id parameter.local item) other.parameters items

                        held =
                            other.captures |> List.map (\capture -> Just ( capture.local, ( id, capture.local ) ))
                    in
                    { found | passed = List.filterMap identity (given ++ held) ++ found.passed }

                Nothing ->
                    found

        Again items ->
            let
                changed =
                    List.map2 Tuple.pair method.parameters items
                        |> List.filter (\( parameter, Code _ _ item ) -> item /= Local parameter.local)
                        |> List.map (\( parameter, _ ) -> parameter.local)
            in
            { found | changed = Set.union (Set.fromList changed) found.changed }

        _ ->
            found


passedTo : Int -> Int -> Code -> Maybe ( Int, ( Int, Int ) )
passedTo id parameter (Code _ _ op) =
    case op of
        Local local ->
            Just ( local, ( id, parameter ) )

        _ ->
            Nothing
