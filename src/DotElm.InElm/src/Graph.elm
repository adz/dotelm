module Graph exposing (components, shortestCycle)

{-| Dependency order over nodes numbered from zero. What each node depends on is given in the order of the nodes.
-}

import Array exposing (Array)
import Dict exposing (Dict)
import Set exposing (Set)


{-| `work` holds the nodes that were entered, each with what is left of its dependencies. `path` holds the nodes that
are in no group yet, the last entered first. A node's `low` is the earliest node on the path that it is known to reach.
-}
type alias Search =
    { index : Dict Int Int
    , low : Dict Int Int
    , path : List Int
    , onPath : Set Int
    , work : List ( Int, List Int )
    , found : List (List Int)
    }


{-| Groups of nodes that depend on one another, each after every group it depends on. Nodes in a group are in number
order.
-}
components : List (List Int) -> List (List Int)
components dependencies =
    let
        graph =
            Array.fromList dependencies

        nothing =
            { index = Dict.empty, low = Dict.empty, path = [], onPath = Set.empty, work = [], found = [] }
    in
    List.range 0 (Array.length graph - 1)
        |> List.foldl (\root search -> search |> enter graph root |> walk graph) nothing
        |> .found
        |> List.reverse


dependenciesOf : Array (List Int) -> Int -> List Int
dependenciesOf graph node =
    graph |> Array.get node |> Maybe.withDefault []


{-| Starts on a node, unless that was done before.
-}
enter : Array (List Int) -> Int -> Search -> Search
enter graph node search =
    if Dict.member node search.index then
        search

    else
        let
            order =
                Dict.size search.index
        in
        { search
            | index = Dict.insert node order search.index
            , low = Dict.insert node order search.low
            , path = node :: search.path
            , onPath = Set.insert node search.onPath
            , work = ( node, dependenciesOf graph node ) :: search.work
        }


walk : Array (List Int) -> Search -> Search
walk graph search =
    case search.work of
        [] ->
            search

        ( node, target :: rest ) :: outer ->
            let
                next =
                    { search | work = ( node, rest ) :: outer }
            in
            if Set.member target search.onPath then
                next |> reaches node (orderOf target search.index) |> walk graph

            else
                next |> enter graph target |> walk graph

        ( node, [] ) :: outer ->
            let
                low =
                    orderOf node search.low

                next =
                    if low == orderOf node search.index then
                        close node [] { search | work = outer }

                    else
                        { search | work = outer }
            in
            case outer of
                ( parent, _ ) :: _ ->
                    next |> reaches parent low |> walk graph

                [] ->
                    next


orderOf : Int -> Dict Int Int -> Int
orderOf node orders =
    orders |> Dict.get node |> Maybe.withDefault 0


reaches : Int -> Int -> Search -> Search
reaches node order search =
    if order < orderOf node search.low then
        { search | low = Dict.insert node order search.low }

    else
        search


{-| Takes the path back to a node as one group.
-}
close : Int -> List Int -> Search -> Search
close node group search =
    case search.path of
        [] ->
            search

        last :: rest ->
            let
                next =
                    { search | path = rest, onPath = Set.remove last search.onPath }
            in
            if last == node then
                { next | found = List.sort (last :: group) :: search.found }

            else
                close node (last :: group) next


{-| The shortest way from a node back to itself, with the node at both ends.
-}
shortestCycle : Int -> List (List Int) -> Maybe (List Int)
shortestCycle start dependencies =
    widen (Array.fromList dependencies) start [ start ] [] Dict.empty


{-| Looks at the nodes in `queue`, and then at those in `later`, the last found first. `previous` says from where a node
was found.
-}
widen : Array (List Int) -> Int -> List Int -> List Int -> Dict Int Int -> Maybe (List Int)
widen graph start queue later previous =
    case ( queue, later ) of
        ( [], [] ) ->
            Nothing

        ( [], _ ) ->
            widen graph start (List.reverse later) [] previous

        ( node :: rest, _ ) ->
            let
                targets =
                    dependenciesOf graph node
            in
            if List.member start targets then
                Just (back start previous node [ start ])

            else
                let
                    ( nextLater, nextPrevious ) =
                        List.foldl (discover node) ( later, previous ) targets
                in
                widen graph start rest nextLater nextPrevious


discover : Int -> Int -> ( List Int, Dict Int Int ) -> ( List Int, Dict Int Int )
discover node target ( later, previous ) =
    if Dict.member target previous then
        ( later, previous )

    else
        ( target :: later, Dict.insert target node previous )


back : Int -> Dict Int Int -> Int -> List Int -> List Int
back start previous node taken =
    if node == start then
        start :: taken

    else
        case Dict.get node previous of
            Just before ->
                back start previous before (node :: taken)

            Nothing ->
                start :: taken
