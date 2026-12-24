module Graph exposing (components, shortestCycle)

{-| Dependency order over nodes numbered from zero. What each node depends on is given in the order of the nodes.
-}

import Array exposing (Array)
import Dict exposing (Dict)


{-| A node that was entered and is in no group yet. `low` is the earliest node on the path that it is known to reach,
and `left` is what is left of its dependencies. Nodes count in the order in which they were entered.
-}
type alias Entered =
    { node : Int, order : Int, low : Int, left : List Int }


{-| `orders` says when a node was entered, or `grouped` once it is in a group. `path` holds the nodes that were entered
and are in no group yet, the last first.
-}
type alias Search =
    { orders : Dict Int Int, next : Int, path : List Int, found : List (List Int) }


grouped : Int
grouped =
    -1


{-| Groups of nodes that depend on one another, each after every group it depends on. Nodes in a group are in number
order.
-}
components : List (List Int) -> List (List Int)
components dependencies =
    let
        graph =
            Array.fromList dependencies

        nothing =
            { orders = Dict.empty, next = 0, path = [], found = [] }
    in
    List.range 0 (Array.length graph - 1)
        |> List.foldl (start graph) nothing
        |> .found
        |> List.reverse


dependenciesOf : Array (List Int) -> Int -> List Int
dependenciesOf graph node =
    graph |> Array.get node |> Maybe.withDefault []


start : Array (List Int) -> Int -> Search -> Search
start graph node search =
    if Dict.member node search.orders then
        search

    else
        enter graph node [] search


{-| Starts on a node that was not entered before. Most have nothing left to wait for and are a group of their own.
-}
enter : Array (List Int) -> Int -> List Entered -> Search -> Search
enter graph node waiting search =
    let
        dependencies =
            dependenciesOf graph node
    in
    if dependencies |> List.all (\target -> Dict.get target search.orders == Just grouped) then
        { search | orders = Dict.insert node grouped search.orders, found = [ node ] :: search.found }
            |> walk graph waiting

    else
        { search
            | orders = Dict.insert node search.next search.orders
            , next = search.next + 1
            , path = node :: search.path
        }
            |> walk graph ({ node = node, order = search.next, low = search.next, left = dependencies } :: waiting)


walk : Array (List Int) -> List Entered -> Search -> Search
walk graph waiting search =
    case waiting of
        [] ->
            search

        current :: outer ->
            case current.left of
                target :: rest ->
                    case Dict.get target search.orders of
                        Nothing ->
                            enter graph target ({ current | left = rest } :: outer) search

                        Just order ->
                            if order /= grouped && order < current.low then
                                walk graph ({ current | low = order, left = rest } :: outer) search

                            else
                                walk graph ({ current | left = rest } :: outer) search

                [] ->
                    walk graph
                        (outer |> reaches current.low)
                        (if current.low == current.order then
                            close current.node [] search

                         else
                            search
                        )


{-| What a node reaches, the one that waits for it reaches as well.
-}
reaches : Int -> List Entered -> List Entered
reaches low waiting =
    case waiting of
        parent :: outer ->
            if low < parent.low then
                { parent | low = low } :: outer

            else
                waiting

        [] ->
            []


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
                    { search | path = rest, orders = Dict.insert last grouped search.orders }
            in
            if last == node then
                { next | found = List.sort (last :: group) :: search.found }

            else
                close node (last :: group) next


{-| The shortest way from a node back to itself, with the node at both ends.
-}
shortestCycle : Int -> List (List Int) -> Maybe (List Int)
shortestCycle from dependencies =
    widen (Array.fromList dependencies) from [ from ] [] Dict.empty


{-| Looks at the nodes in `queue`, and then at those in `later`, the last found first. `previous` says from where a node
was found.
-}
widen : Array (List Int) -> Int -> List Int -> List Int -> Dict Int Int -> Maybe (List Int)
widen graph from queue later previous =
    case ( queue, later ) of
        ( [], [] ) ->
            Nothing

        ( [], _ ) ->
            widen graph from (List.reverse later) [] previous

        ( node :: rest, _ ) ->
            let
                targets =
                    dependenciesOf graph node
            in
            if List.member from targets then
                Just (back from previous node [ from ])

            else
                let
                    ( nextLater, nextPrevious ) =
                        List.foldl (discover node) ( later, previous ) targets
                in
                widen graph from rest nextLater nextPrevious


discover : Int -> Int -> ( List Int, Dict Int Int ) -> ( List Int, Dict Int Int )
discover node target ( later, previous ) =
    if Dict.member target previous then
        ( later, previous )

    else
        ( target :: later, Dict.insert target node previous )


back : Int -> Dict Int Int -> Int -> List Int -> List Int
back from previous node taken =
    if node == from then
        from :: taken

    else
        case Dict.get node previous of
            Just before ->
                back from previous before (node :: taken)

            Nothing ->
                from :: taken
