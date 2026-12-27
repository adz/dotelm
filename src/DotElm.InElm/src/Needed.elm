module Needed exposing (circular, only)

{-| Leaves out work whose result nobody needs. Elm code has no effects, so nothing else can tell. A crash in such work
does not happen any more.

What goes: a name that is not used with its value, a value that is only taken apart for parts that are not used, a
parameter that is not used with what its callers give for it, and the methods that nothing reaches after that.
`Debug.log` stays, as showing something is what it is for.

-}

import Core exposing (Tree(..))
import Dict exposing (Dict)
import Flat exposing (Code(..), Method, Op(..))
import Graph
import Set exposing (Set)


{-| `spare` has the locals of each method's parameters and captures that it does not need. `logging` has the methods
that may get to a `Debug.log`. `whole` has those that are called by others than calls, which give all arguments.
-}
type alias Program =
    { methods : Dict Int Method, spare : Dict Int (Set Int), logging : Set Int, whole : Set Int }


{-| The same methods without that work. `roots` keep all their parameters.
-}
only : List Int -> List Method -> List Method
only roots methods =
    let
        uses =
            methods |> List.map (\method -> ( method.id, usesOf method ))

        start =
            { methods = methods |> List.map (\method -> ( method.id, method )) |> Dict.fromList
            , spare = Dict.empty
            , logging =
                uses
                    |> List.filter (Tuple.second >> .logs)
                    |> List.map Tuple.first
                    |> Set.fromList
                    |> reaching uses
            , whole = uses |> List.foldl (\( _, { closures } ) found -> Set.union closures found) (Set.fromList roots)
            }

        callers =
            uses |> List.foldl withCallers Dict.empty

        done =
            settled callers (Dict.keys start.methods) start

        left =
            methods |> List.map (rewritten done)

        inReach =
            reached (left |> List.map (\method -> ( method.id, usesOf method )) |> Dict.fromList) roots Set.empty
    in
    left |> List.filter (\method -> Set.member method.id inReach)


{-| What these methods get to, with what was found before.
-}
reached : Dict Int Uses -> List Int -> Set Int -> Set Int
reached methods waiting found =
    case waiting of
        [] ->
            found

        id :: rest ->
            case ( Set.member id found, Dict.get id methods ) of
                ( False, Just { called } ) ->
                    reached methods (Set.foldl (::) rest called) (Set.insert id found)

                _ ->
                    reached methods rest found


{-| The methods that can get to themselves, by calls or as a function that is handed on. Only those can go too deep.
-}
circular : List Method -> Set Int
circular methods =
    let
        numbers =
            methods |> List.indexedMap (\number { id } -> ( id, number )) |> Dict.fromList

        uses =
            methods
                |> List.map
                    (\method ->
                        (usesOf method).called |> Set.toList |> List.filterMap (\id -> Dict.get id numbers)
                    )

        alone =
            uses
                |> List.indexedMap (\number called -> ( number, List.member number called ))
                |> List.filter Tuple.second
                |> List.map Tuple.first

        together group =
            case group of
                _ :: _ :: _ ->
                    group

                _ ->
                    []

        found =
            Graph.components uses |> List.concatMap together |> (++) alone |> Set.fromList
    in
    methods
        |> List.indexedMap (\number { id } -> ( number, id ))
        |> List.filter (\( number, _ ) -> Set.member number found)
        |> List.map Tuple.second
        |> Set.fromList


type alias Uses =
    { logs : Bool, called : Set Int, closures : Set Int }


usesOf : Method -> Uses
usesOf method =
    let
        visit (Code _ _ op) found =
            case op of
                Call id _ _ ->
                    { found | called = Set.insert id found.called }

                Value id _ ->
                    { found | called = Set.insert id found.called }

                Closure id _ ->
                    { found | called = Set.insert id found.called, closures = Set.insert id found.closures }

                External "Elm.Kernel.Debug.log" _ _ ->
                    { found | logs = True }

                _ ->
                    found
    in
    Flat.fold visit method.body { logs = False, called = Set.empty, closures = Set.empty }


withCallers : ( Int, Uses ) -> Dict Int (List Int) -> Dict Int (List Int)
withCallers ( caller, { called } ) callers =
    let
        add id =
            Dict.update id (Maybe.withDefault [] >> (::) caller >> Just)
    in
    called |> Set.foldl add callers


{-| These methods and all that may get to them.
-}
reaching : List ( Int, Uses ) -> Set Int -> Set Int
reaching uses found =
    let
        isNear ( _, { called } ) =
            not (Set.isEmpty (Set.intersect called found))

        next =
            if Set.isEmpty found then
                found

            else
                uses |> List.filter isNear |> List.map Tuple.first |> List.foldl Set.insert found
    in
    if Set.size next == Set.size found then
        found

    else
        reaching uses next


{-| Looks at these methods, and then at the callers of those that turn out to need less.
-}
settled : Dict Int (List Int) -> List Int -> Program -> Program
settled callers waiting program =
    let
        look method =
            let
                spare =
                    spareIn program method
            in
            if Set.size spare == Set.size (spareOf program method.id) then
                Nothing

            else
                Just ( method.id, spare )

        changed =
            waiting
                |> List.filterMap (\id -> Dict.get id program.methods)
                |> List.map look
                |> List.filterMap identity

        withCallersOf ( id, _ ) found =
            Dict.get id callers |> Maybe.withDefault [] |> List.foldl Set.insert (Set.insert id found)
    in
    if List.isEmpty changed then
        program

    else
        { program | spare = changed |> List.foldl (\( id, spare ) -> Dict.insert id spare) program.spare }
            |> settled callers (changed |> List.foldl withCallersOf Set.empty |> Set.toList)


spareOf : Program -> Int -> Set Int
spareOf program id =
    Dict.get id program.spare |> Maybe.withDefault Set.empty


{-| A method keeps one parameter, because without any it would be a value. All stay in a program that logs, as what is
given for one may log.
-}
spareIn : Program -> Method -> Set Int
spareIn program method =
    let
        used =
            needs program method method.body Set.empty

        unused locals =
            locals |> List.map .local |> List.filter (\local -> not (Set.member local used))

        parameters =
            if Set.member method.id program.whole || not (Set.isEmpty program.logging) then
                []

            else
                unused method.parameters

        spareParameters =
            if List.length parameters == List.length method.parameters then
                List.drop 1 parameters

            else
                parameters
    in
    unused method.captures ++ spareParameters |> Set.fromList


{-| The locals that the value of this code needs, with those found before.
-}
needs : Program -> Method -> Code -> Set Int -> Set Int
needs program method code found =
    let
        (Code _ _ op) =
            code
    in
    case op of
        Local local ->
            Set.insert local found

        Let parameter value body ->
            let
                after =
                    needs program method body found
            in
            if Set.member parameter.local after || logs program value then
                needs program method value after

            else
                after

        Match subject tree branches ->
            let
                after =
                    branches |> List.foldl (Tuple.second >> needs program method) found
            in
            if isNeeded program tree branches after subject then
                needs program method subject after

            else
                after

        Call id _ items ->
            items |> given program id |> List.foldl (needs program method) (held program id found)

        Closure id _ ->
            held program id found

        Value id _ ->
            held program id found

        Again items ->
            -- What a round only hands to the next one is not used by that.
            given program method.id (List.map2 Tuple.pair method.parameters items)
                |> List.filter (\( parameter, item ) -> not (isSame parameter.local item))
                |> List.map Tuple.second
                |> List.foldl (needs program method) found

        _ ->
            Flat.children code |> List.foldl (needs program method) found


isSame : Int -> Code -> Bool
isSame wanted (Code _ _ op) =
    case op of
        Local local ->
            local == wanted

        _ ->
            False


{-| A subject is looked at to choose a branch, or for a part that the branch uses.
-}
isNeeded : Program -> Tree -> List ( List Core.Parameter, Code ) -> Set Int -> Code -> Bool
isNeeded program tree branches used subject =
    case ( tree, branches ) of
        ( Leaf _ _, [ ( parameters, _ ) ] ) ->
            List.any (\parameter -> Set.member parameter.local used) parameters || logs program subject

        _ ->
            True


logs : Program -> Code -> Bool
logs program =
    let
        visit (Code _ _ op) found =
            found
                || (case op of
                        Call id _ _ ->
                            Set.member id program.logging

                        Value id _ ->
                            Set.member id program.logging

                        Closure id _ ->
                            Set.member id program.logging

                        External "Elm.Kernel.Debug.log" _ _ ->
                            True

                        _ ->
                            False
                   )
    in
    \code -> not (Set.isEmpty program.logging) && Flat.fold visit code False


{-| What is given for the parameters that a method needs.
-}
given : Program -> Int -> List item -> List item
given program id items =
    case ( Dict.get id program.spare, Dict.get id program.methods ) of
        ( Just spare, Just method ) ->
            List.map2 Tuple.pair method.parameters items
                |> List.filter (\( parameter, _ ) -> not (Set.member parameter.local spare))
                |> List.map Tuple.second

        _ ->
            items


held : Program -> Int -> Set Int -> Set Int
held program id found =
    case Dict.get id program.methods of
        Just method ->
            method.captures |> List.map .local |> List.filter (isKept program id) |> List.foldl Set.insert found

        Nothing ->
            found


isKept : Program -> Int -> Int -> Bool
isKept program id local =
    not (Set.member local (spareOf program id))


rewritten : Program -> Method -> Method
rewritten program method =
    let
        kept =
            List.filter (.local >> isKept program method.id)
    in
    { method
        | parameters = kept method.parameters
        , captures = kept method.captures
        , body = without program method (needs program method method.body Set.empty) method.body
    }


{-| The code without what is not needed. `used` has the locals that are.
-}
without : Program -> Method -> Set Int -> Code -> Code
without program method used code =
    let
        (Code kind site op) =
            code

        inside =
            without program method used

        fields =
            List.map (Tuple.mapSecond inside)

        same changed =
            Code kind site changed
    in
    case op of
        Let parameter value body ->
            if Set.member parameter.local used || logs program value then
                Let parameter (inside value) (inside body) |> same

            else
                inside body

        Match subject tree branches ->
            case branches of
                [ ( _, body ) ] ->
                    if isNeeded program tree branches used subject then
                        Match (inside subject) tree (fields branches) |> same

                    else
                        inside body

                _ ->
                    Match (inside subject) tree (fields branches) |> same

        Call id types items ->
            given program id items |> List.map inside |> Call id types |> same

        Again items ->
            given program method.id items |> List.map inside |> Again |> same

        _ ->
            Flat.mapChildren inside code
