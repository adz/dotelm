module Flattening exposing (Layout, Program, callersOf, flatten, propagate)

{-| The whole of a program as plain methods: what each captures, what it is generic in, and in what order its values
are worked out.
-}

import Checked exposing (GlobalName, ModuleId, Type(..), TypeName, distinct, typeName)
import Core exposing (Definition, Module, Parameter, TypeDefinition)
import Dict exposing (Dict)
import Flat exposing (Code(..), Given, Method)
import Graph
import Linking
import Set exposing (Set)


{-| A type, and the type variables and open records that it is generic in.
-}
type alias Layout =
    { info : TypeDefinition, keys : List Type }


{-| `values` are the methods for values with one type, each after those it needs. `contents` has the method that lists
the contents of a type, for types that are equal by those.
-}
type alias Program =
    { methods : List Method, values : List Int, types : Dict TypeName Layout, contents : Dict TypeName Int }


{-| Who calls each method, and with what types.
-}
type alias Callers =
    Dict Int (List ( Int, Given ))


flatten : List Module -> Dict TypeName GlobalName -> Dict String Int -> List GlobalName -> Program
flatten modules contents arity roots =
    let
        types =
            modules
                |> List.concatMap .types
                |> List.map (\info -> ( typeName info.name, info ))
                |> Dict.fromList

        linked =
            Linking.link
                { definitions = modules |> List.concatMap definitionsOf |> Dict.fromList
                , types = types
                , externals = modules |> List.foldl (\item found -> Dict.union item.externals found) Dict.empty
                , contents = contents
                , arity = arity
                }
                roots

        callers =
            callersOf linked.methods

        captured =
            withCaptures callers linked.methods

        layouts =
            layoutsOf types

        keyed =
            withKeys layouts callers captured
                |> eachMethod (\_ method -> { method | body = restarted method method.body })

        ( methods, values ) =
            ordered keyed
    in
    { methods = methods, values = values, types = layouts.found, contents = linked.contents }


definitionsOf : Module -> List ( TypeName, ( ModuleId, Definition ) )
definitionsOf item =
    item.definitions
        |> List.concatMap Tuple.second
        |> List.map (\definition -> ( typeName definition.name, ( item.home, definition ) ))


callersOf : Dict Int Method -> Callers
callersOf methods =
    let
        add caller called given found =
            Dict.update called (\known -> Just (( caller, given ) :: (known |> Maybe.withDefault []))) found

        calledIn (Code _ _ op) found =
            case op of
                Flat.Call called given _ ->
                    ( called, given ) :: found

                Flat.Closure called given ->
                    ( called, given ) :: found

                Flat.Value called given ->
                    ( called, given ) :: found

                _ ->
                    found
    in
    methods
        |> eachMethod (\_ method -> Flat.fold calledIn method.body [])
        |> Dict.foldl (\caller calls found -> calls |> List.foldr (\( called, given ) -> add caller called given) found)
            Dict.empty
        |> Dict.map (\_ found -> List.reverse found)


{-| A method is work enough to do apart from the others, so this goes by a list and not by `Dict.map`.
-}
eachMethod : (Int -> before -> after) -> Dict Int before -> Dict Int after
eachMethod change methods =
    methods |> Dict.toList |> List.map (\( id, method ) -> ( id, change id method )) |> Dict.fromList


{-| Goes from each method to those that call it, and on from those that `step` has changed.
-}
propagate :
    Callers
    -> (Int -> ( Int, Given ) -> Dict Int known -> Maybe (Dict Int known))
    -> List Int
    -> Dict Int known
    -> Dict Int known
propagate callers step waiting known =
    case waiting of
        [] ->
            known

        _ ->
            let
                one caller called ( later, before ) =
                    case step called caller before of
                        Just next ->
                            ( Tuple.first caller :: later, next )

                        Nothing ->
                            ( later, before )

                ( found, after ) =
                    waiting
                        |> List.foldl
                            (\called sofar ->
                                Dict.get called callers
                                    |> Maybe.withDefault []
                                    |> List.foldl (\caller -> one caller called) sofar
                            )
                            ( [], known )
            in
            propagate callers step (List.reverse found) after



-- WHAT A METHOD CAPTURES


{-| What a method binds, and the locals that it uses and does not bind.
-}
type alias Names =
    { bound : Dict Int Parameter, free : Set Int }


namesOf : Method -> Names
namesOf method =
    let
        bind parameter found =
            Dict.insert parameter.local parameter found

        binds (Code _ _ op) found =
            case op of
                Flat.Let parameter _ _ ->
                    bind parameter found

                Flat.Match _ _ branches ->
                    branches |> List.foldl (\( parameters, _ ) all -> parameters |> List.foldl bind all) found

                _ ->
                    found

        bound =
            method.parameters |> List.foldl bind Dict.empty |> Flat.fold binds method.body

        uses (Code _ _ op) found =
            case op of
                Flat.Local local ->
                    if Dict.member local bound then
                        found

                    else
                        Set.insert local found

                _ ->
                    found
    in
    { bound = bound, free = Flat.fold uses method.body Set.empty }


withCaptures : Callers -> Dict Int Method -> Dict Int Method
withCaptures callers methods =
    let
        names =
            methods |> eachMethod (\_ method -> namesOf method)

        parameters =
            names |> Dict.foldl (\id own all -> Dict.foldl (nameIn id) all own.bound) Dict.empty

        nameIn id local parameter =
            Dict.insert ( homeOf id, local ) parameter

        homeOf id =
            Dict.get id methods
                |> Maybe.map (\method -> ( method.home.package, method.home.name ))
                |> Maybe.withDefault ( "", [] )

        step called ( caller, _ ) known =
            case ( Dict.get called known, Dict.get caller known ) of
                ( Just inner, Just outer ) ->
                    let
                        missing =
                            inner.free
                                |> Set.filter
                                    (\local -> not (Dict.member local outer.bound || Set.member local outer.free))
                    in
                    if Set.isEmpty missing then
                        Nothing

                    else
                        Just (Dict.insert caller { outer | free = Set.union missing outer.free } known)

                _ ->
                    Nothing

        found =
            names |> propagate callers step (Dict.keys methods)

        captured id method =
            { method
                | captures =
                    Dict.get id found
                        |> Maybe.map (.free >> Set.toList)
                        |> Maybe.withDefault []
                        |> List.map
                            (\local ->
                                Dict.get ( homeOf id, local ) parameters |> Maybe.withDefault (lost local)
                            )
            }
    in
    methods |> eachMethod (\id method -> captured id method |> closed)


lost : Int -> Parameter
lost local =
    { local = local, name = "_", kind = Poison [ "a name is used where nothing binds it" ] }


{-| A definition is on its own, so it can use nothing from around it.
-}
closed : Method -> Method
closed method =
    if method.isTop && not (List.isEmpty method.captures) then
        { method
            | body = Code method.result 0 (Flat.Impossible (method.name ++ " uses something from outside itself"))
        }

    else
        method



-- WHAT TYPES AND METHODS ARE GENERIC IN


{-| `rests` has, for each type, the variables that stand for the rest of a record. Those are found from how the type's
cases use them, also through other types.
-}
type alias Layouts =
    { found : Dict TypeName Layout, rests : Dict TypeName (Set Int) }


layoutsOf : Dict TypeName TypeDefinition -> Layouts
layoutsOf types =
    let
        rests =
            types |> Dict.map (\_ _ -> Set.empty) |> learned types

        layout name info =
            { info = info
            , keys =
                info.parameters
                    |> List.filter (\{ id } -> not (Set.member id (Dict.get name rests |> Maybe.withDefault Set.empty)))
                    |> List.map (.id >> Variable)
            }
    in
    { found = types |> Dict.map layout, rests = rests } |> expanded


learned : Dict TypeName TypeDefinition -> Dict TypeName (Set Int) -> Dict TypeName (Set Int)
learned types rests =
    let
        next =
            types
                |> Dict.foldl
                    (\name info found ->
                        Dict.update name
                            (Maybe.map
                                (\known ->
                                    info.cases |> List.concatMap Tuple.second |> List.foldl (restsIn types found) known
                                )
                            )
                            found
                    )
                    rests
    in
    if next == rests then
        rests

    else
        learned types next


restsIn : Dict TypeName TypeDefinition -> Dict TypeName (Set Int) -> Type -> Set Int -> Set Int
restsIn types rests kind found =
    let
        inside =
            restsIn types rests
    in
    case kind of
        Function argument result ->
            found |> inside argument |> inside result

        Tuple items ->
            items |> List.foldl inside found

        Record fields rest ->
            rest
                |> Maybe.map (\id -> Set.insert id found)
                |> Maybe.withDefault found
                |> (\sofar -> fields |> Dict.foldl (\_ -> inside) sofar)

        Named name items ->
            let
                own =
                    Dict.get (typeName name) rests |> Maybe.withDefault Set.empty

                parameters =
                    Dict.get (typeName name) types |> Maybe.map .parameters |> Maybe.withDefault []

                through ( parameter, item ) sofar =
                    case item of
                        Variable id ->
                            if Set.member parameter.id own then
                                Set.insert id sofar

                            else
                                sofar

                        _ ->
                            sofar
            in
            List.map2 Tuple.pair parameters items |> List.foldl through (items |> List.foldl inside found)

        _ ->
            found


isOpen : Layouts -> TypeName -> Bool
isOpen layouts name =
    case Dict.get name layouts.rests of
        Just rests ->
            not (Set.isEmpty rests)

        Nothing ->
            False


{-| Adds what a type is generic in to what is found already, the last first. An open record is not entered twice, so a
type that has itself in it comes to an end.
-}
collect : Layouts -> Type -> List Type -> List Type
collect layouts kind found =
    case kind of
        Variable _ ->
            if List.member kind found then
                found

            else
                kind :: found

        Named name items ->
            if List.isEmpty items then
                found

            else
                case ( isOpen layouts (typeName name), Dict.get (typeName name) layouts.found ) of
                    ( True, Just layout ) ->
                        let
                            given =
                                List.map2 (\parameter item -> ( parameter.id, item )) layout.info.parameters items
                                    |> Dict.fromList
                        in
                        layout.keys |> List.foldl (Flat.substitute given >> collect layouts) found

                    _ ->
                        items |> List.foldl (collect layouts) found

        Function argument result ->
            found |> collect layouts argument |> collect layouts result

        Tuple items ->
            items |> List.foldl (collect layouts) found

        Record fields rest ->
            if rest == Nothing then
                fields |> Dict.foldl (\_ -> collect layouts) found

            else if List.member kind found then
                found

            else
                fields |> Dict.foldl (\_ -> collect layouts) (kind :: found)

        _ ->
            found


{-| Goes on until no open type is found to be generic in more.
-}
expanded : Layouts -> Layouts
expanded layouts =
    let
        next =
            layouts.found |> Dict.keys |> List.filter (isOpen layouts) |> List.foldl expandedAt layouts
    in
    if next.found == layouts.found then
        layouts

    else
        expanded next


expandedAt : TypeName -> Layouts -> Layouts
expandedAt name layouts =
    case Dict.get name layouts.found of
        Just layout ->
            let
                keys =
                    (layout.keys ++ List.concatMap Tuple.second layout.info.cases)
                        |> List.foldl (collect layouts) []
                        |> List.reverse
            in
            if List.length keys > List.length layout.keys then
                { layouts | found = Dict.insert name { layout | keys = keys } layouts.found }

            else
                layouts

        Nothing ->
            layouts


withKeys : Layouts -> Callers -> Dict Int Method -> Dict Int Method
withKeys layouts callers methods =
    let
        own _ method =
            (method.captures ++ method.parameters)
                |> List.foldl (.kind >> collect layouts) []
                |> collect layouts method.result
                |> Flat.fold (inCode layouts) method.body

        step called ( caller, given ) known =
            case ( Dict.get called known, Dict.get caller known ) of
                ( Just needed, Just found ) ->
                    let
                        next =
                            needed |> List.foldr (Flat.substitute given >> collect layouts) found
                    in
                    if List.length next > List.length found then
                        Just (Dict.insert caller next known)

                    else
                        Nothing

                _ ->
                    Nothing

        keys =
            methods |> eachMethod own |> propagate callers step (Dict.keys methods)
    in
    methods
        |> Dict.map
            (\id method -> { method | keys = Dict.get id keys |> Maybe.withDefault [] |> List.reverse })


inCode : Layouts -> Code -> List Type -> List Type
inCode layouts (Code kind _ op) found =
    let
        sofar =
            collect layouts kind found
    in
    case op of
        Flat.External _ types _ ->
            types |> List.foldl (collect layouts) sofar

        Flat.Match _ _ branches ->
            branches
                |> List.concatMap Tuple.first
                |> List.foldl (.kind >> collect layouts) sofar

        _ ->
            sofar



-- LOOPS AND THE ORDER OF VALUES


{-| A method that ends in a call of itself at its own types starts over instead.
-}
restarted : Method -> Code -> Code
restarted method ((Code kind site op) as code) =
    case op of
        Flat.Call called given items ->
            if
                (called == method.id)
                    && not (List.isEmpty items)
                    && (method.keys |> List.all (\key -> Flat.substitute given key == key))
            then
                Code kind site (Flat.Again items)

            else
                code

        Flat.If condition yes no ->
            Code kind site (Flat.If condition (restarted method yes) (restarted method no))

        Flat.Let parameter value body ->
            Code kind site (Flat.Let parameter value (restarted method body))

        Flat.Match subject tree branches ->
            Code kind site (Flat.Match subject tree (branches |> List.map (Tuple.mapSecond (restarted method))))

        _ ->
            code


{-| `calls` are the methods that are run, and `uses` also those that become function values. What runs a function
value can run anything, so it is `open`.
-}
type alias Needs =
    { calls : List Int, uses : List Int, open : Bool }


needsOf : Method -> Needs
needsOf method =
    let
        visit (Code _ _ op) needs =
            case op of
                Flat.Call called _ _ ->
                    { needs | calls = called :: needs.calls, uses = called :: needs.uses }

                Flat.Value called _ ->
                    { needs | calls = called :: needs.calls, uses = called :: needs.uses }

                Flat.Closure called _ ->
                    { needs | uses = called :: needs.uses }

                Flat.Apply _ _ ->
                    { needs | open = True }

                Flat.External _ _ items ->
                    { needs | open = needs.open || List.any isFunction items }

                _ ->
                    needs

        found =
            Flat.fold visit method.body { calls = [], uses = [], open = False }
    in
    { found | calls = found.calls |> List.reverse |> distinct, uses = found.uses |> List.reverse |> distinct }


isFunction : Code -> Bool
isFunction (Code kind _ _) =
    case kind of
        Function _ _ ->
            True

        _ ->
            False


{-| Groups of methods that need one another, each with whether it does so at all.
-}
groups : List (List Int) -> List ( List Int, Bool )
groups edges =
    let
        toItself =
            edges
                |> List.indexedMap Tuple.pair
                |> List.filter (\( id, needed ) -> List.member id needed)
                |> List.map Tuple.first
                |> Set.fromList
    in
    Graph.components edges
        |> List.map
            (\group ->
                case group of
                    [ only ] ->
                        ( group, Set.member only toItself )

                    _ ->
                        ( group, True )
            )


ordered : Dict Int Method -> ( List Method, List Int )
ordered methods =
    let
        needs =
            methods |> Dict.values |> List.map needsOf

        circular =
            groups (needs |> List.map .calls)
                |> List.filter Tuple.second
                |> List.concatMap Tuple.first
                |> Set.fromList

        isValue id =
            case Dict.get id methods of
                Just method ->
                    method.isTop && List.isEmpty method.parameters

                Nothing ->
                    False

        hasOneType id =
            Dict.get id methods |> Maybe.map (.keys >> List.isEmpty) |> Maybe.withDefault False

        values =
            groups (needs |> List.map .uses)
                |> List.concatMap (\( group, isRecursive ) -> group |> List.map (\id -> ( id, isRecursive )))
                |> List.filter (Tuple.first >> isValue)

        delayed =
            values |> List.filter Tuple.second |> List.map Tuple.first |> Set.fromList

        finished method need =
            { method
                | guarded = need.open || Set.member method.id circular
                , delayed = Set.member method.id delayed
            }
    in
    ( List.map2 finished (Dict.values methods) needs, values |> List.map Tuple.first |> List.filter hasOneType )
