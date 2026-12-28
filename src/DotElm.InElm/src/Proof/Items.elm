module Proof.Items exposing (goals)

{-| Turns a rule about whole lists into rules about one item. That `List.all right (List.map change accounts)` is true
says of any one item of `accounts` that `right (change item)` is true, and where `List.all right accounts` is known,
`right item` is known too. What is left has no list to walk through, so the solver can answer it for lists of any
length.

An item stands for every value of its type, of which only what is known of its list is assumed. So the new rules can be
stricter than the old one, and never weaker. All that the old rule works out is worked out in one of the new ones too,
because a rule also says that nothing faults.

-}

import Checked exposing (Type, TypeName, typeName)
import Core
    exposing
        ( Binding(..)
        , Branch(..)
        , Constant(..)
        , Definition
        , Expr(..)
        , Form(..)
        , Group(..)
        , Parameter
        , Step(..)
        , Tree
        , TypeDefinition
        )
import Dict exposing (Dict)
import Inlining
import Proof.Contracts as Contracts
import Proof.Lemmas as Lemmas exposing (formOf, kindOf, siteOf)
import Proof.Walks as Walks
import Set exposing (Set)


{-| `aboutLists` has the functions that reach one of elm/core's `List`, and `recursive` those that reach themselves.
-}
type alias World =
    { definitions : Dict TypeName Definition
    , types : Dict TypeName TypeDefinition
    , aboutLists : Set TypeName
    , recursive : Set TypeName
    }


{-| What stands around a place, the nearest first.
-}
type Around
    = Bound Parameter Expr
    | Where Expr Bool
    | Inside Expr Tree (List Branch) Int
    | AnyOf Parameter Expr
    | FirstOf Parameter Expr


{-| `values` has what the names around a place stand for, and `rests` the list that a name is a later part of. `depth`
counts the calls that were written out.
-}
type alias Env =
    { around : List Around, values : Dict Int Expr, rests : Dict Int Expr, depth : Int }


type alias Goal =
    ( Env, Expr )


{-| Every item of a list, each with what holds around it, and what else has to be true for the list to be made at all.
-}
type alias Items =
    { items : List Goal, checks : List Goal }


mostGoals : Int
mostGoals =
    64


deepest : Int
deepest =
    24


{-| The rules that together say what this one says, and other ways to say it. None when it is neither about whole
lists nor about a function that goes through a value itself.
-}
goals : Dict TypeName Definition -> Dict TypeName TypeDefinition -> Definition -> List (List Definition)
goals definitions types root =
    let
        reached =
            Lemmas.reachable definitions (typeName root.name)
                |> Set.toList
                |> List.filterMap (\name -> Dict.get name definitions |> Maybe.map (Tuple.pair name))
                |> Dict.fromList

        uses =
            reached |> Dict.map (\_ definition -> Contracts.references definition.body)

        world =
            { definitions = definitions
            , types = types
            , aboutLists = uses |> Dict.filter (\name _ -> isOfLists name) |> Dict.keys |> Set.fromList |> leading uses
            , recursive =
                uses
                    |> Dict.filter (\name used -> Set.member name (reachedFrom uses (Set.toList used) Set.empty))
                    |> Dict.keys
                    |> Set.fromList
            }
    in
    case formOf root.body of
        Lambda parameters body ->
            let
                walks =
                    Walks.ofItself
                        { definitions = definitions, recursive = world.recursive, rename = freshened }
                        root
                        firstNumber

                plainly =
                    if Set.member (typeName root.name) world.aboutLists then
                        [ { rule = root, given = [], next = firstNumber } ]

                    else
                        []
            in
            plainly ++ walks |> List.filterMap (goalsOf world parameters)

        _ ->
            []


{-| The new names have numbers from here on, which no definition gets to.
-}
firstNumber : Int
firstNumber =
    5000000


goalsOf : World -> List Parameter -> Walks.Walk -> Maybe (List Definition)
goalsOf world parameters { rule, given, next } =
    case formOf rule.body of
        Lambda _ body ->
            let
                around =
                    given |> List.map (\( parameter, call ) -> AnyOf parameter call)

                ( found, _ ) =
                    holds world { around = around, values = Dict.empty, rests = Dict.empty, depth = 0 } body next
            in
            if List.length found > mostGoals then
                Nothing

            else
                found |> List.map (finished world rule parameters) |> List.filter (isSaid >> not) |> Just

        _ ->
            Nothing


isSaid : Definition -> Bool
isSaid { body } =
    case formOf body of
        Lambda _ inner ->
            formOf inner == Constant (Bool True)

        _ ->
            False


isOfLists : TypeName -> Bool
isOfLists ( ( package, home ), _ ) =
    home == [ "List" ] && String.startsWith "elm/core@" package


leading : Dict TypeName (Set TypeName) -> Set TypeName -> Set TypeName
leading uses found =
    let
        next =
            uses
                |> Dict.filter (\_ used -> not (Set.isEmpty (Set.intersect used found)))
                |> Dict.keys
                |> Set.fromList
                |> Set.union found
    in
    if Set.size next == Set.size found then
        found

    else
        leading uses next


reachedFrom : Dict TypeName (Set TypeName) -> List TypeName -> Set TypeName -> Set TypeName
reachedFrom uses waiting seen =
    case waiting of
        [] ->
            seen

        name :: rest ->
            if Set.member name seen then
                reachedFrom uses rest seen

            else
                reachedFrom uses
                    ((Dict.get name uses |> Maybe.withDefault Set.empty |> Set.toList) ++ rest)
                    (Set.insert name seen)


isAboutLists : World -> Expr -> Bool
isAboutLists world item =
    not (Set.isEmpty (Set.intersect world.aboutLists (Contracts.references item)))



-- WHAT HAS TO BE TRUE


{-| What together makes this true, without a fault.
-}
holds : World -> Env -> Expr -> Int -> ( List Goal, Int )
holds world env goal next =
    case formOf goal of
        Constant (Bool True) ->
            ( [], next )

        If condition yes no ->
            if formOf no == Constant (Bool False) then
                next
                    |> together
                        [ holds world env condition
                        , holds world (env |> with (Where condition True)) yes
                        ]

            else
                next |> choices world env condition yes no (holds world)

        Let (Group False [ Binding local name [] value ]) body ->
            next
                |> together
                    [ valueWorks world env name value
                    , inLet world env (Parameter local name (kindOf value)) value (\inner -> holds world inner body)
                    ]

        Match subject tree branches ->
            next |> cases world env subject tree branches (holds world)

        Apply _ _ ->
            case listCall env goal of
                Just ( "all", [ test, list ] ) ->
                    next |> eachItem world env list (\inner item -> holds world inner (applied env test item))

                _ ->
                    opened world env goal next
                        |> Maybe.map (\( call, after ) -> after |> writtenOut world env call (holds world))
                        |> Maybe.withDefault ( [ ( env, goal ) ], next )

        _ ->
            ( [ ( env, goal ) ], next )


{-| What together makes sure that working this out has no fault.
-}
works : World -> Env -> Expr -> Int -> ( List Goal, Int )
works world env item next =
    let
        (Expr kind _ form) =
            item
    in
    if isPlain item then
        ( [], next )

    else if isList kind then
        next |> eachItem world env item (\inner one now -> ( [ ( inner, Lemmas.truth (siteOf one) ) ], now ))

    else
        case form of
            If condition yes no ->
                next |> choices world env condition yes no (works world)

            Let (Group False [ Binding local name [] value ]) body ->
                next
                    |> together
                        [ valueWorks world env name value
                        , inLet world env (Parameter local name (kindOf value)) value (\inner -> works world inner body)
                        ]

            Match subject tree branches ->
                next |> cases world env subject tree branches (works world)

            Tuple items ->
                next |> together (items |> List.map (works world env))

            Record fields ->
                next |> together (fields |> List.map (Tuple.second >> works world env))

            Update target fields ->
                next |> together (works world env target :: List.map (Tuple.second >> works world env) fields)

            Apply _ _ ->
                case listCall env item of
                    Just ( name, given ) ->
                        next |> listWorks world env item name given

                    Nothing ->
                        opened world env item next
                            |> Maybe.map (\( call, after ) -> after |> writtenOut world env call (works world))
                            |> Maybe.withDefault (next |> callWorks world env item)

            _ ->
                ( [ alone env item ], next )


{-| A promise is no part of the program, so nothing has to be shown of it.
-}
valueWorks : World -> Env -> String -> Expr -> Int -> ( List Goal, Int )
valueWorks world env name value next =
    if name == Walks.promised then
        ( [], next )

    else
        next |> works world env value


{-| A call works when it does for any values in the place of the arguments that lists have a part in, and when those
arguments work.
-}
callWorks : World -> Env -> Expr -> Int -> ( List Goal, Int )
callWorks world env item next =
    let
        (Expr kind site _) =
            item

        given =
            flattened env item |> Maybe.map Tuple.second |> Maybe.withDefault []

        isHidden value =
            isBehind world env value && not (isList (kindOf value) || isFunction (kindOf value))

        anything value ( ( inner, made ), now ) =
            if isHidden value then
                let
                    parameter =
                        { local = now, name = "anything", kind = kindOf value }
                in
                ( ( inner |> with (AnyOf parameter value)
                  , Expr parameter.kind (siteOf value) (Local now []) :: made
                  )
                , now + 1
                )

            else
                ( ( inner, value :: made ), now )

        ( ( within, values ), after ) =
            given |> List.foldl anything ( ( env, [] ), next )
    in
    case flattened env item of
        Just ( head, _ ) ->
            after
                |> together (given |> List.filter isHidden |> List.map (works world env))
                |> Tuple.mapFirst ((::) (alone within (Expr kind site (Apply head (List.reverse values)))))

        Nothing ->
            ( [ alone env item ], next )


listWorks : World -> Env -> Expr -> String -> List Expr -> Int -> ( List Goal, Int )
listWorks world env item name given next =
    case ( List.member name [ "all", "any" ], List.member name [ "isEmpty", "length", "head", "tail" ], given ) of
        ( True, _, [ test, list ] ) ->
            next |> eachItem world env list (\inner one -> works world inner (applied env test one))

        ( _, True, [ list ] ) ->
            next |> works world env list

        _ ->
            ( [ alone env item ], next )


{-| A rule that is true when this can be worked out.
-}
alone : Env -> Expr -> Goal
alone env item =
    let
        site =
            siteOf item
    in
    ( env
    , Expr Lemmas.boolType
        site
        (Let (Group False [ Binding -1 "worked" [] item ]) (Lemmas.truth site))
    )


together : List (Int -> ( List Goal, Int )) -> Int -> ( List Goal, Int )
together steps next =
    steps
        |> List.foldl (\step ( found, now ) -> step now |> Tuple.mapFirst (List.append found)) ( [], next )


choices :
    World
    -> Env
    -> Expr
    -> Expr
    -> Expr
    -> (Env -> Expr -> Int -> ( List Goal, Int ))
    -> Int
    -> ( List Goal, Int )
choices world env condition yes no step =
    case Walks.owedIn condition of
        Just owed ->
            together [ holds world env owed, step env yes ]

        Nothing ->
            together
                [ works world env condition
                , step (env |> with (Where condition True)) yes
                , step (env |> with (Where condition False)) no
                ]


{-| The two sides of a choice, each with what holds there. The other side of a fold is never needed: that what the fold
owes does hold is shown where the choice is worked out.
-}
sides : Env -> Expr -> Expr -> Expr -> List Goal
sides env condition yes no =
    case Walks.owedIn condition of
        Just _ ->
            [ ( env, yes ) ]

        Nothing ->
            [ ( env |> with (Where condition True), yes ), ( env |> with (Where condition False), no ) ]


{-| What makes sure that a condition can be worked out, and that a fold keeps what it owes.
-}
conditionWorks : World -> Env -> Expr -> Int -> ( List Goal, Int )
conditionWorks world env condition =
    case Walks.owedIn condition of
        Just owed ->
            holds world env owed

        Nothing ->
            works world env condition


{-| Goes on where a name stands for a value, with as much of the value in sight as there can be: once for each value
that the choices in it can give.
-}
inLet : World -> Env -> Parameter -> Expr -> (Env -> Int -> ( List Goal, Int )) -> Int -> ( List Goal, Int )
inLet world env parameter value step next =
    let
        ( ( inner, seen ), after ) =
            inTheOpen world env value next

        onward within one =
            inLet world within parameter one step

        plainly =
            after |> step (inner |> bound parameter seen)
    in
    case formOf seen of
        Let (Group False [ Binding local name [] part ]) body ->
            after |> inLet world inner (Parameter local name (kindOf part)) part (\within -> onward within body)

        If condition yes no ->
            if isSplit world inner seen then
                after |> together (sides inner condition yes no |> List.map (\( within, one ) -> onward within one))

            else
                plainly

        Match subject tree branches ->
            if isSplit world inner seen then
                after |> cases world inner subject tree branches onward

            else
                plainly

        _ ->
            plainly


{-| Whether each choice of this value is looked at alone: when there is a list in it, or a promise that is true for one
of the choices. For a list, that is done where its items are asked for.
-}
isSplit : World -> Env -> Expr -> Bool
isSplit world env value =
    not (isList (kindOf value)) && (isBehind world env value || Walks.hasPromise value)


{-| A value with the calls around it written out, as far as that shows more of what it is.
-}
inTheOpen : World -> Env -> Expr -> Int -> ( ( Env, Expr ), Int )
inTheOpen world env value next =
    case formOf value of
        Apply _ _ ->
            if listCall env value == Nothing && isBehind world env value then
                opened world env value next
                    |> Maybe.map (\( { within, body }, after ) -> inTheOpen world within body after)
                    |> Maybe.withDefault ( ( env, value ), next )

            else
                ( ( env, value ), next )

        _ ->
            ( ( env, value ), next )


{-| The branches of a match. Where the cases that its subject can be are in sight, only their branches are looked at.
-}
cases :
    World
    -> Env
    -> Expr
    -> Tree
    -> List Branch
    -> (Env -> Expr -> Int -> ( List Goal, Int ))
    -> Int
    -> ( List Goal, Int )
cases world env subject tree branches step next =
    let
        plainly now =
            let
                ( found, after ) =
                    branchesOf world env subject tree branches now
            in
            after |> together (works world env subject :: List.map (\( inner, body ) -> step inner body) found)

        chosen place =
            place |> entered tree branches |> List.map (\( inner, body ) -> step inner body)
    in
    if isBehind world env subject then
        case shapes world env subject next of
            Just ( found, after ) ->
                after |> together (works world env subject :: List.concatMap chosen found)

            Nothing ->
                next |> plainly

    else
        next |> plainly


{-| Each branch, with what its names stand for.
-}
branchesOf : World -> Env -> Expr -> Tree -> List Branch -> Int -> ( List Goal, Int )
branchesOf world env subject tree branches next =
    let
        plain index body =
            ( env |> with (Inside subject tree branches index), body )

        ofMade ( index, Branch parameters body ) now =
            let
                parts =
                    Walks.partsIn subject tree index parameters
            in
            if List.length parts == List.length parameters then
                inMade world parts body env now

            else
                ( [ plain index body ], now )
    in
    if isList (kindOf subject) && not (isPlain (resolved env subject)) then
        next
            |> Checked.each ofMade (List.indexedMap Tuple.pair branches)
            |> Tuple.mapFirst List.concat

    else
        ( branches |> List.indexedMap (\index (Branch _ body) -> plain index body), next )


{-| A branch about a list that was just made. Its first item is any one of the items, each looked at alone, and the rest
is any list with items like those.
-}
inMade : World -> List ( Parameter, Walks.From ) -> Expr -> Env -> Int -> ( List Goal, Int )
inMade world parts body env next =
    case parts of
        [] ->
            ( [ ( env, body ) ], next )

        ( parameter, Walks.ItemOf list ) :: others ->
            let
                ( { items }, after ) =
                    itemsOf world env list next
            in
            after
                |> Checked.each (\( inner, item ) -> inMade world others body (inner |> bound parameter item)) items
                |> Tuple.mapFirst List.concat

        ( parameter, from ) :: others ->
            let
                inner =
                    env |> with (AnyOf parameter (Walks.listOf from)) |> partOfList ( parameter, from )
            in
            next |> inMade world others body inner


{-| The branches that a value may lead to: one for a constructor, and any for another value.
-}
entered : Tree -> List Branch -> Goal -> List Goal
entered tree branches (( env, value ) as place) =
    case inBranchOf tree branches place of
        Just one ->
            [ one ]

        Nothing ->
            branches
                |> List.indexedMap
                    (\index (Branch _ body) -> ( env |> with (Inside value tree branches index), body ))


{-| The branch that a constructor leads to, with the names it has there.
-}
inBranchOf : Tree -> List Branch -> Goal -> Maybe Goal
inBranchOf tree branches ( env, value ) =
    let
        chosen ( index, values ) =
            Lemmas.itemAt branches index
                |> Maybe.map
                    (\(Branch parameters body) ->
                        ( List.map2 Tuple.pair parameters values
                            |> List.foldl (\( parameter, one ) -> bound parameter one) env
                        , body
                        )
                    )
    in
    constructed value
        |> Maybe.andThen (\( item, given ) -> branchFor item given tree)
        |> Maybe.andThen chosen


allOf : List (Maybe a) -> Maybe (List a)
allOf =
    List.foldr (Maybe.map2 (::)) (Just [])


{-| Each constructor that a value can be made with, with what holds where it is made so. A name that stands for nothing
in sight is one of them. `Nothing` when a call makes the value.
-}
shapes : World -> Env -> Expr -> Int -> Maybe ( List Goal, Int )
shapes world env written next =
    let
        value =
            valueOf env written

        each ( places, from ) =
            places
                |> List.foldl
                    (\( inner, item ) ->
                        Maybe.andThen
                            (\( found, now ) ->
                                shapes world inner item now
                                    |> Maybe.map (Tuple.mapFirst (List.append found))
                            )
                    )
                    (Just ( [], from ))
    in
    case formOf value of
        If condition yes no ->
            each ( sides env condition yes no, next )

        Let (Group False [ Binding local name [] part ]) body ->
            shapes world (env |> bound (Parameter local name (kindOf part)) part) body next

        Match subject tree branches ->
            if isBehind world env subject then
                shapesInCases world env subject tree branches next

            else
                next |> branchesOf world env subject tree branches |> each

        _ ->
            case ( constructed value, listCall env value ) of
                ( Just _, _ ) ->
                    Just ( [ ( env, value ) ], next )

                ( Nothing, Just ( "head", [ list ] ) ) ->
                    shapesOfHead world env value list next

                ( Nothing, Just _ ) ->
                    Nothing

                _ ->
                    if isPlain value then
                        Just ( [ ( env, value ) ], next )

                    else
                        openedCall world env value next
                            |> Maybe.andThen (\( { within, body }, after ) -> shapes world within body after)


shapesInCases : World -> Env -> Expr -> Tree -> List Branch -> Int -> Maybe ( List Goal, Int )
shapesInCases world env subject tree branches next =
    let
        onward place =
            Maybe.andThen
                (\( found, now ) ->
                    place |> entered tree branches |> List.foldl ofBranch (Just ( found, now ))
                )

        ofBranch ( inner, body ) =
            Maybe.andThen
                (\( found, now ) ->
                    shapes world inner body now |> Maybe.map (Tuple.mapFirst (List.append found))
                )
    in
    shapes world env subject next
        |> Maybe.andThen (\( found, after ) -> found |> List.foldl onward (Just ( [], after )))


{-| The first item is one of the items, or there is none.
-}
shapesOfHead : World -> Env -> Expr -> Expr -> Int -> Maybe ( List Goal, Int )
shapesOfHead world env value list next =
    let
        ( { items }, after ) =
            itemsOf world env list next

        kind =
            kindOf value

        site =
            siteOf value

        element =
            elementOf (kindOf list)
    in
    case Dict.get maybeName world.types |> Maybe.map (.cases >> List.map Tuple.first) of
        Just [ first, second ] ->
            let
                ( just, nothing ) =
                    if first.arity == 1 then
                        ( first, second )

                    else
                        ( second, first )

                found ( inner, item ) =
                    ( inner
                    , Expr kind
                        site
                        (Apply (Expr (Checked.Function element kind) site (Constructor just [ element ])) [ item ])
                    )
            in
            Just ( ( env, Expr kind site (Constructor nothing [ element ]) ) :: List.map found items, after )

        _ ->
            Nothing


maybeName : TypeName
maybeName =
    ( ( "elm/core@1.0.5", [ "Maybe" ] ), "Maybe" )


constructed : Expr -> Maybe ( Core.Case, List Expr )
constructed value =
    case formOf value of
        Constructor item _ ->
            if item.arity == 0 then
                Just ( item, [] )

            else
                Nothing

        Apply head given ->
            case formOf head of
                Constructor item _ ->
                    if item.arity == List.length given then
                        Just ( item, given )

                    else
                        Nothing

                _ ->
                    Nothing

        _ ->
            Nothing


{-| The branch for a value made like this, with what its names stand for. `Nothing` when more than that decides.
-}
branchFor : Core.Case -> List Expr -> Tree -> Maybe ( Int, List Expr )
branchFor item given tree =
    let
        part place =
            case place of
                Core.PartPlace Core.SubjectPlace (Argument owner index) _ ->
                    if owner == item then
                        Lemmas.itemAt given index

                    else
                        Nothing

                _ ->
                    Nothing

        isThis ( test, _ ) =
            test == Core.CaseTest item
    in
    case tree of
        Core.Leaf index places ->
            places |> List.map part |> allOf |> Maybe.map (Tuple.pair index)

        Core.Switch Core.SubjectPlace tests otherwise ->
            case ( List.filter isThis tests, otherwise ) of
                ( ( _, next ) :: _, _ ) ->
                    branchFor item given next

                ( [], Just next ) ->
                    branchFor item given next

                _ ->
                    Nothing

        _ ->
            Nothing


{-| Whether a list has a part in what this is, or in what one of its names stands for.
-}
isBehind : World -> Env -> Expr -> Bool
isBehind world env item =
    isAboutLists world item || isTakenApart item || Set.member -1 (behind world env item Set.empty)


{-| Whether what this is depends on how a list is made.
-}
isTakenApart : Expr -> Bool
isTakenApart item =
    case formOf item of
        Match subject _ _ ->
            isList (kindOf subject)

        _ ->
            False


{-| The names that were looked at, and -1 once one of them has to do with a list.
-}
behind : World -> Env -> Expr -> Set Int -> Set Int
behind world env (Expr _ _ form) seen =
    case form of
        Local local _ ->
            case ( Set.member -1 seen || Set.member local seen, Dict.get local env.values ) of
                ( False, Just value ) ->
                    if isAboutLists world value || isTakenApart value then
                        Set.insert -1 seen

                    else
                        behind world env value (Set.insert local seen)

                _ ->
                    seen

        _ ->
            Core.children form |> List.foldl (behind world env) seen


{-| What a name stands for, whatever that is.
-}
valueOf : Env -> Expr -> Expr
valueOf env item =
    case formOf item of
        Local local _ ->
            Dict.get local env.values |> Maybe.map (valueOf env) |> Maybe.withDefault item

        _ ->
            resolved env item



-- THE ITEMS OF A LIST


{-| Asks something of each item. An item has a name, and so it is worked out once and in any case.
-}
eachItem : World -> Env -> Expr -> (Env -> Expr -> Int -> ( List Goal, Int )) -> Int -> ( List Goal, Int )
eachItem world env list step next =
    let
        ( found, after ) =
            itemsOf world env list next

        ofItem ( inner, item ) now =
            let
                ( ( within, name ), later ) =
                    named inner item now
            in
            later |> together [ itemWorks world inner item, step within name ]
    in
    after
        |> together (found.items |> List.map ofItem)
        |> Tuple.mapFirst (List.append found.checks)


{-| The name of an item only stays in a rule when it has nothing to do with a list.
-}
itemWorks : World -> Env -> Expr -> Int -> ( List Goal, Int )
itemWorks world env item next =
    if isList (kindOf item) || isBehind world env item then
        next |> works world env item

    else
        ( [], next )


named : Env -> Expr -> Int -> ( ( Env, Expr ), Int )
named env item next =
    let
        parameter =
            { local = next, name = "item", kind = kindOf item }
    in
    ( ( env |> bound parameter item, Expr parameter.kind (siteOf item) (Local next []) ), next + 1 )


itemsOf : World -> Env -> Expr -> Int -> ( Items, Int )
itemsOf world env written next =
    let
        list =
            resolved env written

        inEach ( bodies, from ) =
            bodies
                |> List.foldl
                    (\( inner, body ) ( found, now ) -> itemsOf world inner body now |> Tuple.mapFirst (joined found))
                    ( none, from )
    in
    case formOf list of
        ListOf items ->
            ( { none | items = items |> List.map (Tuple.pair env) }, next )

        Let (Group False [ Binding local name [] value ]) body ->
            let
                ( checks, after ) =
                    next |> valueWorks world env name value
            in
            after
                |> itemsOf world (env |> bound (Parameter local name (kindOf value)) value) body
                |> Tuple.mapFirst (checking checks)

        If condition yes no ->
            inEach ( sides env condition yes no, next )
                |> withChecks (conditionWorks world env condition)

        Match subject tree branches ->
            next
                |> branchesOf world env subject tree branches
                |> inEach
                |> withWorks world [ ( env, subject ) ]

        Apply _ _ ->
            case listCall env list of
                Just ( name, given ) ->
                    itemsOfCall world env list name given next

                Nothing ->
                    case opened world env list next of
                        Just ( { given, within, body }, after ) ->
                            itemsOf world within body after
                                |> withWorks world (List.map (Tuple.pair env) given)

                        Nothing ->
                            unknownList env list next

        Part _ _ ->
            next |> itemsOfPart world env list

        Local _ _ ->
            case madeOf env list of
                Just whole ->
                    itemsOf world env whole next

                Nothing ->
                    unknownList env list next

        _ ->
            unknownList env list next


{-| What makes the list that this is the rest of, if anything in sight does.
-}
madeOf : Env -> Expr -> Maybe Expr
madeOf env list =
    let
        restOf whole =
            if isPlain whole then
                madeOf env whole

            else
                Just whole
    in
    case formOf list of
        Local local _ ->
            Dict.get local env.rests |> Maybe.map (resolved env) |> Maybe.andThen restOf

        _ ->
            Nothing


{-| The items of a list that is in a record or a tuple. Where a call or a choice makes that record, the list is looked
for in what each of them makes.
-}
itemsOfPart : World -> Env -> Expr -> Int -> ( Items, Int )
itemsOfPart world env list next =
    let
        ( whole, partOf ) =
            wholeOf list identity

        value =
            valueOf env whole

        go inner body =
            itemsOf world inner (partOf body)

        inEach ( bodies, from ) =
            bodies
                |> List.foldl
                    (\( inner, body ) ( found, now ) -> go inner body now |> Tuple.mapFirst (joined found))
                    ( none, from )
    in
    case formOf value of
        Let (Group False [ Binding local name [] part ]) body ->
            next
                |> go (env |> bound (Parameter local name (kindOf part)) part) body
                |> withWorks world
                    (if name == Walks.promised then
                        []

                     else
                        [ ( env, part ) ]
                    )

        If condition yes no ->
            inEach ( sides env condition yes no, next ) |> withChecks (conditionWorks world env condition)

        Match subject tree branches ->
            next
                |> branchesOf world env subject tree branches
                |> inEach
                |> withWorks world [ ( env, subject ) ]

        Apply _ _ ->
            case openedCall world env value next of
                Just ( { given, within, body }, after ) ->
                    go within body after |> withWorks world (List.map (Tuple.pair env) given)

                Nothing ->
                    unknownList env list next

        _ ->
            unknownList env list next


{-| What a part is taken from, and how to take the same part of something else.
-}
wholeOf : Expr -> (Expr -> Expr) -> ( Expr, Expr -> Expr )
wholeOf ((Expr kind site form) as item) partOf =
    case form of
        Part target step ->
            wholeOf target (\whole -> partOf (Expr kind site (Part whole step)))

        _ ->
            ( item, partOf )


itemsOfCall : World -> Env -> Expr -> String -> List Expr -> Int -> ( Items, Int )
itemsOfCall world env list name given next =
    case ( name, given ) of
        ( "cons", [ first, rest ] ) ->
            itemsOf world env rest next |> Tuple.mapFirst (joined { none | items = [ ( env, first ) ] })

        ( "append", [ first, second ] ) ->
            let
                ( before, after ) =
                    itemsOf world env first next
            in
            itemsOf world env second after |> Tuple.mapFirst (joined before)

        ( "singleton", [ only ] ) ->
            ( { none | items = [ ( env, only ) ] }, next )

        ( "map", [ change, from ] ) ->
            next
                |> changed world
                    env
                    from
                    (\inner item now ->
                        ( { none | items = [ ( inner, applied env change item ) ] }, now )
                    )

        ( "filter", [ test, from ] ) ->
            next
                |> changed world
                    env
                    from
                    (\inner item now ->
                        ( { none | items = [ ( inner |> with (Where (applied env test item) True), item ) ] }, now )
                            |> withWorks world [ ( inner, applied env test item ) ]
                    )

        ( "sortBy", [ key, from ] ) ->
            next
                |> changed world
                    env
                    from
                    (\inner item now ->
                        ( { none | items = [ ( inner, item ) ] }, now )
                            |> withWorks world [ ( inner, applied env key item ) ]
                    )

        ( "concat", [ from ] ) ->
            next |> changed world env from (itemsOf world)

        ( "concatMap", [ change, from ] ) ->
            next |> changed world env from (\inner item -> itemsOf world inner (applied env change item))

        ( "filterMap", [ choose, from ] ) ->
            changed world env from (chosenItems world choose) next

        ( "take", [ count, from ] ) ->
            itemsOf world env from next |> withWorks world [ ( env, count ) ]

        ( "drop", [ count, from ] ) ->
            itemsOf world env from next |> withWorks world [ ( env, count ) ]

        ( "reverse", [ from ] ) ->
            itemsOf world env from next

        ( "sort", [ from ] ) ->
            itemsOf world env from next

        _ ->
            unknownList env list next


{-| Makes a list of each item of another one. The items of that one are worked out even when they make no item.
-}
changed : World -> Env -> Expr -> (Env -> Expr -> Int -> ( Items, Int )) -> Int -> ( Items, Int )
changed world env from step next =
    let
        ( before, after ) =
            itemsOf world env from next

        ofItem ( inner, item ) ( found, now ) =
            let
                ( ( within, name ), later ) =
                    named inner item now
            in
            let
                ( checks, last ) =
                    itemWorks world inner item later
            in
            step within name last
                |> Tuple.mapFirst
                    (checking (( within, Lemmas.truth (siteOf item) ) :: checks) >> joined found)
    in
    before.items |> List.foldl ofItem ( { none | checks = before.checks }, after )


{-| What a function to `Maybe` gives for an item, where it gives something.
-}
chosenItems : World -> Expr -> Env -> Expr -> Int -> ( Items, Int )
chosenItems world choose inner item next =
    let
        given =
            applied inner choose item

        isMade ( _, value ) =
            constructed value /= Nothing

        inJust ( within, value ) =
            constructed value |> Maybe.andThen (Tuple.second >> List.head) |> Maybe.map (Tuple.pair within)

        unknown =
            unknownList inner (Expr (listOf (elementOf (kindOf given))) (siteOf given) (ListOf [])) next
                |> withWorks world [ ( inner, given ) ]
    in
    case shapes world inner given next of
        Just ( found, after ) ->
            if List.all isMade found then
                ( { none | items = found |> List.filterMap inJust }, after )
                    |> withWorks world [ ( inner, given ) ]

            else
                unknown

        Nothing ->
            unknown


{-| Of the items of any other list, only what is known of that list as a whole is known.
-}
unknownList : Env -> Expr -> Int -> ( Items, Int )
unknownList env list next =
    let
        parameter =
            { local = next, name = "item" ++ String.fromInt (next - 5000000), kind = elementOf (kindOf list) }
    in
    ( { items = [ ( env |> with (AnyOf parameter list), Expr parameter.kind (siteOf list) (Local next []) ) ]
      , checks =
            if isPlain list then
                []

            else
                [ alone env list ]
      }
    , next + 1
    )


none : Items
none =
    { items = [], checks = [] }


joined : Items -> Items -> Items
joined before after =
    { items = before.items ++ after.items, checks = before.checks ++ after.checks }


checking : List Goal -> Items -> Items
checking checks found =
    { found | checks = checks ++ found.checks }


withWorks : World -> List Goal -> ( Items, Int ) -> ( Items, Int )
withWorks world parts =
    withChecks (together (parts |> List.map (\( env, item ) -> works world env item)))


withChecks : (Int -> ( List Goal, Int )) -> ( Items, Int ) -> ( Items, Int )
withChecks step ( found, next ) =
    step next |> Tuple.mapFirst (\checks -> checking checks found)



-- CALLS


{-| A call of one of elm/core's functions about lists, with all that it needs.
-}
listCall : Env -> Expr -> Maybe ( String, List Expr )
listCall env item =
    case flattened env item of
        Just ( Expr _ _ (Global name _), given ) ->
            if isOfLists (typeName name) then
                Just ( name.name, given )

            else if Lemmas.isPrimitiveName [ "Basics" ] "append" name && isList (kindOf item) then
                Just ( "append", given )

            else
                Nothing

        _ ->
            Nothing


{-| A call as its function, by what a name stands for, and all of its arguments.
-}
flattened : Env -> Expr -> Maybe ( Expr, List Expr )
flattened env item =
    case formOf item of
        Apply head given ->
            let
                function =
                    resolved env head
            in
            flattened env function
                |> Maybe.map (Tuple.mapSecond (\before -> before ++ given))
                |> Maybe.withDefault ( function, given )
                |> Just

        _ ->
            Nothing


{-| What a call was, and the body of its function with the arguments bound around it.
-}
type alias Opened =
    { given : List Expr, within : Env, body : Expr }


{-| Writes a call out when that can bring a list in sight. A function without a name may have a promise in it.
-}
opened : World -> Env -> Expr -> Int -> Maybe ( Opened, Int )
opened world env item next =
    let
        isWanted =
            case flattened env item of
                Just ( function, given ) ->
                    isLambda function
                        || isAboutLists world function
                        || isList (kindOf item)
                        || List.any (isBehind world env) given

                Nothing ->
                    False
    in
    if isWanted then
        openedCall world env item next

    else
        Nothing


{-| Writes a call out, unless the function calls itself.
-}
openedCall : World -> Env -> Expr -> Int -> Maybe ( Opened, Int )
openedCall world env item next =
    let
        inside function given =
            case formOf function of
                Lambda parameters body ->
                    if List.length parameters <= List.length given then
                        let
                            others =
                                given |> List.drop (List.length parameters)

                            ( ( own, inner ), after ) =
                                freshLambda parameters body next

                            around =
                                List.map2 Tuple.pair own given
                                    |> List.foldl (\( parameter, value ) -> bound parameter value) env
                        in
                        Just
                            ( { given = given
                              , within = { around | depth = env.depth + 1 }
                              , body =
                                    if List.isEmpty others then
                                        inner

                                    else
                                        likeCall inner others
                              }
                            , after
                            )

                    else
                        Nothing

                _ ->
                    Nothing

        likeCall (Expr kind site form) others =
            case form of
                Apply head before ->
                    Expr (kindOf item) site (Apply head (before ++ others))

                _ ->
                    Expr (kindOf item) site (Apply (Expr kind site form) others)

        ofDefinition ( function, after ) given =
            case formOf function of
                Lambda _ _ ->
                    inside function given

                _ ->
                    Just
                        ( { given = given, within = { env | depth = env.depth + 1 }, body = likeCall function given }
                        , after
                        )
    in
    if env.depth >= deepest then
        Nothing

    else
        case flattened env item of
            Just ( Expr _ site (Global name types), given ) ->
                if not (Set.member (typeName name) world.recursive) then
                    Dict.get (typeName name) world.definitions
                        |> Maybe.andThen
                            (\definition ->
                                ofDefinition (Inlining.writtenOut site definition types next) given
                            )

                else
                    Nothing

            Just ( function, given ) ->
                inside function given

            Nothing ->
                Nothing


{-| Goes on in a function's body. Its arguments have to work even when the body never looks at them.
-}
writtenOut : World -> Env -> Opened -> (Env -> Expr -> Int -> ( List Goal, Int )) -> Int -> ( List Goal, Int )
writtenOut world env call step =
    together (step call.within call.body :: List.map (works world env) call.given)


applied : Env -> Expr -> Expr -> Expr
applied env function item =
    let
        result =
            case kindOf function of
                Checked.Function _ kind ->
                    kind

                kind ->
                    kind
    in
    case formOf (resolved env function) of
        Apply head given ->
            Expr result (siteOf function) (Apply head (given ++ [ item ]))

        _ ->
            Expr result (siteOf function) (Apply (resolved env function) [ item ])



-- NAMES


with : Around -> Env -> Env
with one env =
    let
        inner =
            { env | around = one :: env.around }
    in
    case one of
        Inside subject tree branches index ->
            Lemmas.itemAt branches index
                |> Maybe.map (\(Branch parameters _) -> Walks.partsIn subject tree index parameters)
                |> Maybe.withDefault []
                |> List.foldl partOfList inner

        _ ->
            inner


partOfList : ( Parameter, Walks.From ) -> Env -> Env
partOfList ( parameter, from ) env =
    case from of
        Walks.ItemOf list ->
            { env | around = FirstOf parameter (resolved env list) :: env.around }

        Walks.RestOf list ->
            { env | rests = Dict.insert parameter.local (resolved env list) env.rests }

        Walks.AllOf list ->
            { env | rests = Dict.insert parameter.local (resolved env list) env.rests }


bound : Parameter -> Expr -> Env -> Env
bound parameter value env =
    if parameter.name == Walks.promised then
        env |> with (Where value True)

    else
        let
            inner =
                env |> with (Bound parameter value)
        in
        { inner | values = Dict.insert parameter.local value env.values }


{-| What a name or a field stands for, as far as that is in sight. A call stays behind its name.
-}
resolved : Env -> Expr -> Expr
resolved env ((Expr kind site form) as item) =
    case form of
        Local local _ ->
            Dict.get local env.values
                |> Maybe.map (resolved env)
                |> Maybe.andThen (inSight item)
                |> Maybe.withDefault item

        Part target step ->
            let
                whole =
                    resolved env target

                same =
                    Expr kind site (Part whole step)
            in
            case ( step, formOf whole ) of
                ( Label label, Record fields ) ->
                    fieldOf label fields |> Maybe.map (resolved env) |> Maybe.withDefault same

                ( Label label, Update before fields ) ->
                    fieldOf label fields
                        |> Maybe.withDefault (Expr kind site (Part before step))
                        |> resolved env

                ( Item index, Tuple items ) ->
                    Lemmas.itemAt items index |> Maybe.map (resolved env) |> Maybe.withDefault same

                _ ->
                    same

        _ ->
            item


fieldOf : String -> List ( String, Expr ) -> Maybe Expr
fieldOf label fields =
    fields |> List.filter (Tuple.first >> (==) label) |> List.head |> Maybe.map Tuple.second


inSight : Expr -> Expr -> Maybe Expr
inSight name value =
    let
        isKnown =
            case formOf value of
                Apply _ _ ->
                    isList (kindOf name) || isFunction (kindOf name)

                If _ _ _ ->
                    isList (kindOf name)

                Match _ _ _ ->
                    isList (kindOf name)

                Let _ _ ->
                    isList (kindOf name)

                Constant _ ->
                    False

                _ ->
                    True
    in
    if isKnown then
        Just value

    else
        Nothing


{-| The same function with new numbers for all that it binds, because one can be written out more than once.
-}
freshLambda : List Parameter -> Expr -> Int -> ( ( List Parameter, Expr ), Int )
freshLambda parameters body next =
    let
        ( Branch own inner, after ) =
            freshBranch Dict.empty (Branch parameters body) next
    in
    ( ( own, inner ), after )


freshBranch : Dict Int Int -> Branch -> Int -> ( Branch, Int )
freshBranch names (Branch parameters body) next =
    let
        own =
            parameters |> List.indexedMap (\index parameter -> { parameter | local = next + index })

        inner =
            List.map2 (\before after -> ( before.local, after.local )) parameters own
                |> List.foldl (\( before, after ) -> Dict.insert before after) names
    in
    freshened inner body (next + List.length parameters) |> Tuple.mapFirst (Branch own)


freshened : Dict Int Int -> Expr -> Int -> ( Expr, Int )
freshened names (Expr kind site form) next =
    let
        made =
            Tuple.mapFirst (Expr kind site)
    in
    case form of
        Local local types ->
            ( Expr kind site (Local (Dict.get local names |> Maybe.withDefault local) types), next )

        Lambda parameters body ->
            freshBranch names (Branch parameters body) next
                |> Tuple.mapFirst (\(Branch own inner) -> Lambda own inner)
                |> made

        Let (Group isRecursive bindings) body ->
            let
                inner =
                    bindings
                        |> List.indexedMap (\index (Binding local _ _ _) -> ( local, next + index ))
                        |> List.foldl (\( before, after ) -> Dict.insert before after) names

                ( newBindings, afterBindings ) =
                    (next + List.length bindings)
                        |> Checked.each
                            (\(Binding local name quantified value) now ->
                                freshened inner value now
                                    |> Tuple.mapFirst
                                        (Binding (Dict.get local inner |> Maybe.withDefault local) name quantified)
                            )
                            bindings
            in
            freshened inner body afterBindings |> Tuple.mapFirst (Let (Group isRecursive newBindings)) |> made

        Match subject tree branches ->
            let
                ( newBranches, after ) =
                    next |> Checked.each (freshBranch names) branches
            in
            freshened names subject after |> Tuple.mapFirst (\one -> Match one tree newBranches) |> made

        _ ->
            next
                |> Checked.each (freshened names) (Core.children form)
                |> Tuple.mapFirst (Core.withChildren form)
                |> made



-- THE NEW RULES


{-| One of the new rules: what stands around the place, over the arguments of the old rule and the items.
-}
finished : World -> Definition -> List Parameter -> Goal -> Definition
finished world root parameters ( env, goal ) =
    let
        anyItems =
            env.around
                |> List.filterMap
                    (\one ->
                        case one of
                            AnyOf parameter list ->
                                Just ( parameter, list )

                            _ ->
                                Nothing
                    )

        body =
            goal |> wrappedIn world env anyItems env.around

        needed =
            anyItems |> List.map Tuple.first |> List.filter (\one -> Inlining.isUsed one.local body)

        (Expr _ site _) =
            root.body

        all =
            parameters ++ needed
    in
    { root
        | body = Expr (Checked.arrows (List.map .kind all) Lemmas.boolType) site (Lambda all body)
    }


{-| What stands around, the nearest first, written around this. The first item of a list is one of its items, so where
it has a name, all that is said of the items is said of it too.
-}
wrappedIn : World -> Env -> List ( Parameter, Expr ) -> List Around -> Expr -> Expr
wrappedIn world env anyItems around inner =
    case around of
        [] ->
            inner

        one :: outer ->
            let
                firsts =
                    outer
                        |> List.filterMap
                            (\each ->
                                case each of
                                    FirstOf parameter list ->
                                        Just ( parameter, list )

                                    _ ->
                                        Nothing
                            )

                said items condition =
                    if isAboutLists world condition then
                        known world env items condition

                    else
                        Lemmas.truth (siteOf condition)
            in
            wrappedIn world env anyItems outer <|
                case one of
                    FirstOf parameter list ->
                        outer
                            |> List.filterMap
                                (\each ->
                                    case each of
                                        Where condition True ->
                                            Just (said [ ( parameter, list ) ] condition)

                                        _ ->
                                            Nothing
                                )
                            |> List.foldl onlyWhere inner

                    _ ->
                        wrapped world env (anyItems ++ firsts) one inner


onlyWhere : Expr -> Expr -> Expr
onlyWhere condition inner =
    if formOf condition == Constant (Bool True) then
        inner

    else
        Expr Lemmas.boolType (siteOf inner) (If condition inner (Lemmas.truth (siteOf inner)))


wrapped : World -> Env -> List ( Parameter, Expr ) -> Around -> Expr -> Expr
wrapped world env anyItems one inner =
    let
        site =
            siteOf inner

        make =
            Expr Lemmas.boolType site
    in
    case one of
        AnyOf _ _ ->
            inner

        FirstOf _ _ ->
            inner

        Bound parameter value ->
            letIn world env parameter value inner

        Where condition True ->
            inner |> onlyWhere (known world env anyItems condition)

        Where condition False ->
            if isAboutLists world condition then
                inner

            else
                make (If condition (Lemmas.truth site) inner)

        Inside subject tree branches index ->
            let
                branch at (Branch own _) =
                    Branch own
                        (if at == index then
                            inner

                         else
                            Lemmas.truth site
                        )
            in
            make (Match subject tree (List.indexedMap branch branches))


{-| Another name, a list and what is made with lists only stay when something still needs them. Another rule says that
they can be worked out.
-}
letIn : World -> Env -> Parameter -> Expr -> Expr -> Expr
letIn world env parameter value ((Expr kind site _) as inner) =
    let
        isLeftOut =
            isPlain value || isList parameter.kind || isBehind world env value
    in
    if isLeftOut && not (Inlining.isUsed parameter.local inner) then
        inner

    else
        Expr kind site (Let (Group False [ Binding parameter.local parameter.name [] value ]) inner)


{-| What a condition that is true says of these items. It can say less than the condition, never more.
-}
known : World -> Env -> List ( Parameter, Expr ) -> Expr -> Expr
known world env anyItems condition =
    let
        site =
            siteOf condition

        make =
            Expr Lemmas.boolType site

        inner =
            known world env anyItems
    in
    if not (isAboutLists world condition) then
        condition

    else
        case formOf condition of
            If first yes no ->
                if formOf no == Constant (Bool False) then
                    Lemmas.conjunction site (inner first) (inner yes)

                else if isAboutLists world first then
                    Lemmas.truth site

                else
                    make (If first (inner yes) (inner no))

            Let (Group False [ Binding local name [] value ]) body ->
                let
                    parameter =
                        Parameter local name (kindOf value)
                in
                letIn world env parameter value (known world (env |> bound parameter value) anyItems body)

            Match subject tree branches ->
                if isAboutLists world subject then
                    Lemmas.truth site

                else
                    branches
                        |> List.map (\(Branch own body) -> Branch own (inner body))
                        |> Match subject tree
                        |> make

            Apply _ _ ->
                case listCall env condition of
                    Just ( "all", [ test, list ] ) ->
                        anyItems
                            |> List.filter (Tuple.second >> isWithin env (resolved env list))
                            |> List.map
                                (\( parameter, _ ) ->
                                    applied env test (Expr parameter.kind site (Local parameter.local []))
                                )
                            |> List.foldl (Lemmas.conjunction site) (Lemmas.truth site)

                    Just _ ->
                        Lemmas.truth site

                    Nothing ->
                        case opened world env condition (locals world env condition) of
                            Just ( { within, body }, _ ) ->
                                within.around
                                    |> List.take (List.length within.around - List.length env.around)
                                    |> List.foldl (wrapped world within anyItems) (known world within anyItems body)

                            Nothing ->
                                Lemmas.truth site

            _ ->
                Lemmas.truth site


{-| Numbers that nothing else in one rule has: a condition is written out below another one, never beside it.
-}
locals : World -> Env -> Expr -> Int
locals _ env condition =
    env.around
        |> List.foldl
            (\one most ->
                case one of
                    Bound parameter value ->
                        Inlining.highest value (max parameter.local most)

                    AnyOf parameter _ ->
                        max parameter.local most

                    FirstOf parameter _ ->
                        max parameter.local most

                    Where item _ ->
                        Inlining.highest item most

                    Inside subject _ branches _ ->
                        branches
                            |> List.concatMap (\(Branch parameters _) -> List.map .local parameters)
                            |> List.foldl max (Inlining.highest subject most)
            )
            (Inlining.highest condition 8000000)
        |> (+) 1


{-| Whether two lists are the same one, whatever happens. Places in the source don't matter.
-}
isSame : Expr -> Expr -> Bool
isSame first second =
    case ( formOf first, formOf second ) of
        ( Local one _, Local other _ ) ->
            one == other

        ( Part one step, Part other otherStep ) ->
            step == otherStep && isSame one other

        _ ->
            False


{-| Whether a list is this one or a later part of it.
-}
isWithin : Env -> Expr -> Expr -> Bool
isWithin env whole list =
    isSame whole list
        || (case formOf list of
                Local local _ ->
                    Dict.get local env.rests |> Maybe.map (isWithin env whole) |> Maybe.withDefault False

                _ ->
                    False
           )


isPlain : Expr -> Bool
isPlain item =
    case formOf item of
        Local _ _ ->
            True

        Constant _ ->
            True

        Global _ _ ->
            isFunction (kindOf item)

        Lambda _ _ ->
            True

        Part target _ ->
            isPlain target

        _ ->
            False


isLambda : Expr -> Bool
isLambda item =
    case formOf item of
        Lambda _ _ ->
            True

        _ ->
            False


isFunction : Type -> Bool
isFunction kind =
    case kind of
        Checked.Function _ _ ->
            True

        _ ->
            False


isList : Type -> Bool
isList kind =
    case kind of
        Checked.Named name _ ->
            Lemmas.isListName name

        _ ->
            False


listOf : Type -> Type
listOf element =
    Checked.Named { home = { package = "elm/core@1.0.5", name = [ "List" ] }, name = "List" } [ element ]


elementOf : Type -> Type
elementOf kind =
    case kind of
        Checked.Named _ [ element ] ->
            element

        _ ->
            kind
