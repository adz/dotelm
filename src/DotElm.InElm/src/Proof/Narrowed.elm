module Proof.Narrowed exposing
    ( Difference
    , Known
    , Part
    , difference
    , isSpeaking
    , known
    , partAbout
    , partFor
    , partOf
    )

{-| The part of a program that a change in it can matter to.

The search for missing rules tries many small changes. A change can only make a difference to the functions that use
what was changed, and to the rules about those. So everything else is left out before a change is proved and compared,
and the work for one change does not grow with the program.

-}

import Checked exposing (Type(..), TypeName, typeName)
import Core exposing (Definition, Expr(..), Module, TypeDefinition)
import Dict exposing (Dict)
import Proof.Model exposing (Modules)
import Set exposing (Set)
import Types


{-| What has to be known of the unchanged program, found once.
-}
type alias Known =
    { own : Set Key
    , modules : Modules
    , definitions : Dict TypeName Definition
    , uses : Dict TypeName (Set TypeName)
    , users : Dict TypeName (Set TypeName)

    -- The own types that a type is made of, itself among them.
    , parts : Dict TypeName (Set TypeName)

    -- The functions with a result of a type. A rule about a type that hides its constructors needs them for samples.
    , makers : Dict TypeName (Set TypeName)

    -- The rules that say something about a function. They can help to prove what it promises.
    , rules : Dict TypeName (Set TypeName)

    -- What the rules of types use. They hold for every value of a type, so they stay.
    , invariants : Set TypeName

    -- The functions with a condition, and those that use one of them.
    , bound : Set TypeName
    , isCheck : Key -> Bool
    , isCompared : Definition -> Bool
    }


type alias Key =
    ( String, List String )


type alias Part =
    { original : Modules, changed : Modules }


{-| `isCompared` says of a function whether samples can show that it gives something else.
-}
known : (Key -> Bool) -> (Definition -> Bool) -> Set Key -> Modules -> Known
known isCheck isCompared own modules =
    let
        owners =
            own |> Set.toList |> List.filterMap (\key -> Dict.get key modules)

        definitions =
            List.concatMap definitionsOf owners

        uses =
            owners |> List.concatMap usesIn |> Dict.fromList

        types =
            List.concatMap .types owners

        users =
            uses |> Dict.toList |> turned

        withCondition =
            owners |> List.concatMap .conditions |> List.map (.function >> typeName) |> Set.fromList

        hasPromises =
            List.any (\{ conditions, invariants } -> not (List.isEmpty conditions && List.isEmpty invariants)) owners
    in
    { own = own
    , modules = modules
    , definitions = definitions |> List.map (\definition -> ( typeName definition.name, definition )) |> Dict.fromList
    , uses = uses
    , users = users
    , parts = partsOf types
    , makers =
        definitions
            |> List.map (\{ name, body } -> ( typeName name, resultOf body |> named |> Set.filter (isOwn own) ))
            |> turned
    , rules =
        if hasPromises then
            owners
                |> List.filter (\{ home } -> isCheck ( home.package, home.name ))
                |> List.concatMap usesIn
                |> turned

        else
            Dict.empty
    , invariants =
        owners |> List.concatMap .invariants |> List.map (.definition >> .body >> references) |> union
    , bound = Set.union withCondition (nextOf users withCondition)
    , isCheck = isCheck
    , isCompared = isCompared
    }


definitionsOf : Module -> List Definition
definitionsOf owner =
    List.concatMap Tuple.second owner.definitions


{-| What each function uses, in its conditions too.
-}
usesIn : Module -> List ( TypeName, Set TypeName )
usesIn owner =
    let
        inConditions =
            owner.conditions
                |> List.map (\{ function, predicate } -> ( typeName function, references predicate ))
                |> List.foldl joined Dict.empty
    in
    definitionsOf owner
        |> List.map
            (\{ name, body } ->
                ( typeName name
                , Dict.get (typeName name) inConditions
                    |> Maybe.withDefault Set.empty
                    |> Set.union (references body)
                )
            )


references : Expr -> Set TypeName
references expression =
    addReferences expression Set.empty


addReferences : Expr -> Set TypeName -> Set TypeName
addReferences (Expr _ _ form) found =
    case form of
        Core.Global name _ ->
            Set.insert (typeName name) found

        _ ->
            Core.children form |> List.foldl addReferences found


joined : ( comparable, Set comparable1 ) -> Dict comparable (Set comparable1) -> Dict comparable (Set comparable1)
joined ( key, items ) =
    Dict.update key (Maybe.map (Set.union items) >> Maybe.withDefault items >> Just)


turned : List ( comparable, Set comparable1 ) -> Dict comparable1 (Set comparable)
turned pairs =
    let
        one ( name, items ) found =
            Set.foldl
                (\item -> Dict.update item (Maybe.withDefault Set.empty >> Set.insert name >> Just))
                found
                items
    in
    List.foldl one Dict.empty pairs


union : List (Set comparable) -> Set comparable
union =
    List.foldl Set.union Set.empty


isOwn : Set Key -> TypeName -> Bool
isOwn own ( home, _ ) =
    Set.member home own



-- TYPES


named : Type -> Set TypeName
named kind =
    case kind of
        Named name given ->
            given |> List.map named |> union |> Set.insert (typeName name)

        Function argument result ->
            Set.union (named argument) (named result)

        Tuple items ->
            items |> List.map named |> union

        Record fields _ ->
            fields |> Dict.values |> List.map named |> union

        _ ->
            Set.empty


partsOf : List TypeDefinition -> Dict TypeName (Set TypeName)
partsOf types =
    let
        direct =
            types
                |> List.map
                    (\{ name, cases } ->
                        ( typeName name, cases |> List.concatMap Tuple.second |> List.map named |> union )
                    )
                |> Dict.fromList
    in
    direct |> Dict.map (\name _ -> reached direct (Set.singleton name) |> Set.filter (\part -> Dict.member part direct))


resultOf : Expr -> Type
resultOf (Expr kind _ _) =
    Types.split kind |> Tuple.second


argumentsOf : Expr -> List Type
argumentsOf (Expr kind _ _) =
    Types.split kind |> Tuple.first



-- THE PART


{-| All that is reached from the start, the start itself too.
-}
reached : Dict comparable (Set comparable) -> Set comparable -> Set comparable
reached steps =
    reachedBy (setAt steps)


reachedBy : (comparable -> Set comparable) -> Set comparable -> Set comparable
reachedBy step start =
    let
        go waiting found =
            case waiting of
                [] ->
                    found

                name :: rest ->
                    let
                        fresh =
                            step name
                                |> Set.filter (\next -> not (Set.member next found))
                    in
                    go (Set.foldl (::) rest fresh) (Set.foldl Set.insert found fresh)
    in
    go (Set.toList start) start


{-| What a change in some modules can matter to. `names` has the functions that are not the same, and `affected` those
that use one of them too. `uses` is what each function uses, before or after.
-}
type alias Difference =
    { names : Set TypeName
    , affected : Set TypeName
    , uses : Dict TypeName (Set TypeName)
    }


{-| `Nothing` when it could matter to all of the program: another type, or something that the rule of a type uses.
-}
difference : Known -> Set Key -> Modules -> Maybe Difference
difference before touched after =
    let
        differing =
            touched |> Set.toList |> List.map (differences before after)

        names =
            differing |> List.filterMap identity |> union

        affected =
            reached before.users names
    in
    if
        List.member Nothing differing
            || not (Set.isEmpty (Set.intersect affected before.invariants))
    then
        Nothing

    else
        Just
            { names = names
            , affected = affected

            -- A change can make a function use something else.
            , uses = Set.foldl (\name -> joined ( name, usedAfter after name )) before.uses names
            }


{-| The part of the program before and after a change in these modules. `Nothing` when that is all of it.
-}
partFor : Known -> Set Key -> Modules -> Maybe Part
partFor before touched after =
    let
        part { names, affected, uses } =
            let
                kept =
                    withHelpers before uses (starts before names affected)
            in
            { original = only before.own kept before.modules, changed = only before.own kept after }
    in
    difference before touched after |> Maybe.map part


{-| What is needed of the changed program to prove anew what is said of these functions. The answers are those that the
whole program would give, so every promise that they rest on has its own helpers here.
-}
partAbout : Known -> Difference -> Modules -> Set TypeName -> Modules
partAbout before { names, uses } after wanted =
    let
        addTyped name found =
            definitionIn after name
                |> Maybe.map (\definition -> Dict.insert name definition found)
                |> Maybe.withDefault found

        now =
            { before | definitions = Set.foldl addTyped before.definitions names }

        grown start =
            let
                kept =
                    withHelpers now uses start

                more =
                    kept
                        |> Set.filter (isSpeaking before)
                        |> Set.union start
            in
            if Set.size more == Set.size start then
                kept

            else
                grown more
    in
    only before.own (grown wanted) after


{-| These functions of the changed program with all that they use.
-}
partOf : Known -> Difference -> Modules -> Set TypeName -> Modules
partOf before { uses } after wanted =
    only before.own (reached uses wanted) after


{-| Whether something may be said of this function: it is in the rules, or has or uses a condition.
-}
isSpeaking : Known -> TypeName -> Bool
isSpeaking before name =
    before.isCheck (Tuple.first name) || Set.member name before.bound


definitionIn : Modules -> TypeName -> Maybe Definition
definitionIn modules ( home, name ) =
    Dict.get home modules
        |> Maybe.map (definitionsOf >> List.filter (\definition -> typeName definition.name == ( home, name )))
        |> Maybe.andThen List.head


{-| The names of the functions in a module that are not the same any more.
-}
differences : Known -> Modules -> Key -> Maybe (Set TypeName)
differences before after key =
    case ( Dict.get key before.modules, Dict.get key after ) of
        ( Just old, Just new ) ->
            let
                bodies owner =
                    definitionsOf owner
                        |> List.map (\{ name, body } -> ( typeName name, unplaced body ))
                        |> Dict.fromList

                newBodies =
                    bodies new

                conditions owner =
                    owner.conditions
                        |> List.map
                            (\{ function, number, predicate } ->
                                ( typeName function, number, unplaced predicate )
                            )

                isSame name body =
                    Dict.get name newBodies == Just body

                oldBodies =
                    bodies old

                added =
                    newBodies |> Dict.keys |> List.filter (\name -> not (Dict.member name oldBodies))

                changedConditions =
                    List.map2 Tuple.pair (conditions old) (conditions new)
                        |> List.filter (\( one, other ) -> one /= other)
                        |> List.map (\( ( name, _, _ ), _ ) -> name)
            in
            if
                old.types
                    /= new.types
                    || List.length old.conditions
                    /= List.length new.conditions
                    || List.map (.definition >> .body >> unplaced) old.invariants
                    /= List.map (.definition >> .body >> unplaced) new.invariants
            then
                Nothing

            else
                oldBodies
                    |> Dict.filter (\name body -> not (isSame name body))
                    |> Dict.keys
                    |> List.append (changedConditions ++ added)
                    |> Set.fromList
                    |> Just

        _ ->
            Nothing


unplaced : Expr -> Expr
unplaced (Expr kind _ form) =
    Expr kind 0 (Core.withChildren form (Core.children form |> List.map unplaced))


usedAfter : Modules -> TypeName -> Set TypeName
usedAfter after ( home, name ) =
    Dict.get home after
        |> Maybe.map (usesIn >> List.filter (Tuple.first >> (==) ( home, name )) >> List.map Tuple.second >> union)
        |> Maybe.withDefault Set.empty


{-| Those of the affected functions that have something to say about the change: the rules, the functions with
conditions and the nearest ones that can be compared. A program's `main` is affected by nearly every change, and it
uses all of the program. Where types have rules, every affected function can break one.
-}
starts : Known -> Set TypeName -> Set TypeName -> Set TypeName
starts before names affected =
    let
        isCompared name =
            Dict.get name before.definitions |> Maybe.map before.isCompared |> Maybe.withDefault False

        upwards name =
            if isCompared name then
                Set.empty

            else
                setAt before.users name
    in
    if Set.isEmpty before.invariants then
        affected
            |> Set.filter (isSpeaking before)
            |> Set.union (reachedBy upwards names |> Set.filter isCompared)
            |> Set.union names

    else
        affected


{-| Also what these functions use, what makes samples for their arguments, and the rules that can help to prove them.
Those have needs of their own.
-}
withHelpers : Known -> Dict TypeName (Set TypeName) -> Set TypeName -> Set TypeName
withHelpers before uses affected =
    let
        -- A proof takes a rule along when the function that it is about is in the promise itself.
        helping =
            Set.union affected (nextOf uses affected)
                |> Set.filter (isOwn before.own)
                |> nextOf before.rules

        making sampled =
            sampled
                |> Set.toList
                |> List.filterMap (\name -> Dict.get name before.definitions)
                |> List.concatMap (.body >> argumentsOf)
                |> List.map named
                |> union
                |> nextOf before.parts
                |> nextOf before.makers

        withMakers sampled =
            let
                more =
                    Set.union sampled (making sampled)
            in
            if Set.size more == Set.size sampled then
                sampled

            else
                withMakers more
    in
    withMakers (Set.union affected helping)
        |> Set.union before.invariants
        |> reached uses


setAt : Dict comparable (Set comparable1) -> comparable -> Set comparable1
setAt sets name =
    Dict.get name sets |> Maybe.withDefault Set.empty


{-| All that these lead to in one step.
-}
nextOf : Dict comparable (Set comparable1) -> Set comparable -> Set comparable1
nextOf steps names =
    Set.foldl (\name others -> Set.union (setAt steps name) others) Set.empty names


{-| Libraries stay whole: what the compiler adds to a program uses them by name.
-}
only : Set Key -> Set TypeName -> Modules -> Modules
only own kept =
    let
        inGroup ( isRecursive, members ) =
            case members |> List.filter (\{ name } -> Set.member (typeName name) kept) of
                [] ->
                    Nothing

                left ->
                    Just ( isRecursive, left )
    in
    Dict.map
        (\key owner ->
            if Set.member key own then
                { owner
                    | definitions = List.filterMap inGroup owner.definitions
                    , conditions =
                        owner.conditions
                            |> List.filter (\{ function } -> Set.member (typeName function) kept)
                }

            else
                owner
        )
