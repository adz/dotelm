module Proof.Facts exposing (facts, walks)

{-| Total predicates and functions that walk down one argument of a recursive definition.
-}

import Checked exposing (GlobalName, TypeName, typeName)
import Core
    exposing
        ( Branch(..)
        , Constant(..)
        , Definition
        , Expr(..)
        , Form(..)
        , Group(..)
        , Parameter
        , Place(..)
        , Tree(..)
        )
import Dict exposing (Dict)
import Proof.Lemmas exposing (..)
import Proof.Model as Model
import Set exposing (Set)



-- FACTS


type alias FactState =
    { descents : List (Set Int), recursive : Set TypeName }


walkList : (item -> state -> ( Bool, state )) -> List item -> state -> ( Bool, state )
walkList step items state =
    case items of
        [] ->
            ( True, state )

        item :: rest ->
            let
                ( ok, nextState ) =
                    step item state
            in
            if ok then
                walkList step rest nextState

            else
                ( False, nextState )


shrinkingIndices : List Parameter -> Dict Int Int -> List Expr -> Set Int
shrinkingIndices parameters parts arguments =
    arguments
        |> List.indexedMap Tuple.pair
        |> List.filterMap
            (\( index, argument ) ->
                case formOf argument of
                    Local local _ ->
                        if Dict.get local parts == Just index then
                            Just index

                        else
                            Nothing

                    _ ->
                        Nothing
            )
        |> Set.fromList


factBranchParts : Maybe Int -> List Parameter -> Dict Int Int -> Dict Int Int
factBranchParts origin branchParameters parts =
    case origin of
        Just index ->
            List.foldl (\parameter known -> Dict.insert parameter.local index known) parts branchParameters

        Nothing ->
            parts


walkFactBranches :
    (TypeName -> Set TypeName -> ( Bool, Set TypeName ))
    -> GlobalName
    -> List Parameter
    -> Dict Int Int
    -> Maybe Int
    -> List Branch
    -> FactState
    -> ( Bool, FactState )
walkFactBranches callee target parameters parts origin branches state =
    case branches of
        [] ->
            ( True, state )

        (Branch branchParameters branchBody) :: rest ->
            let
                branchParts =
                    factBranchParts origin branchParameters parts

                ( ok, nextState ) =
                    factWalk callee target parameters branchParts branchBody state
            in
            if ok then
                walkFactBranches callee target parameters parts origin rest nextState

            else
                ( False, nextState )


scalar : Expr -> Bool
scalar argument =
    isIntType (kindOf argument) || isBoolType (kindOf argument)


factComparison :
    (TypeName -> Set TypeName -> ( Bool, Set TypeName ))
    -> GlobalName
    -> List Parameter
    -> Dict Int Int
    -> List Expr
    -> FactState
    -> ( Bool, FactState )
factComparison callee target parameters parts arguments state =
    walkList
        (\argument nextState ->
            if scalar argument then
                if isPlain argument then
                    ( True, nextState )

                else
                    factWalk callee target parameters parts argument nextState

            else
                ( False, nextState )
        )
        arguments
        state


factApply :
    (TypeName -> Set TypeName -> ( Bool, Set TypeName ))
    -> GlobalName
    -> List Parameter
    -> Dict Int Int
    -> GlobalName
    -> List Expr
    -> FactState
    -> ( Bool, FactState )
factApply callee target parameters parts other arguments state =
    if isComparison other then
        factComparison callee target parameters parts arguments state

    else if other == target then
        if List.length arguments == List.length parameters && List.all isPlain arguments then
            ( True, { state | descents = shrinkingIndices parameters parts arguments :: state.descents } )

        else
            ( False, state )

    else if List.all isPlain arguments then
        let
            ( ok, recursiveNext ) =
                callee (typeName other) state.recursive
        in
        ( ok, { state | recursive = recursiveNext } )

    else
        ( False, state )


factWalk :
    (TypeName -> Set TypeName -> ( Bool, Set TypeName ))
    -> GlobalName
    -> List Parameter
    -> Dict Int Int
    -> Expr
    -> FactState
    -> ( Bool, FactState )
factWalk callee target parameters parts item state =
    case formOf item of
        Constant (Bool _) ->
            ( True, state )

        Constant (Number text) ->
            ( isIntegerText text, state )

        Local _ _ ->
            ( True, state )

        If condition whenTrue whenFalse ->
            walkList (factWalk callee target parameters parts) [ condition, whenTrue, whenFalse ] state

        Match subject _ branches ->
            case formOf subject of
                Local subjectLocal _ ->
                    let
                        origin =
                            case findIndex (\parameter -> parameter.local == subjectLocal) parameters of
                                Just index ->
                                    Just index

                                Nothing ->
                                    Dict.get subjectLocal parts
                    in
                    walkFactBranches callee target parameters parts origin branches state

                _ ->
                    ( False, state )

        Apply head arguments ->
            case formOf head of
                Global other _ ->
                    factApply callee target parameters parts other arguments state

                _ ->
                    ( False, state )

        _ ->
            ( False, state )


qualifies :
    Dict TypeName Definition
    -> Set TypeName
    -> Set TypeName
    -> Set TypeName
    -> TypeName
    -> ( Bool, Set TypeName )
qualifies definitions accepted visiting recursive name =
    if Set.member name visiting then
        ( False, recursive )

    else
        case Dict.get name definitions of
            Just definition ->
                qualifyDefinition definitions accepted visiting recursive name definition

            Nothing ->
                ( False, recursive )


qualifyDefinition :
    Dict TypeName Definition
    -> Set TypeName
    -> Set TypeName
    -> Set TypeName
    -> TypeName
    -> Definition
    -> ( Bool, Set TypeName )
qualifyDefinition definitions accepted visiting recursive name definition =
    case formOf definition.body of
        Lambda parameters body ->
            if not (isBoolType (kindOf body)) then
                ( False, recursive )

            else
                let
                    callee other recursiveNow =
                        if Set.member other accepted then
                            ( True, recursiveNow )

                        else
                            qualifies definitions accepted (Set.insert name visiting) recursiveNow other

                    ( ends, state ) =
                        factWalk callee
                            definition.name
                            parameters
                            Dict.empty
                            body
                            { descents = [], recursive = recursive }
                in
                finishQualifies name ends state

        _ ->
            ( False, recursive )


finishQualifies : TypeName -> Bool -> FactState -> ( Bool, Set TypeName )
finishQualifies name ends state =
    let
        hasDescent =
            not (List.isEmpty state.descents)

        holds =
            ends && (not hasDescent || not (Set.isEmpty (intersectionOf state.descents)))
    in
    if holds && hasDescent then
        ( holds, Set.insert name state.recursive )

    else
        ( holds, state.recursive )


facts : Dict TypeName Definition -> Set TypeName
facts definitions =
    let
        step name _ ( accepted, recursive ) =
            let
                ( ok, recursiveNext ) =
                    qualifies definitions accepted Set.empty recursive name
            in
            if ok then
                ( Set.insert name accepted, recursiveNext )

            else
                ( accepted, recursiveNext )
    in
    Dict.foldl step ( Set.empty, Set.empty ) definitions |> Tuple.second



-- WALKS


isPartIn : Tree -> Int -> Branch -> Parameter -> Bool
isPartIn tree branchIndex (Branch branchParameters _) parameter =
    let
        holds at subtree =
            case subtree of
                Leaf found places ->
                    if found /= branchIndex then
                        True

                    else
                        case itemAt places at of
                            Just SubjectPlace ->
                                False

                            _ ->
                                True

                Switch _ cases otherwise ->
                    List.all (\( _, child ) -> holds at child) cases
                        && (case otherwise of
                                Nothing ->
                                    True

                                Just child ->
                                    holds at child
                           )

                Stuck _ ->
                    True
    in
    case findIndex (\item -> item.local == parameter.local) branchParameters of
        Nothing ->
            True

        Just at ->
            holds at tree


walkSelfChildren : (Expr -> List (Set Int) -> List (Set Int)) -> List Expr -> List (Set Int) -> List (Set Int)
walkSelfChildren walk items found =
    List.foldl (\child acc -> walk child acc) found items


selfOrigin : Dict Int ( Int, Bool ) -> Expr -> Maybe ( Int, Bool )
selfOrigin known item =
    case formOf item of
        Local local _ ->
            Dict.get local known

        Part target _ ->
            selfOrigin known target |> Maybe.map (\( index, _ ) -> ( index, True ))

        _ ->
            Nothing


selfCandidateIndices : Dict Int ( Int, Bool ) -> List Expr -> Set Int
selfCandidateIndices known arguments =
    arguments
        |> List.indexedMap Tuple.pair
        |> List.filterMap
            (\( index, argument ) ->
                if selfOrigin known argument == Just ( index, True ) then
                    Just index

                else
                    Nothing
            )
        |> Set.fromList


selfWalkApply :
    GlobalName
    -> List Parameter
    -> Dict Int ( Int, Bool )
    -> Expr
    -> Expr
    -> List Expr
    -> List (Set Int)
    -> List (Set Int)
selfWalkApply name parameters known item head arguments found =
    case formOf head of
        Global other _ ->
            if other == name && List.length arguments == List.length parameters then
                let
                    decreasing =
                        selfCandidateIndices known arguments
                in
                walkSelfChildren (selfWalk name parameters known) arguments (decreasing :: found)

            else
                walkSelfChildren (selfWalk name parameters known) (Core.children (formOf item)) found

        _ ->
            walkSelfChildren (selfWalk name parameters known) (Core.children (formOf item)) found


selfWalkMatch :
    GlobalName
    -> List Parameter
    -> Dict Int ( Int, Bool )
    -> Expr
    -> Tree
    -> List Branch
    -> List (Set Int)
    -> List (Set Int)
selfWalkMatch name parameters known subject tree branches afterSubject =
    branches
        |> List.indexedMap Tuple.pair
        |> List.foldl
            (\( index, branch ) acc ->
                let
                    branchParameters =
                        case branch of
                            Branch parametersInside _ ->
                                parametersInside

                    nextKnown =
                        case selfOrigin known subject of
                            Just ( argument, isPart ) ->
                                List.foldl
                                    (\parameter knownMap ->
                                        Dict.insert parameter.local
                                            ( argument
                                            , isPart || isPartIn tree index branch parameter
                                            )
                                            knownMap
                                    )
                                    known
                                    branchParameters

                            Nothing ->
                                known

                    branchBody =
                        case branch of
                            Branch _ bodyInside ->
                                bodyInside
                in
                selfWalk name parameters nextKnown branchBody acc
            )
            afterSubject


selfWalk :
    GlobalName
    -> List Parameter
    -> Dict Int ( Int, Bool )
    -> Expr
    -> List (Set Int)
    -> List (Set Int)
selfWalk name parameters known item found =
    case formOf item of
        Apply head arguments ->
            selfWalkApply name parameters known item head arguments found

        Global other _ ->
            if other == name then
                Set.empty :: found

            else
                found

        Match subject tree branches ->
            selfWalkMatch name
                parameters
                known
                subject
                tree
                branches
                (selfWalk name parameters known subject found)

        _ ->
            walkSelfChildren (selfWalk name parameters known) (Core.children (formOf item)) found


selfCalls : GlobalName -> List Parameter -> Expr -> List (Set Int)
selfCalls name parameters body =
    selfWalk name
        parameters
        (parameters
            |> List.indexedMap (\index parameter -> ( parameter.local, ( index, False ) ))
            |> Dict.fromList
        )
        body
        []


givesValueByHead : (GlobalName -> Int -> Bool) -> Expr -> List Expr -> Bool
givesValueByHead isTotal head arguments =
    let
        below items =
            List.all (givesValue isTotal) items

        isScalar argument =
            isIntType (kindOf argument) || isBoolType (kindOf argument)
    in
    case formOf head of
        Constructor _ _ ->
            below arguments

        Global name _ ->
            if name.home.name == [ "List" ] && name.name == "cons" then
                below arguments

            else if isComparison name then
                List.all (\argument -> isScalar argument && givesValue isTotal argument) arguments

            else
                isTotal name (List.length arguments) && below arguments

        _ ->
            False


givesValue : (GlobalName -> Int -> Bool) -> Expr -> Bool
givesValue isTotal item =
    let
        below items =
            List.all (givesValue isTotal) items
    in
    case formOf item of
        Constant _ ->
            True

        Local _ _ ->
            True

        Constructor _ _ ->
            True

        Apply head arguments ->
            givesValueByHead isTotal head arguments

        Let (Group isRecursive _) _ ->
            if isRecursive then
                False

            else
                below (Core.children (formOf item))

        Core.Tuple _ ->
            below (Core.children (formOf item))

        ListOf _ ->
            below (Core.children (formOf item))

        Core.Record _ ->
            below (Core.children (formOf item))

        Update _ _ ->
            below (Core.children (formOf item))

        Part _ _ ->
            below (Core.children (formOf item))

        If _ _ _ ->
            below (Core.children (formOf item))

        Match _ _ _ ->
            below (Core.children (formOf item))

        _ ->
            False


argumentOf : GlobalName -> List Parameter -> Expr -> Maybe Int
argumentOf name parameters body =
    case selfCalls name parameters body of
        [] ->
            Nothing

        calls ->
            intersectionOf calls |> Set.toList |> List.head


isTotalWalk :
    Dict TypeName Definition
    -> Set TypeName
    -> TypeName
    -> Int
    -> Bool
isTotalWalk definitions visiting name count =
    if Set.member name visiting then
        False

    else
        case Dict.get name definitions of
            Just definition ->
                totalDefinition definitions visiting name count definition

            Nothing ->
                False


totalDefinition : Dict TypeName Definition -> Set TypeName -> TypeName -> Int -> Definition -> Bool
totalDefinition definitions visiting name count definition =
    case formOf definition.body of
        Lambda parameters body ->
            if List.length parameters /= count then
                False

            else
                let
                    calls =
                        selfCalls definition.name parameters body

                    isSmaller =
                        argumentOf definition.name parameters body /= Nothing

                    isDirect =
                        List.isEmpty calls

                    test other otherCount =
                        typeName other
                            == name
                            || isTotalWalk definitions (Set.insert name visiting) (typeName other) otherCount
                in
                (isSmaller || isDirect) && givesValue test body

        _ ->
            False


walks : Dict TypeName Definition -> Dict TypeName Model.Walk
walks definitions =
    definitions
        |> Dict.toList
        |> List.filterMap
            (\( name, definition ) ->
                case formOf definition.body of
                    Lambda parameters body ->
                        argumentOf definition.name parameters body
                            |> Maybe.map
                                (\argument ->
                                    ( name
                                    , { argument = argument
                                      , isTotal = isTotalWalk definitions Set.empty name (List.length parameters)
                                      }
                                    )
                                )

                    _ ->
                        Nothing
            )
        |> Dict.fromList
