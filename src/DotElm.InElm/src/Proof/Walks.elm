module Proof.Walks exposing (From(..), Walk, hasPromise, listOf, ofItself, owedIn, partsIn, promised)

{-| A promise of a function that calls itself on the rest of a list or on a part of a tree, or that folds a list. For
the smaller value the promise is taken to hold, and then one look at the function's body is enough. What a fold has made
so far comes from a shorter list too.

That is right only when the same argument gets smaller in each call that is trusted. So a walk is about one argument,
and other calls stay as they are, with nothing known of what they give.

-}

import Checked exposing (Type, typeName)
import Core
    exposing
        ( Binding(..)
        , Branch(..)
        , Definition
        , Expr(..)
        , Form(..)
        , Group(..)
        , Parameter
        , Place(..)
        , Step(..)
        , Tree
        )
import Dict exposing (Dict)
import Inlining
import Proof.Lemmas as Lemmas exposing (formOf, kindOf, siteOf)
import Set exposing (Set)


{-| The rule with the function's body in it. `given` has what the trusted calls give, any value for each, and the body
says by the name `promised` what is known of it.
-}
type alias Walk =
    { rule : Definition, given : List ( Parameter, Expr ), next : Int }


{-| The name of a value that is a promise, and not the program's own.
-}
promised : String
promised =
    "$promised"


hasPromise : Expr -> Bool
hasPromise item =
    case formOf item of
        Let (Group False [ Binding _ name _ _ ]) body ->
            name == promised || hasPromise body

        If _ yes no ->
            hasPromise yes || hasPromise no

        Match _ _ branches ->
            branches |> List.any (\(Branch _ body) -> hasPromise body)

        _ ->
            False


type alias World =
    { definitions : Dict Checked.TypeName Definition
    , recursive : Set Checked.TypeName
    , rename : Dict Int Int -> Expr -> Int -> ( Expr, Int )
    }


{-| `own` are the arguments that the rule is about, and `smaller` says which of them gets smaller, if any does.
-}
type alias Function =
    { item : Expr
    , own : List Expr
    , kind : Type
    , smaller : Maybe Int
    , promise : List Expr -> Expr -> Int -> ( Expr, Int )
    }


{-| `promises` has what is known where the walk is, and it is written around the nearest place that is always reached
together with the call.
-}
type alias State =
    { given : List ( Parameter, Expr ), promises : List Expr, next : Int }


ofItself : World -> Definition -> Int -> List Walk
ofItself world root next =
    case formOf root.body of
        Lambda parameters body ->
            walks world root parameters next (saidIn body) (within body)

        _ ->
            []


{-| What a rule says where all of its conditions are true.
-}
saidIn : Expr -> Expr
saidIn body =
    case formOf body of
        If _ check otherwise ->
            if formOf otherwise == Constant (Core.Bool True) then
                saidIn check

            else
                body

        _ ->
            body


{-| The same conditions around something else.
-}
within : Expr -> Expr -> Expr
within ((Expr kind site form) as body) check =
    case form of
        If condition before otherwise ->
            if formOf otherwise == Constant (Core.Bool True) then
                Expr kind site (If condition (within before check) otherwise)

            else
                check

        _ ->
            check


walks :
    World
    -> Definition
    -> List Parameter
    -> Int
    -> Expr
    -> (Expr -> Expr)
    -> List Walk
walks world root parameters next ((Expr checkKind checkSite _) as check) around =
    case asPromise check of
        Just { function, types, given, name, call, ensures } ->
            case Dict.get (typeName function) world.definitions of
                Just definition ->
                    let
                        ( written, afterWritten ) =
                            Inlining.writtenOut (siteOf call) definition types next
                    in
                    case formOf written of
                        Lambda own content ->
                            if List.length own /= List.length given then
                                []

                            else
                                let
                                    names =
                                        List.map2 (\one other -> ( one.local, other )) own given |> Dict.fromList

                                    ( body, afterBody ) =
                                        world.rename names content afterWritten

                                    walkOn smaller =
                                        let
                                            resultName =
                                                { local = name, name = "result", kind = kindOf call }

                                            promise =
                                                promiseFor world.rename given resultName ensures

                                            ( walked, state ) =
                                                { given = [], promises = [], next = afterBody }
                                                    |> scoped
                                                        { item = headOf call
                                                        , own = argumentsOf call
                                                        , kind = kindOf call
                                                        , smaller = smaller
                                                        , promise = promise
                                                        }
                                                        (smaller
                                                            |> Maybe.andThen (Lemmas.itemAt given)
                                                            |> Maybe.map (\whole -> Dict.singleton whole False)
                                                            |> Maybe.withDefault Dict.empty
                                                        )
                                                        body

                                            made =
                                                Expr checkKind
                                                    checkSite
                                                    (Let (Group False [ Binding name "result" [] walked ]) ensures)
                                        in
                                        if List.isEmpty state.given then
                                            Nothing

                                        else
                                            Just
                                                { rule =
                                                    { root
                                                        | body =
                                                            Expr (kindOf root.body)
                                                                (siteOf root.body)
                                                                (Lambda parameters (around made))
                                                    }
                                                , given = state.given
                                                , next = state.next
                                                }
                                in
                                if Set.member (typeName function) world.recursive then
                                    own
                                        |> List.indexedMap Tuple.pair
                                        |> List.filter (\( _, one ) -> isMadeOfParts one.kind)
                                        |> List.filterMap (Tuple.first >> Just >> walkOn)

                                else
                                    [ walkOn Nothing ] |> List.filterMap identity

                        _ ->
                            []

                _ ->
                    []

        Nothing ->
            []


{-| A rule that says something of what one call gives, for any arguments.
-}
asPromise :
    Expr
    ->
        Maybe
            { function : Checked.GlobalName
            , types : List Checked.Type
            , given : List Int
            , name : Int
            , call : Expr
            , ensures : Expr
            }
asPromise check =
    case formOf check of
        Let (Group False [ Binding name _ [] call ]) ensures ->
            case formOf call of
                Apply head arguments ->
                    case ( formOf head, arguments |> List.map localOf |> allOf ) of
                        ( Global function types, Just given ) ->
                            if Set.size (Set.fromList given) == List.length given then
                                Just
                                    { function = function
                                    , types = types
                                    , given = given
                                    , name = name
                                    , call = call
                                    , ensures = ensures
                                    }

                            else
                                Nothing

                        _ ->
                            Nothing

                _ ->
                    Nothing

        _ ->
            Nothing


headOf : Expr -> Expr
headOf item =
    case formOf item of
        Apply head _ ->
            head

        _ ->
            item


argumentsOf : Expr -> List Expr
argumentsOf item =
    case formOf item of
        Apply _ arguments ->
            arguments

        _ ->
            []


localOf : Expr -> Maybe Int
localOf item =
    case formOf item of
        Local local _ ->
            Just local

        _ ->
            Nothing


allOf : List (Maybe a) -> Maybe (List a)
allOf =
    List.foldr (Maybe.map2 (::)) (Just [])


{-| Whether a value of this type can have a smaller one of the same type in it.
-}
isMadeOfParts : Checked.Type -> Bool
isMadeOfParts kind =
    case kind of
        Checked.Named _ _ ->
            not (List.any (\test -> test kind) [ Lemmas.isIntType, Lemmas.isBoolType, isText ])

        _ ->
            False


isText : Checked.Type -> Bool
isText kind =
    case kind of
        Checked.Named name _ ->
            Lemmas.isStringName name

        _ ->
            False


isListKind : Checked.Type -> Bool
isListKind kind =
    case kind of
        Checked.Named name _ ->
            Lemmas.isListName name

        _ ->
            False


{-| The promise about another call: the same words, with other arguments and another result.
-}
promiseFor :
    (Dict Int Int -> Expr -> Int -> ( Expr, Int ))
    -> List Int
    -> Parameter
    -> Expr
    -> List Expr
    -> Expr
    -> Int
    -> ( Expr, Int )
promiseFor rename given resultName ensures arguments result next =
    let
        olds =
            given ++ [ resultName.local ]

        news =
            olds |> List.indexedMap (\index _ -> next + index)

        ( renamed, after ) =
            rename (List.map2 Tuple.pair olds news |> Dict.fromList) ensures (next + List.length olds)

        letIn ( local, value ) ((Expr kind site _) as inner) =
            Expr kind site (Let (Group False [ Binding local "argument" [] value ]) inner)
    in
    ( List.map2 Tuple.pair news (arguments ++ [ result ]) |> List.foldr letIn renamed, after )



-- THE BODY


{-| The names in sight that stand for the whole argument (`False`) or for a part of it (`True`). A value never has
itself as a part, however deep, so going from parts to their parts ends.
-}
type alias Known =
    Dict Int Bool


{-| A place that may not be reached. What is known of the calls in it is said around it, and no further out: there the
function may not have been given what it requires.
-}
scoped : Function -> Known -> Expr -> State -> ( Expr, State )
scoped function known item state =
    let
        ( (Expr kind site _) as made, after ) =
            inside function known item { state | promises = [] }

        around promise inner =
            Expr kind
                site
                (Let (Group False [ Binding -2 promised [] promise ]) inner)
    in
    ( after.promises |> List.foldl around made, { after | promises = state.promises } )


inside : Function -> Known -> Expr -> State -> ( Expr, State )
inside function known ((Expr kind site form) as item) state =
    case form of
        Apply head arguments ->
            if formOf head == formOf function.item then
                let
                    ( given, after ) =
                        state |> Checked.each (inside function known) arguments
                in
                if isSmaller function known arguments then
                    after |> trusted function item given

                else
                    ( Expr kind site (Apply head given), after )

            else
                case ( isLazy head, arguments, foldOf item ) of
                    ( _, _, Just fold ) ->
                        if kind == function.kind then
                            state |> folded function item fold

                        else
                            state |> parts function known item

                    ( True, [ first, second ], _ ) ->
                        let
                            ( before, afterFirst ) =
                                state |> inside function known first

                            ( last, afterSecond ) =
                                afterFirst |> scoped function known second
                        in
                        ( Expr kind site (Apply head [ before, last ]), afterSecond )

                    _ ->
                        state |> parts function known item

        -- It can be called any number of times, with something else each time.
        Lambda _ _ ->
            ( item, state )

        If condition yes no ->
            let
                ( first, afterFirst ) =
                    state |> inside function known condition

                ( second, afterSecond ) =
                    afterFirst |> scoped function known yes

                ( third, afterThird ) =
                    afterSecond |> scoped function known no
            in
            ( Expr kind site (If first second third), afterThird )

        Let (Group False [ Binding local name [] value ]) body ->
            let
                ( first, afterFirst ) =
                    state |> inside function known value

                inBody =
                    sizeOf known value
                        |> Maybe.map (\isPart -> Dict.insert local isPart known)
                        |> Maybe.withDefault known

                ( second, afterSecond ) =
                    afterFirst |> scoped function inBody body
            in
            ( Expr kind site (Let (Group False [ Binding local name [] first ]) second), afterSecond )

        Let _ _ ->
            ( item, state )

        Match subject tree branches ->
            let
                ( first, afterFirst ) =
                    state |> inside function known subject

                inBranch ( index, Branch parameters body ) now =
                    now
                        |> scoped function
                            (known |> withParts subject tree index parameters)
                            body
                        |> Tuple.mapFirst (Branch parameters)

                ( rest, afterRest ) =
                    afterFirst |> Checked.each inBranch (List.indexedMap Tuple.pair branches)
            in
            ( Expr kind site (Match first tree rest), afterRest )

        _ ->
            state |> parts function known item


parts : Function -> Known -> Expr -> State -> ( Expr, State )
parts function known (Expr kind site form) state =
    state
        |> Checked.each (inside function known) (Core.children form)
        |> Tuple.mapFirst (Core.withChildren form >> Expr kind site)


isLazy : Expr -> Bool
isLazy head =
    case formOf head of
        Global name _ ->
            List.member name.name [ "and", "or" ]

        _ ->
            False


isSmaller : Function -> Known -> List Expr -> Bool
isSmaller function known arguments =
    List.length arguments
        == List.length function.own
        && (function.smaller
                |> Maybe.andThen (Lemmas.itemAt arguments)
                |> Maybe.andThen (sizeOf known)
                |> Maybe.withDefault False
           )


{-| Whether this is a part of the argument (`True`) or all of it (`False`), if it is either.
-}
sizeOf : Known -> Expr -> Maybe Bool
sizeOf known item =
    case formOf item of
        Local local _ ->
            Dict.get local known

        Part target _ ->
            sizeOf known target |> Maybe.map (always True)

        _ ->
            Nothing


type alias Fold =
    { name : Checked.GlobalName, step : Expr, start : Expr, list : Expr }


{-| A whole call of `List.foldl` or `List.foldr`.
-}
foldOf : Expr -> Maybe Fold
foldOf item =
    let
        ( head, arguments ) =
            allArguments item []
    in
    case ( formOf head, arguments ) of
        ( Global name _, [ step, start, list ] ) ->
            if Lemmas.isListName { name | name = "List" } && List.member name.name [ "foldl", "foldr" ] then
                Just { name = name, step = step, start = start, list = list }

            else
                Nothing

        _ ->
            Nothing


allArguments : Expr -> List Expr -> ( Expr, List Expr )
allArguments item following =
    case formOf item of
        Apply head arguments ->
            allArguments head (arguments ++ following)

        _ ->
            ( item, following )


{-| What is promised of the end may only be used after the rest was shown: a promise that nothing can keep would
otherwise show itself.

Where the start keeps the promise, and so does each step from any value that keeps it, the end of the fold is any
value that keeps it. Otherwise it is what the fold gives.

-}
folded : Function -> Expr -> Fold -> State -> ( Expr, State )
folded function item { name, step, start, list } state =
    let
        site =
            siteOf item

        bool =
            Expr Lemmas.boolType site

        any label at kind =
            { local = at, name = label, kind = kind }

        soFar =
            any "soFar" state.next function.kind

        one =
            any "item" (state.next + 1) (elementOf (kindOf list))

        value parameter =
            Expr parameter.kind site (Local parameter.local [])

        ( startKeeps, afterStart ) =
            function.promise function.own start (state.next + 2)

        ( isKept, afterKept ) =
            function.promise function.own (value soFar) afterStart

        ( stepKeeps, afterStep ) =
            function.promise function.own (Expr function.kind site (Apply step [ value one, value soFar ])) afterKept

        eachStep =
            Expr (Checked.Function one.kind Lemmas.boolType)
                site
                (Lambda [ one ] (bool (Let (Group False [ Binding -2 promised [] isKept ]) stepKeeps)))

        allKeep =
            Expr (Checked.Function eachStepKind (Checked.Function (kindOf list) Lemmas.boolType))
                site
                (Global { name | name = "all" } [ one.kind ])

        eachStepKind =
            Checked.Function one.kind Lemmas.boolType

        condition =
            Lemmas.conjunction site startKeeps (bool (Apply allKeep [ eachStep, list ]))

        end =
            any "folded" afterStep function.kind

        ( endKeeps, after ) =
            function.promise function.own (value end) (afterStep + 1)

        result =
            bool (Local owedLocal [])
    in
    ( Expr function.kind
        site
        (If (bool (Let (Group False [ Binding owedLocal "owed" [] condition ]) result))
            (Expr function.kind site (Let (Group False [ Binding -2 promised [] endKeeps ]) (value end)))
            item
        )
    , { state | given = ( soFar, item ) :: ( end, item ) :: state.given, next = after }
    )


owedLocal : Int
owedLocal =
    -3


{-| What has to be shown, where a choice stands for a fold. Then only what follows it has to be looked at.
-}
owedIn : Expr -> Maybe Expr
owedIn condition =
    case formOf condition of
        Let (Group False [ Binding local _ [] value ]) _ ->
            if local == owedLocal then
                Just value

            else
                Nothing

        _ ->
            Nothing


elementOf : Type -> Type
elementOf kind =
    case kind of
        Checked.Named _ [ element ] ->
            element

        _ ->
            kind


trusted : Function -> Expr -> List Expr -> State -> ( Expr, State )
trusted function call given state =
    let
        parameter =
            { local = state.next, name = "given", kind = kindOf call }

        result =
            Expr parameter.kind (siteOf call) (Local parameter.local [])

        ( promise, after ) =
            function.promise given result (state.next + 1)
    in
    ( result
    , { given = ( parameter, call ) :: state.given, promises = promise :: state.promises, next = after }
    )


{-| The names of a branch that have something from the argument are known too.
-}
withParts : Expr -> Tree -> Int -> List Parameter -> Known -> Known
withParts subject tree index parameters known =
    let
        add ( parameter, place ) found =
            sizeAt known subject place
                |> Maybe.map (\isPart -> Dict.insert parameter.local isPart found)
                |> Maybe.withDefault found
    in
    case leavesOf index tree of
        places :: others ->
            if List.all ((==) places) others then
                List.map2 Tuple.pair parameters places |> List.foldl add known

            else
                known

        [] ->
            known


sizeAt : Known -> Expr -> Place -> Maybe Bool
sizeAt known subject place =
    case ( place, formOf subject ) of
        ( SubjectPlace, _ ) ->
            sizeOf known subject

        ( PartPlace SubjectPlace (Item index) _, Tuple items ) ->
            Lemmas.itemAt items index |> Maybe.andThen (sizeOf known)

        ( PartPlace before _ _, _ ) ->
            sizeAt known subject before |> Maybe.map (always True)



-- LISTS THAT ARE TAKEN APART


{-| What a name has from a list.
-}
type From
    = ItemOf Expr
    | RestOf Expr
    | AllOf Expr


listOf : From -> Expr
listOf from =
    case from of
        ItemOf list ->
            list

        RestOf list ->
            list

        AllOf list ->
            list


{-| The names in a branch that have something from a list.
-}
partsIn : Expr -> Tree -> Int -> List Parameter -> List ( Parameter, From )
partsIn subject tree index parameters =
    case leavesOf index tree of
        places :: others ->
            if List.all ((==) places) others then
                List.map2 (partOf subject) parameters places |> List.filterMap identity

            else
                []

        [] ->
            []


leavesOf : Int -> Tree -> List (List Place)
leavesOf index tree =
    case tree of
        Core.Leaf at places ->
            if at == index then
                [ places ]

            else
                []

        Core.Switch _ tests otherwise ->
            (tests |> List.concatMap (Tuple.second >> leavesOf index))
                ++ (otherwise |> Maybe.map (leavesOf index) |> Maybe.withDefault [])

        Core.Stuck _ ->
            []


partOf : Expr -> Parameter -> Place -> Maybe ( Parameter, From )
partOf subject parameter place =
    case place of
        PartPlace before Head _ ->
            listAt subject before |> Maybe.map (ItemOf >> Tuple.pair parameter)

        PartPlace before Tail _ ->
            listAt subject before |> Maybe.map (RestOf >> Tuple.pair parameter)

        _ ->
            if isListKind parameter.kind then
                listAt subject place |> Maybe.map (AllOf >> Tuple.pair parameter)

            else
                Nothing


{-| The list that this place is a later part of, or all of.
-}
listAt : Expr -> Place -> Maybe Expr
listAt subject place =
    case place of
        SubjectPlace ->
            Just subject

        PartPlace before Tail _ ->
            listAt subject before

        PartPlace SubjectPlace (Item index) _ ->
            case formOf subject of
                Tuple items ->
                    Lemmas.itemAt items index

                _ ->
                    Nothing

        _ ->
            Nothing
