module Marks exposing (isChange, isFixed, isMarkable, run)

{-| Lets a finished program change a value where it is when nobody else can see it, for every type in the same way.

Each value has a mark for "somebody else may have this too". It is set when a value gets a second holder and never
cleared, and a value without it has one holder at most. A holder is a local that is still needed or a part of another
value. So whoever has the last name of a value without a mark may write into it.

A value is handed over to who uses it last. Who only looks at it is lent it, and lending needs no mark: else a look into
an array would make the next change of it a copy. What is lent is marked where somebody keeps it. The parts of a value
with a mark may be shared as well, so they get one when they are taken out of it.

-}

import Checked exposing (Type(..), TypeName, typeName)
import Core exposing (Case, Parameter, Place(..), Step(..), Test(..), Tree(..))
import Dict exposing (Dict)
import Flat exposing (Code(..), Given, Method, Op(..))
import Graph
import Set exposing (Set)
import Specialised


getItem : String
getItem =
    "Elm.Kernel.JsArray.unsafeGet"


setItem : String
setItem =
    "Elm.Kernel.JsArray.unsafeSet"


{-| Library functions with a second version in .NET, which writes into an array without a mark.
-}
isChange : String -> Bool
isChange view =
    view == setItem || view == "Elm.Kernel.JsArray.push"


{-| Library functions that write into an array, or that hand a state from one call to the next. They keep nothing
else of what they get.
-}
takesOver : String -> Bool
takesOver view =
    isChange view
        || List.member view
            [ "Elm.Kernel.List.foldl", "Elm.Kernel.List.foldReversed", "Elm.Kernel.List.foldRange" ]


{-| Whether the library function gives something that can have a part of what it got.
-}
keepsItems : String -> Type -> Bool
keepsItems view kind =
    isMarkable kind && view /= "Elm.Kernel.Utils.compare"


{-| Whether the code gives the same value each time and names nothing. Not a record, as that may be changed.
-}
isFixed : Code -> Bool
isFixed (Code _ _ op) =
    case op of
        Constant _ ->
            True

        Flat.Case _ items ->
            List.all isFixed items

        Flat.Tuple items ->
            List.all isFixed items

        ListOf items ->
            List.all isFixed items

        _ ->
            False


{-| Whether values of the type can have a mark. Those without one never change.
-}
isMarkable : Type -> Bool
isMarkable kind =
    let
        isCore name names =
            String.startsWith "elm/core@" name.home.package && List.member name.name names
    in
    case kind of
        Named name [] ->
            not (isCore name [ "Int", "Float", "Bool", "Char", "String" ])

        Named name [ _ ] ->
            -- Its items are marked when they are taken out.
            not (isCore name [ "List" ])

        Function _ _ ->
            False

        Checked.Tuple [] ->
            False

        _ ->
            True


kindOf : Code -> Type
kindOf (Code kind _ _) =
    kind


opOf : Code -> Op
opOf (Code _ _ op) =
    op



-- WHAT CODE NAMES AND MAKES


{-| The locals that the code names, with those found before.
-}
mentions : Dict Int Method -> Code -> Set Int -> Set Int
mentions methods =
    let
        captured id found =
            Dict.get id methods
                |> Maybe.map .captures
                |> Maybe.withDefault []
                |> List.foldl (.local >> Set.insert) found

        visit code found =
            case opOf code of
                Local local ->
                    Set.insert local found

                Reuse local _ _ ->
                    Set.insert local found

                SharedIf local _ ->
                    Set.insert local found

                Call id _ _ ->
                    captured id found

                Closure id _ ->
                    captured id found

                Value id _ ->
                    captured id found

                _ ->
                    found
    in
    Flat.fold visit


{-| The local that has the value of which this reads a part, or which this is.
-}
rootOf : Code -> Maybe Int
rootOf code =
    case opOf code of
        Local local ->
            Just local

        Part target _ ->
            rootOf target

        External view _ [ _, array ] ->
            if view == getItem then
                rootOf array

            else
                Nothing

        _ ->
            Nothing


{-| The local that this takes a field or an item of an array from.
-}
takenFrom : Code -> Maybe Int
takenFrom code =
    case opOf code of
        Part (Code _ _ (Local local)) (Label _) ->
            Just local

        External view _ [ Code _ _ (Local _), Code _ _ (Local local) ] ->
            if view == getItem then
                Just local

            else
                Nothing

        _ ->
            Nothing


{-| The constructor whose values lead to each branch, for branches that have one such constructor.
-}
constructorsOf : Tree -> Dict Int Case
constructorsOf tree =
    let
        add branch over found =
            if List.member over found then
                found

            else
                over :: found

        visit over inner found =
            case inner of
                Leaf branch _ ->
                    Dict.update branch (Maybe.withDefault [] >> add branch over >> Just) found

                Switch place cases otherwise ->
                    let
                        after =
                            cases
                                |> List.foldl
                                    (\( test, one ) ->
                                        case ( place, test ) of
                                            ( SubjectPlace, CaseTest constructor ) ->
                                                visit (Just constructor) one

                                            _ ->
                                                visit over one
                                    )
                                    found
                    in
                    otherwise |> Maybe.map (\one -> visit over one after) |> Maybe.withDefault after

                Stuck _ ->
                    found

        only branch all found =
            case all of
                [ Just constructor ] ->
                    Dict.insert branch constructor found

                _ ->
                    found
    in
    visit Nothing tree Dict.empty |> Dict.foldl only Dict.empty


{-| The place that each parameter of a branch is read from, when it is the same one in all leaves.
-}
placesIn : Tree -> Dict Int (List (Maybe Place))
placesIn tree =
    let
        same one place =
            if one == Just place then
                one

            else
                Nothing

        visit inner found =
            case inner of
                Leaf branch places ->
                    case Dict.get branch found of
                        Just earlier ->
                            Dict.insert branch (List.map2 same earlier places) found

                        Nothing ->
                            Dict.insert branch (List.map Just places) found

                Switch _ cases otherwise ->
                    cases
                        |> List.foldl (Tuple.second >> visit) found
                        |> (\after -> otherwise |> Maybe.map (\one -> visit one after) |> Maybe.withDefault after)

                Stuck _ ->
                    found
    in
    visit tree Dict.empty


makes : Type -> Case -> Code -> Bool
makes kind constructor code =
    let
        visit one found =
            found || isMade kind constructor one
    in
    Flat.fold visit code False


{-| Whether this itself is a value of the constructor that has to be built each time.
-}
isMade : Type -> Case -> Code -> Bool
isMade kind constructor code =
    case opOf code of
        Flat.Case made (_ :: _) ->
            made == constructor && kindOf code == kind && not (isFixed code)

        _ ->
            False


{-| The constructors that methods make values of, themselves or in what they call, with the types of those.
-}
type alias Makers =
    Dict Int (Dict ( TypeName, Int ) (List Type))


keyOf : Case -> ( TypeName, Int )
keyOf { owner, index } =
    ( typeName owner, index )


makersIn : List Method -> Makers
makersIn methods =
    let
        isAgain code found =
            found
                || (case opOf code of
                        Again _ ->
                            True

                        _ ->
                            False
                   )

        add constructor kind found =
            let
                before =
                    Dict.get constructor found |> Maybe.withDefault []
            in
            if List.member kind before then
                found

            else
                Dict.insert constructor (before ++ [ kind ]) found

        own code (( made, calls ) as found) =
            case opOf code of
                Flat.Case constructor (_ :: _) ->
                    if isFixed code then
                        found

                    else
                        ( add (keyOf constructor) (kindOf code) made, calls )

                Call id given _ ->
                    if List.member ( id, given ) calls then
                        found

                    else
                        ( made, ( id, given ) :: calls )

                _ ->
                    found

        able =
            methods
                |> List.filter (\method -> not (Flat.fold isAgain method.body False))
                |> List.map (\method -> ( method.id, Flat.fold own method.body ( Dict.empty, [] ) ))

        callers =
            able
                |> List.foldl
                    (\( id, ( _, calls ) ) found ->
                        calls
                            |> List.foldl
                                (\( called, _ ) -> Dict.update called (Maybe.withDefault [] >> (::) id >> Just))
                                found
                    )
                    Dict.empty

        isEndless =
            isGrowing (able |> List.map (Tuple.mapSecond (Tuple.second >> List.map Tuple.first)))

        known =
            able
                |> List.map
                    (\( id, ( made, calls ) ) -> ( id, ( made, calls |> List.filter (isEndless id >> not) ) ))
                |> Dict.fromList

        grown all id =
            case Dict.get id known of
                Just ( made, calls ) ->
                    calls |> List.foldl (from all) made

                Nothing ->
                    Dict.empty

        from all ( called, given ) made =
            Dict.get called all
                |> Maybe.withDefault Dict.empty
                |> Dict.foldl
                    (\constructor kinds found ->
                        kinds |> List.foldl (\kind -> add constructor (Flat.substitute given kind)) found
                    )
                    made

        size =
            Dict.foldl (\_ kinds -> (+) (List.length kinds)) 0

        settle waiting all =
            let
                ( after, again ) =
                    waiting
                        |> Set.foldl
                            (\id ( before, later ) ->
                                let
                                    made =
                                        grown before id
                                in
                                if Just (size made) == Maybe.map size (Dict.get id before) then
                                    ( before, later )

                                else
                                    ( Dict.insert id made before
                                    , Dict.get id callers |> Maybe.withDefault [] |> List.foldl Set.insert later
                                    )
                            )
                            ( all, Set.empty )
            in
            if Set.isEmpty again then
                after

            else
                settle again after
    in
    settle (Set.fromList (List.map Tuple.first able)) Dict.empty


{-| Whether a call is among functions that call each other, and gives a type with a type variable inside it. Such calls
can ask for larger types without end. Each function comes with those that it calls.
-}
isGrowing : List ( Int, List Int ) -> Int -> ( Int, Given ) -> Bool
isGrowing calls =
    let
        places =
            calls |> List.indexedMap (\place ( id, _ ) -> ( id, place )) |> Dict.fromList

        circles =
            calls
                |> List.map (Tuple.second >> List.filterMap (\called -> Dict.get called places))
                |> Graph.components
                |> List.indexedMap (\number members -> members |> List.map (\place -> ( place, number )))
                |> List.concat
                |> Dict.fromList

        circleOf id =
            places |> Dict.get id |> Maybe.andThen (\place -> Dict.get place circles)

        isLarger kind =
            case kind of
                Variable _ ->
                    False

                Checked.Record fields (Just _) ->
                    not (Dict.isEmpty fields)

                _ ->
                    not (Specialised.isClosed kind)
    in
    \id ( called, given ) -> circleOf id == circleOf called && List.any isLarger (Dict.values given)


{-| Whether each way through the code builds a value of the constructor, in a call of another method at the latest. The
answers for methods are remembered in `known`. A method that calls itself is not sure to come to an end that builds one.
-}
isSure : Env -> Case -> Code -> Dict Int Bool -> ( Bool, Dict Int Bool )
isSure env constructor code known =
    let
        sure =
            isSure env constructor

        anyOf items before =
            case items of
                [] ->
                    ( False, before )

                item :: rest ->
                    sure item before |> orElse (anyOf rest)

        every items before =
            case items of
                [] ->
                    ( True, before )

                item :: rest ->
                    case sure item before of
                        ( True, after ) ->
                            every rest after

                        found ->
                            found
    in
    case opOf code of
        Flat.Case made (_ :: rest) ->
            if made == constructor && not (isFixed code) then
                ( True, known )

            else
                anyOf rest known

        Call id _ items ->
            isMaker env constructor id known |> orElse (anyOf items)

        If condition yes no ->
            sure condition known |> orElse (every [ yes, no ])

        Let _ value body ->
            anyOf [ value, body ] known

        Match subject _ branches ->
            sure subject known |> orElse (every (List.map Tuple.second branches))

        _ ->
            ( False, known )


orElse : (known -> ( Bool, known )) -> ( Bool, known ) -> ( Bool, known )
orElse other ( found, known ) =
    if found then
        ( True, known )

    else
        other known


isMaker : Env -> Case -> Int -> Dict Int Bool -> ( Bool, Dict Int Bool )
isMaker env constructor id known =
    case ( Dict.get id known, Dict.get id env.methods ) of
        ( Just found, _ ) ->
            ( found, known )

        ( Nothing, Just method ) ->
            let
                isOne =
                    Dict.get id env.makers |> Maybe.map (Dict.member (keyOf constructor)) |> Maybe.withDefault False

                ( found, after ) =
                    if isOne then
                        isSure env constructor method.body (Dict.insert id False known)

                    else
                        ( False, known )
            in
            ( found, Dict.insert id found after )

        _ ->
            ( False, known )


{-| Whether each way through the code builds a value of the constructor itself, and not in what it calls.
-}
buildsItself : Case -> Type -> Code -> Bool
buildsItself constructor kind code =
    let
        builds =
            buildsItself constructor kind
    in
    isMade kind constructor code
        || (case opOf code of
                Flat.Case _ items ->
                    List.any builds items

                Flat.Tuple items ->
                    List.any builds items

                External _ _ items ->
                    List.any builds items

                Call _ _ items ->
                    List.any builds items

                If condition yes no ->
                    builds condition || (builds yes && builds no)

                Let _ value body ->
                    builds value || builds body

                Match subject _ branches ->
                    builds subject || List.all (Tuple.second >> builds) branches

                _ ->
                    False
           )



-- WHO KEEPS WHAT


{-| The parameters that each method keeps, gives away or can change.
-}
type alias Owned =
    Dict Int (Set Int)


ownedOf : Owned -> Int -> Set Int
ownedOf owned id =
    Dict.get id owned |> Maybe.withDefault Set.empty


{-| With each item whether it is given for a parameter that the method keeps.
-}
kept : Owned -> Method -> List item -> List ( Bool, item )
kept owned method items =
    let
        own =
            ownedOf owned method.id
    in
    List.map2 (\parameter item -> ( Set.member parameter.local own, item )) method.parameters items


{-| Whether a match can do more with a value that is handed to it: one of its branches builds the same again, or has a
part of the same type among what it keeps. That may be changed there, as in `balance (insert key left) right`.
-}
isWorthHaving : Type -> Tree -> List ( List Parameter, Code ) -> Set Int -> Bool
isWorthHaving kind tree branches keeps =
    let
        constructors =
            constructorsOf tree

        isRebuilt index ( _, body ) =
            Dict.get index constructors |> Maybe.map (\one -> makes kind one body) |> Maybe.withDefault False

        isMovedOn ( parameters, _ ) =
            List.any (\one -> Set.member one.local keeps && one.kind == kind) parameters
    in
    List.any isMovedOn branches || List.member True (List.indexedMap isRebuilt branches)


{-| The locals whose values the code keeps, gives away or can change, with those found before.
-}
taken : Dict Int Method -> Owned -> Method -> Code -> Set Int -> Set Int
taken methods owned current =
    let
        all items found =
            List.foldl own found items

        given items =
            \found ->
                items
                    |> List.foldl
                        (\( isKept, item ) ->
                            if isKept then
                                own item

                            else
                                look item
                        )
                        found

        own code found =
            case opOf code of
                Local local ->
                    Set.insert local found

                Constant _ ->
                    found

                Value _ _ ->
                    found

                Closure _ _ ->
                    found

                Part _ _ ->
                    look code found

                External view _ items ->
                    if view /= getItem && keepsItems view (kindOf code) then
                        all items found

                    else
                        List.foldl look found items

                Call id _ items ->
                    case Dict.get id methods of
                        Just method ->
                            given (kept owned method items) found

                        Nothing ->
                            all items found

                Again items ->
                    given (kept owned current items) found

                Let parameter value body ->
                    let
                        after =
                            own body found
                    in
                    if not (Set.member parameter.local after) then
                        look value after

                    else
                        case opOf value of
                            Part ((Code _ _ (Local _)) as whole) (Core.Argument _ _) ->
                                -- What a type with one constructor has in it moves on. A record is mostly read.
                                if isMarkable (kindOf value) then
                                    own whole after

                                else
                                    own value after

                            _ ->
                                own value after

                Match subject tree branches ->
                    let
                        after =
                            branches |> List.foldl (Tuple.second >> own) found
                    in
                    if isWorthHaving (kindOf subject) tree branches after then
                        own subject after

                    else
                        look subject after

                _ ->
                    all (Flat.children code) found

        -- Reading a part keeps nothing. Anything else is worked out first.
        look code found =
            case opOf code of
                Local _ ->
                    found

                Part target _ ->
                    look target found

                External view _ items ->
                    if view == getItem then
                        List.foldl look found items

                    else
                        own code found

                _ ->
                    own code found
    in
    own


ownedIn : List Method -> Dict Int Method -> Owned
ownedIn methods known =
    let
        called method =
            Flat.fold
                (\code ->
                    case opOf code of
                        Call id _ _ ->
                            Set.insert id

                        Again _ ->
                            Set.insert method.id

                        _ ->
                            identity
                )
                method.body
                Set.empty

        withCaller method =
            Set.foldl (\id -> Dict.update id (Maybe.withDefault [] >> (::) method.id >> Just))

        callers =
            methods
                |> List.map (\method -> ( method, called method ))
                |> List.foldl (\( method, ids ) found -> withCaller method found ids) Dict.empty

        look owned id =
            case Dict.get id known of
                Just method ->
                    let
                        found =
                            taken known owned method method.body Set.empty

                        own =
                            method.parameters
                                |> List.filter (\one -> Set.member one.local found && isMarkable one.kind)
                                |> List.map .local
                                |> Set.fromList
                    in
                    if own == ownedOf owned id then
                        Nothing

                    else
                        Just ( id, own )

                Nothing ->
                    Nothing

        settle waiting owned =
            let
                changed =
                    waiting |> List.map (look owned) |> List.filterMap identity

                after =
                    changed |> List.foldl (\( id, own ) -> Dict.insert id own) owned

                again =
                    changed
                        |> List.concatMap (\( id, _ ) -> Dict.get id callers |> Maybe.withDefault [])
                        |> Set.fromList
            in
            if Set.isEmpty again then
                after

            else
                settle (Set.toList again) after
    in
    settle (List.map .id methods) Dict.empty


{-| Whether all that the code does with the value is to write over this part of it, or to read others.
-}
isOnlyOverwritten : Dict Int Method -> Int -> Code -> List Code -> Bool
isOnlyOverwritten methods local part codes =
    let
        isIt code =
            opOf code == Local local

        isCaptured id =
            Dict.get id methods
                |> Maybe.map (.captures >> List.any (\one -> one.local == local))
                |> Maybe.withDefault False

        inside code =
            List.all isFine (Flat.children code)

        isFine code =
            case opOf code of
                Update target fields ->
                    case opOf part of
                        Part _ (Label name) ->
                            if isIt target then
                                List.any (Tuple.first >> (==) name) fields
                                    && List.all (Tuple.second >> isFine) fields

                            else
                                inside code

                        _ ->
                            inside code

                Part target step ->
                    case opOf part of
                        Part _ own ->
                            if isIt target then
                                step /= own

                            else
                                inside code

                        _ ->
                            inside code

                External view _ [ index, item, target ] ->
                    case opOf part of
                        External _ _ [ own, _ ] ->
                            if view == setItem && isIt target then
                                opOf index == opOf own && rootOf index /= Just local && isFine item

                            else
                                inside code

                        _ ->
                            inside code

                Local found ->
                    found /= local

                Call id _ _ ->
                    not (isCaptured id) && inside code

                Closure id _ ->
                    not (isCaptured id)

                Value id _ ->
                    not (isCaptured id)

                _ ->
                    inside code
    in
    List.all isFine codes



-- MARKING


{-| A value has this local as its holder, or a match took it out of a local's value, and then it is a holder once nobody
needs that one. Or somebody else is: a local here, or whoever called.
-}
type Holding
    = Own
    | PartOf Int Place
    | Lent (Maybe Int)


type alias Around =
    { holdings : Dict Int Holding, later : Set Int }


{-| A node that nobody needs any more, whose place another one can get.
-}
type alias Spare =
    { local : Int, constructor : Case, kind : Type }


{-| A version of a method that gets an old node too.
-}
type alias Version =
    { id : Int, constructor : Case, kind : Type }


{-| `keeps` has the locals of the method that somebody keeps. Each is bound once, so this holds for every part of it.
Locals below `lowest` are made up here.
-}
type alias Env =
    { methods : Dict Int Method
    , owned : Owned
    , makers : Makers
    , lowest : Int
    , highest : Int
    , current : Method
    , keeps : Set Int
    }


{-| `gone` has the locals that gave their value away on the way here. Their parts have another holder since then.
`waiting` has the versions without their code yet, the newest first.
-}
type alias Numbers more =
    { more | versions : Dict Int (List Version), waiting : List ( Int, Method, Spare ), lastId : Int }


type alias State =
    Numbers { last : Int, spares : List Spare, gone : Set Int, inheriting : Set Int }


{-| The program with marks.
-}
run : List Method -> List Method
run methods =
    let
        known =
            methods |> List.map (\method -> ( method.id, method )) |> Dict.fromList

        lowest =
            lowestIn methods

        highest =
            List.foldl (.id >> max) 0 methods

        env method =
            { methods = known
            , owned = owned
            , makers = makers
            , lowest = lowest
            , highest = highest
            , current = method
            , keeps = Set.empty
            }

        owned =
            ownedIn methods known

        makers =
            makersIn methods

        version ( id, method, spare ) =
            marked (env method) (Just ( id, spare ))

        versions round ({ numbers, done } as before) =
            if List.isEmpty round then
                List.concat (List.reverse done)

            else
                let
                    ( asked, after ) =
                        round |> List.foldl withNumbers ( [], numbers )
                in
                versions (List.reverse after.waiting |> List.map version)
                    { numbers = { after | waiting = [] }
                    , done = List.map2 renumbered (List.reverse asked) round :: before.done
                    }
    in
    versions (methods |> List.map (\method -> marked (env method) Nothing))
        { numbers = { versions = Dict.empty, waiting = [], lastId = highest }, done = [] }


{-| Each method is done by itself, so it has numbers of its own for the versions that it asks for. Here they get those
that they have in the program. A version that several methods ask for is one.
-}
withNumbers : ( Method, Numbers {} ) -> ( List (Dict Int Int), Numbers {} ) -> ( List (Dict Int Int), Numbers {} )
withNumbers ( _, { waiting } ) ( all, before ) =
    let
        one ( own, original, spare ) ( found, numbers ) =
            withVersion original spare numbers |> Tuple.mapFirst (\id -> Dict.insert own id found)
    in
    waiting |> List.foldr one ( Dict.empty, before ) |> Tuple.mapFirst (\found -> found :: all)


renumbered : Dict Int Int -> ( Method, Numbers {} ) -> Method
renumbered numbers ( method, _ ) =
    let
        change (Code kind site op) =
            Flat.mapChildren change
                (Code kind
                    site
                    (case op of
                        Call id given items ->
                            Call (Dict.get id numbers |> Maybe.withDefault id) given items

                        _ ->
                            op
                    )
                )
    in
    if Dict.isEmpty numbers then
        method

    else
        { method | body = change method.body }


{-| The lowest number of a local. Earlier steps made some up too, and those of this step must not be the same.
-}
lowestIn : List Method -> Int
lowestIn methods =
    let
        see parameters lowest =
            List.foldl (.local >> min) lowest parameters

        visit code =
            case opOf code of
                Let parameter _ _ ->
                    see [ parameter ]

                Match _ _ branches ->
                    \lowest -> List.foldl (Tuple.first >> see) lowest branches

                _ ->
                    identity
    in
    methods
        |> List.map (\method -> 0 |> see method.captures |> see method.parameters |> Flat.fold visit method.body)
        |> List.foldl min 0


{-| The method, or its version with this number, which gets an old node too.
-}
marked : Env -> Maybe ( Int, Spare ) -> ( Method, Numbers {} )
marked before version =
    let
        method =
            before.current

        env =
            { before | keeps = taken before.methods before.owned method method.body Set.empty }

        own =
            ownedOf env.owned method.id

        holdingOf { local } =
            if Set.member local own then
                Own

            else
                Lent Nothing

        holdings =
            (List.map (\one -> ( one.local, Lent Nothing )) method.captures
                ++ List.map (\one -> ( one.local, holdingOf one )) method.parameters
            )
                |> Dict.fromList

        ( body, after ) =
            ownCode env
                { holdings = holdings, later = Set.empty }
                method.body
                { versions = Dict.empty
                , waiting = []
                , lastId = env.highest

                -- The one below `lowest` is what a version gets.
                , last = env.lowest - 1
                , spares = version |> Maybe.map (Tuple.second >> List.singleton) |> Maybe.withDefault []
                , gone = Set.empty
                , inheriting = Set.empty
                }

        ( id, name, parameters ) =
            case version of
                Just ( number, { local, kind } ) ->
                    ( number
                    , method.name ++ "." ++ String.fromInt number
                    , method.parameters ++ [ { local = local, name = "value", kind = kind } ]
                    )

                Nothing ->
                    ( method.id, method.name, method.parameters )
    in
    ( { method
        | id = id
        , name = name
        , parameters = parameters
        , isTop = method.isTop && version == Nothing
        , delayed = method.delayed && version == Nothing
        , body = body
        , inheriting = after.inheriting
        , isMarked = True
      }
    , { versions = after.versions, waiting = after.waiting, lastId = after.lastId }
    )


fresh : Type -> State -> ( Parameter, State )
fresh kind state =
    ( { local = state.last - 1, name = "value", kind = kind }, { state | last = state.last - 1 } )


{-| The local and those that its value is a part of.
-}
above : Around -> Int -> List Int
above around local =
    case Dict.get local around.holdings of
        Just (PartOf whole _) ->
            local :: above around whole

        _ ->
            [ local ]


isInside : Place -> Place -> Bool
isInside outer place =
    (place == outer)
        || (case place of
                PartPlace whole _ _ ->
                    isInside outer whole

                SubjectPlace ->
                    False
           )


{-| Whether the value of the other local is, has or is in that of these: a local and those that it is part of.
-}
touches : Around -> List Int -> Int -> Bool
touches around those other =
    List.member other those
        || (case Dict.get other around.holdings of
                Just (Lent (Just from)) ->
                    touches around those from

                Just (PartOf whole place) ->
                    let
                        sibling local =
                            case Dict.get local around.holdings of
                                Just (PartOf from own) ->
                                    if from == whole then
                                        Just own

                                    else
                                        Nothing

                                _ ->
                                    Nothing
                    in
                    case List.filterMap sibling those of
                        [] ->
                            touches around those whole

                        siblings ->
                            List.any (\own -> isInside own place || isInside place own) siblings

                _ ->
                    False
           )


isHeld : State -> Around -> Int -> Bool
isHeld state around local =
    case Dict.get local around.holdings of
        Just Own ->
            not (Set.member local state.gone)

        Just (PartOf _ _) ->
            not (Set.member local state.gone)

        _ ->
            False


isLast : State -> Around -> Int -> Bool
isLast state around local =
    let
        those =
            above around local

        isOwn =
            (List.reverse those |> List.head |> Maybe.andThen (\one -> Dict.get one around.holdings)) == Just Own
    in
    isOwn
        && not (List.any (\one -> Set.member one state.gone) those)
        && not (some (touches around those) around.later)


some : (Int -> Bool) -> Set Int -> Bool
some isSo =
    Set.foldl (\one found -> found || isSo one) False


isAlias : Around -> Int -> Int -> Bool
isAlias around local other =
    case Dict.get other around.holdings of
        Just (Lent (Just from)) ->
            from == local || isAlias around local from

        Just (PartOf from SubjectPlace) ->
            from == local || isAlias around local from

        _ ->
            False


isUnused : Around -> Set Int -> Spare -> Bool
isUnused around used spare =
    not (used |> some (\other -> other == spare.local || isAlias around spare.local other))


{-| A second name of a value goes with the first.
-}
give : Around -> Int -> State -> State
give around local state =
    let
        after =
            { state
                | gone = Set.insert local state.gone
                , spares = state.spares |> List.filter (\one -> one.local /= local)
            }
    in
    case Dict.get local around.holdings of
        Just (PartOf whole SubjectPlace) ->
            give around whole after

        _ ->
            after


needing : Env -> List Code -> Around -> Around
needing env codes around =
    { around | later = codes |> List.foldl (mentions env.methods) around.later }


holding : List Parameter -> Holding -> Around -> Around
holding parameters how around =
    { around | holdings = parameters |> List.foldl (\one -> Dict.insert one.local how) around.holdings }


shared : Code -> Code
shared ((Code kind site _) as code) =
    if isMarkable kind then
        Code kind site (Shared code)

    else
        code


{-| The items of one expression from the left. What one of them lends is needed until all are there. A local that is
handed over goes when the others are worked out, so they may still look at it: `Node left (height left)`.
-}
itemsOf : Env -> Around -> List ( Bool, Code ) -> State -> ( List Code, State )
itemsOf env around items state =
    let
        isHandedOver ( isOwn, item ) =
            isOwn
                && (case opOf item of
                        Local _ ->
                            True

                        _ ->
                            False
                   )

        isLent ( isOwn, item ) =
            not isOwn && rootOf item /= Nothing

        chosen isChosen =
            List.filter isChosen >> List.map Tuple.second

        handedOver =
            chosen isHandedOver items

        lent =
            chosen isLent items

        -- An item that is worked out later may still look at what an earlier one was lent.
        lentBefore =
            List.reverse items
                |> neededAfter env (isHandedOver >> not) isLent { around | later = Set.empty }
                |> List.reverse

        first ( ( isOwn, item ) as one, needed, lentSoFar ) ( made, before ) =
            if isHandedOver one then
                ( Nothing :: made, before )

            else
                let
                    inside =
                        { around | later = Set.union lentSoFar needed }
                in
                (if isOwn then
                    ownCode env inside item before

                 else
                    lookAt env inside item before
                )
                    |> Tuple.mapFirst (\code -> Just code :: made)

        second ( ( _, item ), needed, found ) ( made, before ) =
            case found of
                Just code ->
                    ( code :: made, before )

                Nothing ->
                    ownCode env { around | later = needed } item before
                        |> Tuple.mapFirst (\code -> code :: made)

        ( firsts, after ) =
            List.map3 (\one needed lentSoFar -> ( one, needed, lentSoFar ))
                items
                (neededAfter env (isHandedOver >> not) (isHandedOver >> not) (needing env handedOver around) items)
                lentBefore
                |> List.foldl first ( [], state )
    in
    List.map3 (\one needed found -> ( one, needed, found ))
        items
        (neededAfter env isHandedOver isHandedOver (needing env lent around) items)
        (List.reverse firsts)
        |> List.foldl second ( [], after )
        |> Tuple.mapFirst List.reverse


{-| For each item that is asked for, what is still needed after it: by the code around, and by the later items that
are chosen. The others get something that is not right. This goes through each item at most once, because a list can
have thousands, and only when an earlier one asks, because operators nest thousands deep in the first.
-}
neededAfter :
    Env
    -> (( Bool, Code ) -> Bool)
    -> (( Bool, Code ) -> Bool)
    -> Around
    -> List ( Bool, Code )
    -> List (Set Int)
neededAfter env isAsked isChosen around items =
    let
        before one ( found, neededLater, waiting ) =
            let
                needed =
                    if isAsked one then
                        waiting |> List.foldl (mentions env.methods) neededLater

                    else
                        neededLater

                stillWaiting =
                    if isAsked one then
                        []

                    else
                        waiting
            in
            ( needed :: found
            , needed
            , if isChosen one then
                Tuple.second one :: stillWaiting

              else
                stillWaiting
            )

        ( all, _, _ ) =
            items |> List.foldr before ( [], around.later, [] )
    in
    all


ownItems : Env -> Around -> List Code -> State -> ( List Code, State )
ownItems env around items =
    itemsOf env around (List.map (Tuple.pair True) items)


{-| One of these runs, so each can use the same old nodes.
-}
branchesOf : Env -> List ( Maybe Spare, Around, Code ) -> State -> ( List Code, State )
branchesOf env bodies state =
    let
        branch ( spare, around, body ) ( made, left, before ) =
            let
                ( code, after ) =
                    ownCode env
                        around
                        body
                        { before
                            | spares = Maybe.withDefault state.spares (Maybe.map (\one -> one :: state.spares) spare)
                            , gone = state.gone
                        }

                rest =
                    after.spares |> List.filter (\one -> Just one /= spare)
            in
            ( code :: made
            , { spares =
                    case left.spares of
                        Nothing ->
                            Just rest

                        Just earlier ->
                            Just (List.filter (\one -> List.member one rest) earlier)
              , gone = Set.union left.gone after.gone
              }
            , after
            )

        ( codes, all, last ) =
            bodies |> List.foldl branch ( [], { spares = Nothing, gone = state.gone }, state )
    in
    ( List.reverse codes, { last | spares = Maybe.withDefault state.spares all.spares, gone = all.gone } )


{-| The code for someone who does not keep its value.
-}
lookAt : Env -> Around -> Code -> State -> ( Code, State )
lookAt env around ((Code kind site op) as code) state =
    case op of
        Local _ ->
            ( code, state )

        Part target step ->
            lookAt env around target state |> Tuple.mapFirst (\one -> Code kind site (Part one step))

        External view types items ->
            if view == getItem then
                itemsOf env around (List.map (Tuple.pair False) items) state
                    |> Tuple.mapFirst (External view types >> Code kind site)

            else
                ownCode env around code state

        _ ->
            ownCode env around code state


{-| The code for someone who becomes the holder of its value.
-}
ownCode : Env -> Around -> Code -> State -> ( Code, State )
ownCode env around ((Code kind site op) as code) state =
    let
        here =
            Tuple.mapFirst (Code kind site)

        items build all =
            ownItems env around all state |> Tuple.mapFirst build |> here

        unlessFixed build all =
            if List.isEmpty all then
                ( code, state )

            else if isFixed code then
                ( shared code, state )

            else
                build all
    in
    case op of
        Constant _ ->
            ( code, state )

        Local local ->
            if not (isMarkable kind) then
                ( code, state )

            else if isLast state around local then
                ( code, give around local state )

            else
                ( shared code, give around local state )

        Part _ _ ->
            lookAt env around code state |> Tuple.mapFirst shared

        Value _ _ ->
            ( shared code, state )

        Closure id given ->
            closure env around ( id, given ) code state

        Call id given all ->
            call env around code id given all state

        Again all ->
            itemsOf env around (kept env.owned env.current all) state |> Tuple.mapFirst Again |> here

        External view types all ->
            if view == getItem then
                lookAt env around code state |> Tuple.mapFirst shared

            else if takesOver view then
                items (External view types) all

            else
                let
                    keeps =
                        keepsItems view kind

                    ( made, after ) =
                        itemsOf env around (List.map (Tuple.pair keeps) all) state
                            |> Tuple.mapFirst (External view types)
                            |> here
                in
                ( if keeps then
                    shared made

                  else
                    made
                , after
                )

        Flat.Case constructor all ->
            all |> unlessFixed (\_ -> caseOf env around code constructor all state)

        Flat.Tuple all ->
            if isFixed code then
                ( shared code, state )

            else
                items Flat.Tuple all

        ListOf all ->
            all |> unlessFixed (items ListOf)

        Flat.Record fields ->
            List.map Tuple.second fields
                |> items (List.map2 (\( name, _ ) item -> ( name, item )) fields >> Flat.Record)

        Update target fields ->
            update env around code target fields state

        Apply head all ->
            items
                (\made ->
                    case made of
                        first :: rest ->
                            Apply first rest

                        [] ->
                            Impossible "a call has lost its function"
                )
                (head :: all)

        Negate item ->
            ownCode env around item state |> Tuple.mapFirst Negate |> here

        If condition yes no ->
            let
                ( first, after ) =
                    ownCode env (needing env [ yes, no ] around) condition state
            in
            branchesOf env [ ( Nothing, around, yes ), ( Nothing, around, no ) ] after
                |> Tuple.mapFirst
                    (\made ->
                        case made of
                            [ one, other ] ->
                                If first one other

                            _ ->
                                Impossible "a choice has lost a branch"
                    )
                |> here

        Let parameter value body ->
            let_ env around code parameter value body state

        Match subject tree branches ->
            match env around code { subject = subject, tree = tree, branches = branches } state

        _ ->
            ( Code kind site (Impossible "a program is marked once"), state )


closure : Env -> Around -> ( Int, Given ) -> Code -> State -> ( Code, State )
closure env around ( id, given ) ((Code kind site _) as code) state =
    let
        captures =
            Dict.get id env.methods
                |> Maybe.map .captures
                |> Maybe.withDefault []
                |> List.map (Flat.retypedParameter (Flat.substitute given))
                |> List.filter (.kind >> isMarkable)
    in
    ( if List.isEmpty captures then
        code

      else
        Code kind site (Sharing captures code)
    , captures |> List.foldl (.local >> give around) state
    )


let_ : Env -> Around -> Code -> Parameter -> Code -> Code -> State -> ( Code, State )
let_ env around (Code kind site _) parameter value body state =
    let
        made how ( first, after ) =
            ownCode env (holding [ parameter ] how around) body after
                |> Tuple.mapFirst (Let parameter first >> Code kind site)

        inside =
            needing env [ body ] around

        isPath =
            rootOf value /= Nothing

        keeps =
            if parameter.local < env.lowest then
                taken env.methods env.owned env.current body Set.empty

            else
                env.keeps

        sharedIf local =
            Code (kindOf value) (siteOf value) (SharedIf local value)

        otherwise _ =
            case opOf value of
                Part (Code _ _ (Local local)) step ->
                    if isHeld state around local then
                        ( sharedIf local, state )
                            |> made (PartOf local (PartPlace SubjectPlace step (kindOf value)))

                    else
                        beforeBuilding env inside value body state |> made Own

                _ ->
                    beforeBuilding env inside value body state |> made Own
    in
    if not (isMarkable parameter.kind) then
        ownCode env inside value state |> made (Lent Nothing)

    else if isPath && not (Set.member parameter.local keeps) then
        lookAt env inside value state |> made (Lent (rootOf value))

    else
        case takenFrom value of
            Just local ->
                -- The part leaves the value, as something else is written in its place or nobody looks at it again.
                if isLast state around local && isOnlyOverwritten env.methods local value [ body ] then
                    ( sharedIf local, state ) |> made Own

                else
                    otherwise ()

            Nothing ->
                otherwise ()


siteOf : Code -> Int
siteOf (Code _ site _) =
    site


{-| A node that the body builds anew stays for it. Given to a call in the value, it would come to another place in the
tree, and each node above would have to be written again.
-}
beforeBuilding : Env -> Around -> Code -> Code -> State -> ( Code, State )
beforeBuilding env around value body state =
    let
        held =
            state.spares |> List.filter (\one -> buildsItself one.constructor one.kind body) |> List.take 1

        ( made, after ) =
            ownCode env
                around
                value
                { state | spares = state.spares |> List.filter (\one -> not (List.member one held)) }
    in
    ( made
    , { after | spares = List.filter (\one -> not (Set.member one.local after.gone)) held ++ after.spares }
    )


match :
    Env
    -> Around
    -> Code
    -> { subject : Code, tree : Tree, branches : List ( List Parameter, Code ) }
    -> State
    -> ( Code, State )
match env around (Code kind site _) { subject, tree, branches } state =
    let
        bodies =
            List.map Tuple.second branches

        make item =
            Tuple.mapFirst
                (List.map2 (\( parameters, _ ) body -> ( parameters, body )) branches
                    >> Match item tree
                    >> Code kind site
                )

        hasParts =
            branches |> List.any (Tuple.first >> List.any (.kind >> isMarkable))

        under how =
            branches |> List.map (\( parameters, body ) -> ( Nothing, holding parameters how around, body ))

        looked _ =
            let
                ( item, after ) =
                    lookAt env (needing env bodies around) subject state
            in
            branchesOf env (under (Lent (rootOf subject))) after |> make item

        leaves =
            case takenFrom subject of
                Just local ->
                    isLast state around local && isOnlyOverwritten env.methods local subject bodies

                Nothing ->
                    rootOf subject == Nothing
    in
    if not (isMarkable (kindOf subject)) || (not hasParts && rootOf subject /= Nothing) then
        looked ()

    else
        case opOf subject of
            Local local ->
                if isLast state around local then
                    let
                        ( opened, inheriting ) =
                            openedIn around local (kindOf subject) tree branches state.inheriting
                    in
                    branchesOf env opened { state | inheriting = inheriting } |> make subject

                else
                    branchesOf env (under (Lent (Just local))) state |> make subject

            _ ->
                if leaves then
                    let
                        ( whole, numbered ) =
                            fresh (kindOf subject) state

                        inner =
                            Match (Code (kindOf subject) (siteOf subject) (Local whole.local)) tree branches
                                |> Code kind site

                        ( value, after ) =
                            case rootOf subject of
                                Just local ->
                                    ( Code (kindOf subject) (siteOf subject) (SharedIf local subject), numbered )

                                Nothing ->
                                    ownCode env (needing env bodies around) subject numbered
                    in
                    ownCode env (holding [ whole ] Own around) inner after
                        |> Tuple.mapFirst (Let whole value >> Code kind site)

                else
                    looked ()


{-| The branches of a match on the last use of a local: its parts are theirs, and its node is there for a new one.
-}
openedIn :
    Around
    -> Int
    -> Type
    -> Tree
    -> List ( List Parameter, Code )
    -> Set Int
    -> ( List ( Maybe Spare, Around, Code ), Set Int )
openedIn around local kind tree branches before =
    let
        constructors =
            constructorsOf tree

        places =
            placesIn tree

        how parameter place =
            if not (isMarkable parameter.kind) then
                Lent Nothing

            else
                case place of
                    Just found ->
                        PartOf local found

                    -- Leaves that read it from several places.
                    Nothing ->
                        Lent (Just local)

        inherits parameter place =
            isMarkable parameter.kind && place /= Nothing && place /= Just SubjectPlace

        placesOf index =
            Dict.get index places |> Maybe.withDefault []

        opened index ( parameters, body ) =
            ( Dict.get index constructors |> Maybe.map (\one -> { local = local, constructor = one, kind = kind })
            , { around
                | holdings =
                    List.map2 (\one place -> ( one.local, how one place )) parameters (placesOf index)
                        |> List.foldl (\( one, found ) -> Dict.insert one found) around.holdings
              }
            , body
            )

        inheriting index ( parameters, _ ) =
            List.map2 Tuple.pair parameters (placesOf index)
                |> List.filter (\( one, place ) -> inherits one place)
                |> List.map (Tuple.first >> .local)
    in
    ( List.indexedMap opened branches
    , List.indexedMap inheriting branches |> List.concat |> List.foldl Set.insert before
    )


{-| `{ model | items = change model.items }` reads the old items before it, so that they can be changed too. All that
read them share that one name, and the last of them has it alone.
-}
update : Env -> Around -> Code -> Code -> List ( String, Code ) -> State -> ( Code, State )
update env around (Code kind site _) target fields state =
    let
        own =
            case opOf target of
                Local local ->
                    if isLast state around local then
                        fields |> List.concatMap (Tuple.second >> partsIn local) |> List.head

                    else
                        Nothing

                _ ->
                    Nothing

        partsIn local code =
            Flat.fold
                (\one found ->
                    case opOf one of
                        Part (Code _ _ (Local from)) (Label name) ->
                            if
                                (from == local)
                                    && isMarkable (kindOf one)
                                    && List.any (Tuple.first >> (==) name) fields
                            then
                                one :: found

                            else
                                found

                        _ ->
                            found
                )
                code
                []
                |> List.reverse
    in
    case own of
        Just part ->
            let
                ( whole, after ) =
                    fresh (kindOf part) state

                replaced code =
                    if opOf code == opOf part then
                        Code (kindOf code) (siteOf code) (Local whole.local)

                    else
                        Flat.mapChildren replaced code
            in
            ownCode env
                around
                (Update target (List.map (Tuple.mapSecond replaced) fields)
                    |> Code kind site
                    |> Let whole part
                    |> Code kind site
                )
                after

        Nothing ->
            let
                -- The fields are all worked out before the first is written, so they may look at the old ones.
                ( whole, after ) =
                    ownCode env around target state
            in
            ownItems env (needing env [ target ] around) (List.map Tuple.second fields) after
                |> Tuple.mapFirst
                    (List.map2 (\( name, _ ) value -> ( name, value )) fields >> Change whole >> Code kind site)


{-| Another method may build what comes in the place of an old node, so it can be given that too.
-}
call : Env -> Around -> Code -> Int -> Given -> List Code -> State -> ( Code, State )
call env outer (Code kind site _) id given items state =
    let
        method =
            Dict.get id env.methods

        captures =
            method |> Maybe.map .captures |> Maybe.withDefault []

        around =
            { outer | later = captures |> List.foldl (.local >> Set.insert) outer.later }

        owns =
            method
                |> Maybe.map (\one -> kept env.owned one items)
                |> Maybe.withDefault (List.map (Tuple.pair True) items)

        used =
            items |> List.foldl (mentions env.methods) around.later

        fits spare =
            let
                ( isOne, known ) =
                    isMaker env spare.constructor id Dict.empty
            in
            isOne || not (anySure env spare.constructor items known)

        kindFor spare =
            Dict.get id env.makers
                |> Maybe.andThen (Dict.get (keyOf spare.constructor))
                |> Maybe.withDefault []
                |> List.filter (\one -> Flat.substitute given one == spare.kind)
                |> List.head

        fitting =
            state.spares
                |> List.filterMap (\spare -> kindFor spare |> Maybe.map (Tuple.pair spare))
                |> List.filter (\( spare, _ ) -> isUnused around used spare && fits spare)
                |> List.head
    in
    case Maybe.map2 Tuple.pair fitting method of
        Just ( ( spare, one ), original ) ->
            let
                ( version, numbered ) =
                    { state | spares = state.spares |> List.filter ((/=) spare) }
                        |> withVersion original
                            { local = env.lowest - 1, constructor = spare.constructor, kind = one }
            in
            itemsOf env around owns numbered
                |> Tuple.mapFirst
                    (\made ->
                        Code kind site (Call version given (made ++ [ Code spare.kind site (Local spare.local) ]))
                    )

        Nothing ->
            itemsOf env around owns state |> Tuple.mapFirst (Call id given >> Code kind site)


anySure : Env -> Case -> List Code -> Dict Int Bool -> Bool
anySure env constructor items known =
    case items of
        [] ->
            False

        item :: rest ->
            case isSure env constructor item known of
                ( True, _ ) ->
                    True

                ( False, after ) ->
                    anySure env constructor rest after


withVersion : Method -> Spare -> Numbers more -> ( Int, Numbers more )
withVersion original ({ constructor, kind } as spare) state =
    let
        versions =
            Dict.get original.id state.versions |> Maybe.withDefault []
    in
    case versions |> List.filter (\one -> one.constructor == constructor && one.kind == kind) of
        found :: _ ->
            ( found.id, state )

        [] ->
            let
                id =
                    state.lastId + 1
            in
            ( id
            , { state
                | lastId = id
                , versions =
                    state.versions
                        |> Dict.insert original.id ({ id = id, constructor = constructor, kind = kind } :: versions)
                , waiting =
                    ( id, original, spare ) :: state.waiting
              }
            )


caseOf : Env -> Around -> Code -> Case -> List Code -> State -> ( Code, State )
caseOf env around (Code kind site _) constructor items state =
    let
        used =
            items |> List.foldl (mentions env.methods) around.later

        isFree spare =
            spare.constructor == constructor && spare.kind == kind && isUnused around used spare
    in
    case List.filter isFree state.spares of
        spare :: _ ->
            { state | spares = state.spares |> List.filter ((/=) spare) }
                |> ownItems env around items
                |> Tuple.mapFirst (Reuse spare.local constructor >> Code kind site)

        [] ->
            ownItems env around items state |> Tuple.mapFirst (Flat.Case constructor >> Code kind site)
