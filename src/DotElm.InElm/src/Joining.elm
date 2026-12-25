module Joining exposing (foldRange, join)

{-| Makes one loop of several list functions in a row. `items |> List.map f |> List.filter p |> List.foldl step start`
builds two lists that nothing else sees, and after this it builds none. `List.range` gives no list either then, and
`List.sum`, `List.product` and `List.length` count as folds.

The value stays the same, and so does whether there is a fault. When two of the functions could fail, the other one may
be first now, since each item goes through all of them before the next one starts. `Debug.log` in them shows that order.

-}

import Checked exposing (ModuleId, Scheme, Type(..), TypeName, each, typeName)
import Core exposing (Binding(..), Branch(..), Definition, Expr(..), Form(..), Group(..), Module, Parameter)
import Dict exposing (Dict)
import Inlining
import Set exposing (Set)


{-| Folds over whole numbers from one to another: as `foldl`, with those two in the place of the list.
-}
foldRange : String
foldRange =
    "Elm.Kernel.List.foldRange"


type Stage
    = Changing Expr
    | Keeping Expr


type Source
    = Between Expr Expr
    | Items Expr


{-| The items that a fold gets: where they come from, their type there, and what happens to them, the first one first.
-}
type alias Row =
    { source : Source, kind : Type, stages : List Stage }


isList : ModuleId -> Bool
isList home =
    home.name == [ "List" ] && String.startsWith "elm/core@" home.package


{-| The name of a function of elm/core's `List` that is called, and what it is given.
-}
listCall : Expr -> Maybe ( String, List Expr )
listCall (Expr _ _ form) =
    case form of
        Apply (Expr _ _ (Global called _)) given ->
            if isList called.home then
                Just ( called.name, given )

            else
                Nothing

        _ ->
            Nothing


rowOf : List Stage -> Expr -> Row
rowOf later ((Expr kind _ _) as items) =
    case listCall items of
        Just ( "map", [ change, before ] ) ->
            rowOf (Changing change :: later) before

        Just ( "filter", [ isWanted, before ] ) ->
            rowOf (Keeping isWanted :: later) before

        Just ( "range", [ low, high ] ) ->
            { source = Between low high, kind = itemOf kind, stages = later }

        _ ->
            { source = Items items, kind = itemOf kind, stages = later }


itemOf : Type -> Type
itemOf kind =
    case kind of
        Named _ [ item ] ->
            item

        _ ->
            kind


isWorthJoining : Row -> Bool
isWorthJoining row =
    case row.source of
        Between _ _ ->
            True

        Items _ ->
            not (List.isEmpty row.stages)



-- FUNCTIONS IN A LOOP


{-| A function that costs nothing to name in every round of a loop, with what has to be worked out before the loop.
-}
readied : Expr -> Int -> ( ( Expr, List ( Parameter, Expr ) ), Int )
readied ((Expr kind site form) as function) last =
    case form of
        Lambda _ _ ->
            ( ( function, [] ), last )

        Global _ _ ->
            ( ( function, [] ), last )

        External _ _ ->
            ( ( function, [] ), last )

        Constructor _ _ ->
            ( ( function, [] ), last )

        Local _ _ ->
            ( ( function, [] ), last )

        Apply head given ->
            let
                ( ( ready, before ), afterHead ) =
                    readied head last

                ( items, next ) =
                    afterHead |> each held given
            in
            ( ( Expr kind site (Apply ready (List.map Tuple.first items))
              , before ++ List.filterMap Tuple.second items
              )
            , next
            )

        _ ->
            held function last |> Tuple.mapFirst (Tuple.mapSecond (Maybe.map List.singleton >> Maybe.withDefault []))


held : Expr -> Int -> ( ( Expr, Maybe ( Parameter, Expr ) ), Int )
held ((Expr kind site _) as item) last =
    if Inlining.isTrivial item then
        ( ( item, Nothing ), last )

    else
        ( ( Expr kind site (Local (last + 1) [])
          , Just ( { local = last + 1, name = "held", kind = kind }, item )
          )
        , last + 1
        )


{-| A call of a function that is written once, so that its body can go where the call is.
-}
applied : Type -> Expr -> List Expr -> Expr
applied kind ((Expr _ site form) as function) given =
    case form of
        Lambda parameters body ->
            if List.length parameters <= List.length given then
                Inlining.called kind parameters body given

            else
                Expr kind site (Apply function given)

        Apply head before ->
            Expr kind site (Apply head (before ++ given))

        _ ->
            Expr kind site (Apply function given)


resultOf : Expr -> Type
resultOf (Expr kind _ _) =
    case kind of
        Function _ result ->
            result

        _ ->
            kind


{-| What one round gives: the state after an item has gone through what is left.
-}
round : Expr -> Expr -> List Stage -> Expr -> Int -> ( Expr, Int )
round step ((Expr kind site _) as state) stages item last =
    case stages of
        [] ->
            ( applied kind step [ item, state ], last )

        (Changing change) :: rest ->
            let
                parameter =
                    { local = last + 1, name = "changed", kind = resultOf change }

                ( body, next ) =
                    round step state rest (Expr parameter.kind site (Local parameter.local [])) (last + 1)
            in
            ( Inlining.bind ( parameter, applied parameter.kind change [ item ] ) body, next )

        (Keeping isWanted) :: rest ->
            let
                ( body, next ) =
                    round step state rest item last
            in
            ( Expr kind site (If (applied (resultOf isWanted) isWanted [ item ]) body state), next )


readiedStage : Stage -> Int -> ( ( Stage, List ( Parameter, Expr ) ), Int )
readiedStage stage last =
    case stage of
        Changing change ->
            readied change last |> Tuple.mapFirst (Tuple.mapFirst Changing)

        Keeping isWanted ->
            readied isWanted last |> Tuple.mapFirst (Tuple.mapFirst Keeping)


{-| A fold over the source itself. `folded` is the fold as it was written.
-}
joined : Expr -> Expr -> Expr -> Expr -> Row -> Int -> ( Expr, Int )
joined folded (Expr kind site _) step start row last =
    let
        ( ( ready, beforeStep ), afterStep ) =
            readied step last

        ( stages, afterStages ) =
            afterStep |> each readiedStage row.stages

        item =
            { local = afterStages + 1, name = "item", kind = row.kind }

        state =
            { local = afterStages + 2, name = "state", kind = kind }

        use parameter =
            Expr parameter.kind site (Local parameter.local [])

        ( body, next ) =
            round ready (use state) (List.map Tuple.first stages) (use item) (afterStages + 2)

        stepKind =
            Function row.kind (Function kind kind)

        function =
            Expr stepKind site (Lambda [ item, state ] body)

        whole =
            case ( row.source, folded ) of
                ( Between low ((Expr whichKind _ _) as high), _ ) ->
                    let
                        foldKind =
                            Function stepKind (Function kind (Function whichKind (Function whichKind kind)))
                    in
                    Apply (Expr foldKind site (External foldRange [ kind ])) [ function, start, low, high ]

                ( Items items, Expr _ _ (Global name _) ) ->
                    let
                        (Expr itemsKind _ _) =
                            items

                        foldKind =
                            Function stepKind (Function kind (Function itemsKind kind))
                    in
                    Apply (Expr foldKind site (Global name [ row.kind, kind ])) [ function, start, items ]

                _ ->
                    Impossible "a fold that is no function of List"
    in
    ( beforeStep ++ List.concatMap Tuple.second stages |> List.foldr Inlining.bind (Expr kind site whole), next )



-- MODULES


{-| `folds` has the functions of `List` that are one fold of the list they are given last.
-}
type alias Known =
    { folds : Dict String Definition, foldl : Definition }


rewrite : Known -> Expr -> Int -> ( Expr, Int )
rewrite known (Expr kind site written) last =
    let
        form =
            withSingleUse written

        ( inner, next ) =
            last |> each (rewrite known) (Core.children form) |> Tuple.mapFirst (Core.withChildren form)

        item =
            Expr kind site inner
    in
    case item of
        Expr _ _ (Apply ((Expr _ _ (Global name types)) as head) given) ->
            if isList name.home then
                case ( name.name, given, Dict.get name.name known.folds ) of
                    ( "foldl", [ step, start, items ], _ ) ->
                        joinedOr item head step start (rowOf [] items) next

                    ( _, [ items ], Just definition ) ->
                        if isWorthJoining (rowOf [] items) then
                            next |> Inlining.writtenOut site definition types |> foldOver item items

                        else
                            ( item, next )

                    _ ->
                        ( item, next )

            else
                ( item, next )

        _ ->
            ( item, next )


joinedOr : Expr -> Expr -> Expr -> Expr -> Row -> Int -> ( Expr, Int )
joinedOr item head step start row last =
    if isWorthJoining row then
        joined head item step start row last

    else
        ( item, last )


{-| A function such as `sum`, whose body folds its only parameter, with the list in the place of that.
-}
foldOver : Expr -> Expr -> ( Expr, Int ) -> ( Expr, Int )
foldOver item items ( Expr _ _ form, last ) =
    case form of
        Lambda [ _ ] (Expr _ _ (Apply head [ step, start, _ ])) ->
            joined head item step start (rowOf [] items) last

        _ ->
            ( item, last )


{-| A list with a name that is used once, right where it is, needs no name.
-}
withSingleUse : Form -> Form
withSingleUse form =
    case form of
        Let (Group False [ Binding local _ [] value ]) body ->
            case ( listCall value, usesOf local body ) of
                ( Just ( name, _ ), [ False ] ) ->
                    if List.member name [ "map", "filter", "range" ] then
                        let
                            (Expr _ _ inside) =
                                replaced local value body
                        in
                        withSingleUse inside

                    else
                        form

                _ ->
                    form

        _ ->
            form


{-| For each use whether it may run any number of times, or not at all: in a function, a branch, or after `&&`. A list
that is worked out there instead would have its faults there too.
-}
usesOf : Int -> Expr -> List Bool
usesOf local (Expr _ _ form) =
    case form of
        Local id _ ->
            if id == local then
                [ False ]

            else
                []

        Lambda _ body ->
            sometimes local [ body ]

        If condition yes no ->
            usesOf local condition ++ sometimes local [ yes, no ]

        Match subject _ branches ->
            usesOf local subject ++ sometimes local (branches |> List.map (\(Branch _ body) -> body))

        Apply (Expr _ _ (Global called _)) [ first, second ] ->
            if called.home.name == [ "Basics" ] && List.member called.name [ "and", "or" ] then
                usesOf local first ++ sometimes local [ second ]

            else
                usesOf local first ++ usesOf local second

        _ ->
            Core.children form |> List.concatMap (usesOf local)


sometimes : Int -> List Expr -> List Bool
sometimes local items =
    items |> List.concatMap (usesOf local) |> List.map (\_ -> True)


replaced : Int -> Expr -> Expr -> Expr
replaced local value ((Expr kind site form) as item) =
    case form of
        Local id _ ->
            if id == local then
                value

            else
                item

        _ ->
            Expr kind site (Core.mapChildren (replaced local value) form)


{-| The type of `foldRange`, from that of `foldl`.
-}
rangeScheme : Definition -> Type -> Scheme
rangeScheme foldl number =
    let
        (Expr kind _ _) =
            foldl.body
    in
    case kind of
        Function (Function _ step) (Function state (Function _ result)) ->
            { variables = foldl.quantified |> List.filter (\variable -> Variable variable.id == state)
            , body = Function (Function number step) (Function state (Function number (Function number result)))
            }

        _ ->
            { variables = foldl.quantified, body = kind }


usesRange : Expr -> Maybe Type
usesRange (Expr _ _ form) =
    case form of
        Apply (Expr _ _ (External view _)) [ _, _, Expr number _ _, _ ] ->
            if view == foldRange then
                Just number

            else
                Core.children form |> firstOf usesRange

        _ ->
            Core.children form |> firstOf usesRange


firstOf : (item -> Maybe found) -> List item -> Maybe found
firstOf find items =
    case items of
        [] ->
            Nothing

        item :: rest ->
            case find item of
                Nothing ->
                    firstOf find rest

                found ->
                    found


{-| The modules to compile. `implemented` has the externals that this compiler's target has.
-}
join : Set String -> List Module -> List Module
join implemented modules =
    let
        folds =
            modules
                |> List.filter (.home >> isList)
                |> List.concatMap (.definitions >> List.concatMap Tuple.second)
                |> List.filter (\definition -> List.member definition.name.name [ "foldl", "length", "product", "sum" ])
                |> List.map (\definition -> ( definition.name.name, definition ))
                |> Dict.fromList
    in
    case ( Set.member foldRange implemented, Dict.get "foldl" folds ) of
        ( True, Just foldl ) ->
            modules |> List.map (inModule { folds = Dict.remove "foldl" folds, foldl = foldl })

        _ ->
            modules


inModule : Known -> Module -> Module
inModule known item =
    if isList item.home then
        item

    else
        let
            inDefinition definition last =
                rewrite known definition.body last |> Tuple.mapFirst (\body -> { definition | body = body })

            bodies =
                List.concatMap Tuple.second >> List.map .body

            definitions =
                bodies item.definitions
                    |> List.foldl Inlining.highest 0
                    |> each
                        (\( isRecursive, members ) ->
                            each inDefinition members >> Tuple.mapFirst (Tuple.pair isRecursive)
                        )
                        item.definitions
                    |> Tuple.first
        in
        { item
            | definitions = definitions
            , externals =
                case bodies definitions |> firstOf usesRange of
                    Just number ->
                        Dict.insert foldRange (rangeScheme known.foldl number) item.externals

                    Nothing ->
                        item.externals
        }
