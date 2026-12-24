module Shortcuts exposing (shorten)

{-| Expressions that compiled code works out in fewer steps than they are written with. The value, the faults and the
order of calls stay the same. Proofs read the original.
-}

import Checked exposing (ModuleId, Scheme, Type(..))
import Core exposing (Definition, Expr(..), Form(..), Module)
import Dict exposing (Dict)
import Set exposing (Set)


{-| One of elm/core's modules, whichever version the program uses. A package's name here ends with its version.
-}
isCore : String -> ModuleId -> Bool
isCore name home =
    home.name == [ name ] && String.startsWith "elm/core@" home.package


{-| Folds from the last item, without a reversed copy. Its type is that of `foldl`.
-}
foldReversed : String
foldReversed =
    "Elm.Kernel.List.foldReversed"


{-| The character at a place in a text, without a copy of the rest of the text.
-}
characterAt : String
characterAt =
    "Elm.Kernel.String.at"


{-| How many characters a text has, without a list of them.
-}
characters : String
characters =
    "Elm.Kernel.String.characters"


{-| Functions of elm/core's `List` that have a loop of their own, with what runs instead of their bodies.
-}
loops : Dict String String
loops =
    Dict.fromList
        [ ( "foldl", "Elm.Kernel.List.foldl" )
        , ( "foldr", foldReversed )
        , ( "map", "Elm.Kernel.List.map" )
        , ( "filter", "Elm.Kernel.List.filter" )
        , ( "length", "Elm.Kernel.List.length" )
        , ( "reverse", "Elm.Kernel.List.reverse" )
        ]


{-| What a call of one of elm/core's functions is given.
-}
coreCall : String -> String -> Expr -> Maybe (List Expr)
coreCall home name (Expr _ _ form) =
    case form of
        Apply (Expr _ _ (Global called _)) given ->
            if called.name == name && isCore home called.home then
                Just given

            else
                Nothing

        _ ->
            Nothing


isOfList : String -> Expr -> Bool
isOfList name (Expr _ _ form) =
    case form of
        Global called _ ->
            called.name == name && isCore "List" called.home

        _ ->
            False


{-| The same expression as a call of a view, which has no type variables.
-}
viewed : String -> Type -> Int -> Expr -> List Expr -> Expr
viewed view kind site (Expr _ calledSite _) given =
    let
        whole =
            given |> List.foldr (\(Expr argument _ _) result -> Function argument result) kind
    in
    Expr kind site (Apply (Expr whole calledSite (External view [])) given)


rewrite : Expr -> Expr
rewrite (Expr kind site form) =
    let
        inner =
            Core.mapChildren rewrite form
    in
    case inner of
        Apply head [ step, start, last ] ->
            foldOfReversed head last
                |> Maybe.map (\( fold, items ) -> Expr kind site (Apply fold [ step, start, items ]))
                |> Maybe.withDefault (Expr kind site inner)

        Apply head [ only ] ->
            case coreCall "String" "toList" only of
                Just [ text ] ->
                    if isOfList "length" head then
                        viewed characters kind site head [ text ]

                    else
                        case ( isOfList "head" head, coreCall "String" "dropLeft" text ) of
                            ( True, Just [ place, whole ] ) ->
                                viewed characterAt kind site head [ place, whole ]

                            _ ->
                                Expr kind site inner

                _ ->
                    Expr kind site inner

        _ ->
            Expr kind site inner


{-| `List.foldl` of a reversed list, as a fold from the last item with the list itself. elm/core's `foldr` is this
beyond about 2,000 items, and its `map` and `filter` are made of `foldr`.
-}
foldOfReversed : Expr -> Expr -> Maybe ( Expr, Expr )
foldOfReversed (Expr kind site form) last =
    case ( form, last ) of
        ( Global folded types, Expr _ _ (Apply (Expr _ _ (Global reversed _)) [ items ]) ) ->
            if folded.name == "foldl" && isCore "List" folded.home && reversed == { folded | name = "reverse" } then
                Just ( Expr kind site (External foldReversed types), items )

            else
                Nothing

        _ ->
            Nothing


{-| The definition with its body replaced by one call that takes the same arguments.
-}
looped : String -> Definition -> Definition
looped view definition =
    let
        (Expr kind site form) =
            definition.body
    in
    case form of
        Lambda parameters (Expr result inner _) ->
            let
                head =
                    Expr kind site (External view (definition.quantified |> List.map (.id >> Variable)))

                given =
                    parameters |> List.map (\parameter -> Expr parameter.kind inner (Local parameter.local []))
            in
            { definition | body = Expr kind site (Lambda parameters (Expr result inner (Apply head given))) }

        _ ->
            definition


{-| The type of the first use of a view.
-}
firstUse : String -> Expr -> Maybe Type
firstUse wanted (Expr kind _ form) =
    case form of
        External view _ ->
            if view == wanted then
                Just kind

            else
                Nothing

        _ ->
            firstOf (firstUse wanted) (Core.children form)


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


shortened : Scheme -> Module -> Module
shortened foldl item =
    let
        isList =
            isCore "List" item.home

        loopOf definition =
            if isList then
                Dict.get definition.name.name loops

            else
                Nothing

        shorter definition =
            case loopOf definition of
                Just view ->
                    looped view definition

                Nothing ->
                    { definition | body = rewrite definition.body }

        definitions =
            item.definitions |> List.map (Tuple.mapSecond (List.map shorter))

        ofLoops =
            item.definitions
                |> List.concatMap Tuple.second
                |> List.filterMap
                    (\definition -> loopOf definition |> Maybe.map (\view -> ( view, signature definition )))

        used view =
            definitions |> List.concatMap Tuple.second |> firstOf (.body >> firstUse view)

        added =
            List.filterMap identity
                [ used foldReversed |> Maybe.map (\_ -> ( foldReversed, foldl ))
                , used characterAt |> Maybe.map (\kind -> ( characterAt, { variables = [], body = kind } ))
                , used characters |> Maybe.map (\kind -> ( characters, { variables = [], body = kind } ))
                ]
    in
    if List.isEmpty added then
        item

    else
        { item
            | definitions = definitions
            , externals = ofLoops ++ added |> List.foldl (\( view, scheme ) -> Dict.insert view scheme) item.externals
        }


signature : Definition -> Scheme
signature definition =
    let
        (Expr kind _ _) =
            definition.body
    in
    { variables = definition.quantified, body = kind }


{-| The modules to compile. `implemented` has the externals that this compiler's target has: without all that the
shorter expressions call, nothing changes.
-}
shorten : Set String -> List Module -> List Module
shorten implemented modules =
    let
        foldl =
            modules
                |> List.filter (.home >> isCore "List")
                |> List.concatMap (.definitions >> List.concatMap Tuple.second)
                |> List.filter (\definition -> definition.name.name == "foldl")
                |> List.head

        isReady =
            characterAt :: characters :: Dict.values loops |> List.all (\view -> Set.member view implemented)
    in
    case ( isReady, foldl ) of
        ( True, Just definition ) ->
            modules |> List.map (shortened (signature definition))

        _ ->
            modules
