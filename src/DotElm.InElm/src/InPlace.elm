module InPlace exposing (reuse)

{-| Lets `{ model | count = 1 }` write into the old record, when nobody can see that one again. No program can
tell, as the new record has the old one's place and no name for the old one is left.

A value is _new_ when it was just made, so that there is one address of it. It stays that until something
keeps it: a part of another value, a function value, or a function that is not known to let go of it. Reading
a field keeps nothing. A method that is given a new value gets a second version, in which that parameter is
new at the start.

-}

import Checked exposing (Type, each)
import Core exposing (Parameter)
import Dict exposing (Dict)
import Flat exposing (Code(..), Method, Op(..))
import Set exposing (Set)


{-| `worth` has the parameters that are updated, or passed on to where they are. `areas` has the methods with memory of
their own. An older record must not point in there, so they are not given a new value.
-}
type alias Program =
    { methods : Dict Int Method
    , worth : Dict Int (Set Int)
    , areas : Set Int
    }


{-| A version of a method: its number, and whether what it gives is new.
-}
type alias Version =
    { id : Int, isNew : Bool }


{-| `versions` are found by the number of a method and its parameters that are new. `kept` has the locals that something
may still have, and `lost` the parameters that a loop gives a value that is not new.
-}
type alias State =
    { versions : Dict ( Int, List Int ) Version
    , last : Int
    , made : List Method
    , kept : Set Int
    , lost : Set Int
    }


{-| The locals that were new, and those that something else around this code still needs.
-}
type alias Around =
    { new : Set Int, later : Set Int, method : Method }


reuse : List Int -> List Method -> List Method
reuse areas methods =
    let
        known =
            methods |> List.map (\method -> ( method.id, method )) |> Dict.fromList

        program =
            { methods = known, worth = worthReusing known, areas = Set.fromList areas }

        start =
            { versions = Dict.empty
            , last = methods |> List.map .id |> List.foldl max 0
            , made = []
            , kept = Set.empty
            , lost = Set.empty
            }

        done =
            methods |> List.foldl (\method -> version program method Set.empty >> Tuple.second) start
    in
    if Dict.isEmpty program.worth then
        methods

    else
        done.made |> List.sortBy .id



-- WHAT PAYS


isRecord : Type -> Bool
isRecord kind =
    case kind of
        Checked.Record _ _ ->
            True

        _ ->
            False


{-| What a method does with its locals. `passed` has those that go to a parameter of another method, and `aliases` a new
name with the old one, the last one first.
-}
type alias Uses =
    { updated : Set Int
    , passed : List ( Int, ( Int, Int ) )
    , aliases : List ( Int, Int )
    }


{-| The parameters that are updated where they are, by the numbers of the methods.
-}
worthReusing : Dict Int Method -> Dict Int (Set Int)
worthReusing methods =
    let
        usesOf method =
            ( method.parameters |> List.filter (.kind >> isRecord) |> List.map .local |> Set.fromList
            , Flat.fold (updatedIn methods) method.body { updated = Set.empty, passed = [], aliases = [] }
            )

        uses =
            methods
                |> Dict.map (\_ -> usesOf)
                |> Dict.filter (\_ ( records, _ ) -> not (Set.isEmpty records))
    in
    spread uses Dict.empty


spread : Dict Int ( Set Int, Uses ) -> Dict Int (Set Int) -> Dict Int (Set Int)
spread uses known =
    let
        isKnown ( _, ( id, parameter ) ) =
            Dict.get id known |> Maybe.map (Set.member parameter) |> Maybe.withDefault False

        renamed ( name, old ) found =
            if Set.member name found then
                Set.insert old found

            else
                found

        worth _ ( records, found ) =
            found.passed
                |> List.filter isKnown
                |> List.foldl (Tuple.first >> Set.insert) found.updated
                |> (\all -> found.aliases |> List.foldl renamed all)
                |> Set.intersect records

        next =
            uses |> Dict.map worth |> Dict.filter (\_ -> Set.isEmpty >> not)
    in
    if next == known then
        known

    else
        spread uses next


updatedIn : Dict Int Method -> Code -> Uses -> Uses
updatedIn methods (Code _ _ op) found =
    case op of
        Update (Code _ _ (Local local)) _ ->
            { found | updated = Set.insert local found.updated }

        Call id _ items ->
            case Dict.get id methods of
                Just method ->
                    let
                        given =
                            List.map2 (\parameter item -> passedTo id parameter item) method.parameters items
                    in
                    { found | passed = List.filterMap identity given ++ found.passed }

                Nothing ->
                    found

        Let parameter (Code _ _ (Local local)) _ ->
            { found | aliases = ( parameter.local, local ) :: found.aliases }

        _ ->
            found


passedTo : Int -> Parameter -> Code -> Maybe ( Int, ( Int, Int ) )
passedTo id parameter (Code _ _ op) =
    case op of
        Local local ->
            if isRecord parameter.kind then
                Just ( local, ( id, parameter.local ) )

            else
                Nothing

        _ ->
            Nothing



-- METHODS


{-| The version of a method for the parameters that are new, which is made when it is first asked for.
-}
version : Program -> Method -> Set Int -> State -> ( Version, State )
version program method new state =
    case Dict.get ( method.id, Set.toList new ) state.versions of
        Just found ->
            ( found, state )

        Nothing ->
            state |> newVersion program method new


{-| A method that calls itself finds this version while it is being made. Nothing is known then of what it gives.
-}
newVersion : Program -> Method -> Set Int -> State -> ( Version, State )
newVersion program method new state =
    let
        key =
            ( method.id, Set.toList new )

        ( id, last ) =
            if Set.isEmpty new then
                ( method.id, state.last )

            else
                ( state.last + 1, state.last + 1 )

        ( ( body, isNew ), after ) =
            { state | versions = Dict.insert key { id = id, isNew = False } state.versions, last = last }
                |> settled program method new

        finished =
            { method | id = id, body = body, isTop = method.isTop && Set.isEmpty new }

        found =
            { id = id, isNew = isNew }
    in
    ( found
    , { after
        | versions = Dict.insert key found after.versions
        , made = finished :: after.made
        , kept = state.kept
        , lost = state.lost
      }
    )


{-| A parameter that gets an old value in one round of a loop is not new in any.
-}
settled : Program -> Method -> Set Int -> State -> ( ( Code, Bool ), State )
settled program method new state =
    let
        ( made, next ) =
            { state | kept = Set.empty, lost = Set.empty }
                |> inCode program { new = new, later = Set.empty, method = method } method.body
    in
    if Set.isEmpty next.lost then
        ( made, next )

    else
        settled program method (Set.diff new next.lost) next



-- CODE


{-| All locals that code uses, with those that the functions in it take from around them.
-}
mentions : Program -> Code -> Set Int -> Set Int
mentions program code found =
    Flat.fold (mentioned program) code found


mentioned : Program -> Code -> Set Int -> Set Int
mentioned program (Code _ _ op) found =
    case op of
        Local local ->
            Set.insert local found

        Call id _ _ ->
            Set.union (captures program id) found

        Closure id _ ->
            Set.union (captures program id) found

        Value id _ ->
            Set.union (captures program id) found

        _ ->
            found


captures : Program -> Int -> Set Int
captures program id =
    Dict.get id program.methods
        |> Maybe.map (.captures >> List.map .local >> Set.fromList)
        |> Maybe.withDefault Set.empty


{-| The same surroundings with other code that still has to run.
-}
needing : Program -> List Code -> Around -> Around
needing program others around =
    if Set.isEmpty around.new then
        around

    else
        { around | later = others |> List.foldl (mentions program) around.later }


keep : Set Int -> State -> State
keep locals state =
    { state | kept = Set.union locals state.kept }


{-| The items of one expression. Their order is not relied on, so what one of them uses is needed by all others.
-}
inItems : Program -> Around -> List Code -> State -> ( List ( Code, Bool ), State )
inItems program around items state =
    let
        others index =
            List.take index items ++ List.drop (index + 1) items
    in
    state
        |> each (\( index, item ) -> inCode program (needing program (others index) around) item)
            (List.indexedMap Tuple.pair items)


{-| The code with updates that write into the old record, and whether its value is new.
-}
inCode : Program -> Around -> Code -> State -> ( ( Code, Bool ), State )
inCode program around ((Code kind site op) as code) state =
    let
        here isNew =
            Tuple.mapFirst (\made -> ( Code kind site made, isNew ))

        parts isNew form items =
            state |> inItems program around items |> Tuple.mapFirst (List.map Tuple.first >> form) |> here isNew
    in
    case op of
        Local local ->
            if Set.member local around.new && not (Set.member local around.later || Set.member local state.kept) then
                ( ( code, True ), state )

            else
                ( ( code, False ), keep (Set.singleton local) state )

        Part (Code _ _ (Local _)) _ ->
            ( ( code, False ), state )

        Part target step ->
            parts False (first code (\item -> Part item step)) [ target ]

        Value id _ ->
            ( ( code, False ), keep (captures program id) state )

        Closure id _ ->
            ( ( code, False ), keep (captures program id) state )

        Call id given items ->
            called program around id items state
                |> Tuple.mapFirst (\( made, isNew ) -> ( made given, isNew ))
                |> named kind site

        Again items ->
            state
                |> inItems program around items
                |> (\( made, next ) -> next |> looped around made |> Tuple.pair made)
                |> Tuple.mapFirst (List.map Tuple.first >> Again)
                |> here True

        External view types items ->
            parts False (External view types) items

        Case item items ->
            parts True (Case item) items

        Flat.Tuple items ->
            parts True Flat.Tuple items

        ListOf items ->
            parts True ListOf items

        Flat.Record fields ->
            parts True
                (List.map2 (\( name, _ ) item -> ( name, item )) fields >> Flat.Record)
                (List.map Tuple.second fields)

        Update target fields ->
            state |> updated program around target fields |> Tuple.mapFirst (\made -> ( Code kind site made, True ))

        Apply head items ->
            parts False (\made -> Apply (List.head made |> Maybe.withDefault head) (List.drop 1 made)) (head :: items)

        Negate item ->
            parts False (first code Negate) [ item ]

        If condition yes no ->
            let
                ( ( test, _ ), afterTest ) =
                    state |> inCode program (needing program [ yes, no ] around) condition

                ( branches, next ) =
                    afterTest |> inBranches program around [ yes, no ]
            in
            case branches of
                [ ( ifTrue, isNewThen ), ( ifFalse, isNewElse ) ] ->
                    ( If test ifTrue ifFalse, next ) |> here (isNewThen && isNewElse)

                _ ->
                    ( op, next ) |> here False

        Let parameter value body ->
            let
                ( ( item, isNew ), afterItem ) =
                    state |> inCode program (needing program [ body ] around) value

                inside =
                    if isNew && isRecord parameter.kind then
                        { around | new = Set.insert parameter.local around.new }

                    else
                        around

                ( ( made, isNewBody ), next ) =
                    afterItem |> inCode program inside body
            in
            ( Let parameter item made, next ) |> here isNewBody

        Match subject tree branches ->
            let
                bodies =
                    List.map Tuple.second branches

                ( ( item, _ ), afterItem ) =
                    state |> inCode program (needing program bodies around) subject

                ( made, next ) =
                    afterItem |> inBranches program around bodies
            in
            ( Match item tree (List.map2 (\( parameters, _ ) ( body, _ ) -> ( parameters, body )) branches made), next )
                |> here (List.all Tuple.second made)

        Constant _ ->
            ( ( code, False ), state )

        Overwrite _ _ ->
            ( ( code, True ), state )

        Impossible _ ->
            ( ( code, True ), state )


named : Type -> Int -> ( ( Op, Bool ), State ) -> ( ( Code, Bool ), State )
named kind site =
    Tuple.mapFirst (Tuple.mapFirst (Code kind site))


first : Code -> (Code -> Op) -> List Code -> Op
first otherwise form items =
    form (List.head items |> Maybe.withDefault otherwise)


{-| One of these runs, so what one of them keeps is still new in the others.
-}
inBranches : Program -> Around -> List Code -> State -> ( List ( Code, Bool ), State )
inBranches program around bodies state =
    let
        one body ( kept, now ) =
            let
                ( made, next ) =
                    { now | kept = state.kept } |> inCode program around body
            in
            ( made, ( Set.union next.kept kept, next ) )

        ( all, ( keptByAny, after ) ) =
            ( state.kept, state ) |> each one bodies
    in
    ( all, { after | kept = keptByAny } )


{-| The parameters that are new in this version must be so in the next round too.
-}
looped : Around -> List ( Code, Bool ) -> State -> State
looped around items state =
    let
        old =
            List.map2 Tuple.pair around.method.parameters items
                |> List.filter (\( parameter, ( _, isNew ) ) -> Set.member parameter.local around.new && not isNew)
                |> List.map (\( parameter, _ ) -> parameter.local)
    in
    { state | lost = Set.union (Set.fromList old) state.lost }


updated : Program -> Around -> Code -> List ( String, Code ) -> State -> ( Op, State )
updated program around target fields state =
    let
        items =
            List.map Tuple.second fields

        ( ( item, isNew ), afterTarget ) =
            state |> inCode program around target

        ( made, next ) =
            (if isNew then
                { afterTarget | kept = state.kept }

             else
                afterTarget
            )
                |> inItems program (needing program [ target ] around) items

        changed =
            List.map2 (\( name, _ ) ( value, _ ) -> ( name, value )) fields made

        isKept =
            case target of
                Code _ _ (Local local) ->
                    Set.member local next.kept

                _ ->
                    False
    in
    if isNew && not isKept then
        ( Overwrite item changed, next )

    else
        ( Update item changed, next )


called : Program -> Around -> Int -> List Code -> State -> ( ( Flat.Given -> Op, Bool ), State )
called program around id items state =
    let
        held =
            captures program id

        ( made, next ) =
            state |> inItems program { around | later = Set.union held around.later } items

        codes =
            List.map Tuple.first made

        worth =
            if Set.member id program.areas then
                Set.empty

            else
                Dict.get id program.worth |> Maybe.withDefault Set.empty
    in
    case Dict.get id program.methods of
        Just method ->
            let
                new =
                    List.map2 Tuple.pair method.parameters made
                        |> List.filter (\( parameter, ( _, isNew ) ) -> isNew && Set.member parameter.local worth)
                        |> List.map (\( parameter, _ ) -> parameter.local)
                        |> Set.fromList

                ( chosen, after ) =
                    next |> keep held |> version program method new
            in
            ( ( \given -> Call chosen.id given codes, chosen.isNew ), after )

        Nothing ->
            ( ( \given -> Call id given codes, False ), next )
