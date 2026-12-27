module InPlace exposing (reuse)

{-| Lets `{ model | count = 1 }` write into the old record, when nobody can see that one again. No program can
tell, as the new record has the old one's place and no name for the old one is left.

The same is done for trees, which are custom types that have themselves in them, as `Dict` has. When a node is
matched on for the last time, a node of the same constructor that is made after that gets its place.

A value is _new_ when it was just made, so that there is one address of it. It stays that until something keeps
it: a part of another value, a function value, or a function that is not known to let go of it. Reading a field
keeps nothing. A method that is given a new value gets a second version, in which that parameter is new at the
start.

A tree is new only when all its nodes are. What a program puts in a tree, as the keys and values of a `Dict`, may
be old, since that is never written to. So the parts of a new tree are new too, if they are trees by the type's
definition.

-}

import Checked exposing (Type(..), TypeName, each, typeName)
import Core exposing (Parameter, Place(..), Step(..), Tree(..))
import Dict exposing (Dict)
import Flat exposing (Code(..), Method, Op(..))
import Set exposing (Set)


{-| `worth` has the parameters that are updated, or passed on to where they are. `areas` has the methods with
memory of their own. An older record must not point in there, so they are not given a new value.
-}
type alias Program =
    { methods : Dict Int Method
    , worth : Dict Int (Set Int)
    , areas : Set Int
    , trees : Trees
    , lent : Dict Int (Set Int)
    , spares : Dict Int ( Core.Case, Type )
    }


{-| The types with nodes that can be used again, and for each of their constructors which items are such types too.
-}
type alias Trees =
    Dict TypeName (Dict Int (List Bool))


{-| A version of a method: its number, and whether what it gives is new.
-}
type alias Version =
    { id : Int, isNew : Bool, takes : Bool }


{-| `versions` are found by the number of a method and its parameters that are new. `kept` has the locals that
something may still have, and `lost` the parameters that a loop gives a value that is not new. `used` has the
nodes that got a new value, and `old` the versions that give something old. A version that is needed while it is
being made is taken to give something new, which `trusted` remembers. `free` is a number for a new local, or 0
when that is not known yet.
-}
type alias State =
    { versions : Dict ( Int, List Int ) Version
    , last : Int
    , made : List Method
    , kept : Set Int
    , lost : Set Int
    , used : Set Int
    , old : Set ( Int, List Int )
    , trusted : Set ( Int, List Int )
    , making : Set ( Int, List Int )
    , free : Int
    }


{-| The locals that were new, and those that something else around this code still needs. `nodes` has the locals
with a node that nothing needs any more.
-}
type alias Around =
    { new : Set Int, later : Set Int, method : Method, nodes : List Node, above : Dict Int Int }


type alias Node =
    { local : Int, item : Core.Case, kind : Type }


reuse : Dict TypeName Core.TypeDefinition -> List Int -> List Method -> List Method
reuse types areas methods =
    let
        known =
            methods |> List.map (\method -> ( method.id, method )) |> Dict.fromList

        trees =
            treesOf types

        program =
            { methods = known
            , worth = worthReusing trees known
            , areas = Set.fromList areas
            , trees = trees
            , lent = lentIn trees known
            , spares =
                known |> Dict.map (\_ -> spareIn trees) |> Dict.toList |> List.filterMap withSpare |> Dict.fromList
            }

        withSpare ( id, found ) =
            found |> Maybe.map (Tuple.pair id)

        start =
            { versions = Dict.empty
            , last = methods |> List.map .id |> List.foldl max 0
            , made = []
            , kept = Set.empty
            , lost = Set.empty
            , used = Set.empty
            , old = Set.empty
            , trusted = Set.empty
            , making = Set.empty
            , free = 0
            }

        done =
            start |> allVersions program methods
    in
    if Dict.isEmpty program.worth then
        methods

    else
        done.made |> List.sortBy .id


{-| When a version gives something old after all, whatever trusted it is made again. That knows more each time.
-}
allVersions : Program -> List Method -> State -> State
allVersions program methods start =
    let
        done =
            methods |> List.foldl (\method -> version program method Set.empty >> Tuple.second) start

        wrong =
            Set.intersect done.trusted done.old
    in
    if Set.isEmpty (Set.diff wrong start.old) then
        done

    else
        allVersions program methods { start | old = Set.union wrong start.old }



-- TREES


treesOf : Dict TypeName Core.TypeDefinition -> Trees
treesOf types =
    let
        inside =
            types |> Dict.map (\_ -> .cases >> List.concatMap (Tuple.second >> List.filterMap named) >> Set.fromList)

        reached name =
            grownBy inside (Dict.get name inside |> Maybe.withDefault Set.empty)

        all =
            inside |> Dict.map (\name _ -> reached name)

        loops =
            all |> Dict.filter Set.member |> Dict.keys |> Set.fromList

        trees =
            all |> Dict.filter (\name found -> not (Set.isEmpty (Set.intersect loops (Set.insert name found))))

        isTreeItem =
            named >> Maybe.map (\name -> Dict.member name trees) >> Maybe.withDefault False

        itemsOf ( item, kinds ) =
            ( item.index, List.map isTreeItem kinds )
    in
    types
        |> Dict.filter (\name _ -> Dict.member name trees)
        |> Dict.map (\_ info -> info.cases |> List.map itemsOf |> Dict.fromList)


named : Type -> Maybe TypeName
named kind =
    case kind of
        Named name _ ->
            Just (typeName name)

        _ ->
            Nothing


grownBy : Dict TypeName (Set TypeName) -> Set TypeName -> Set TypeName
grownBy inside found =
    let
        next =
            found |> Set.foldl (\name -> Set.union (Dict.get name inside |> Maybe.withDefault Set.empty)) found
    in
    if Set.size next == Set.size found then
        found

    else
        grownBy inside next


isTree : Trees -> Type -> Bool
isTree trees kind =
    named kind |> Maybe.map (\name -> Dict.member name trees) |> Maybe.withDefault False


{-| Whether an item of a constructor is a tree by the definition of the type.
-}
isTreeItemOf : Trees -> Core.Case -> Int -> Bool
isTreeItemOf trees item index =
    Dict.get (typeName item.owner) trees
        |> Maybe.andThen (Dict.get item.index)
        |> Maybe.andThen (List.drop index >> List.head)
        |> Maybe.withDefault False


{-| Whether a part of a new tree is new with it.
-}
isNewPart : Trees -> Place -> Bool
isNewPart trees place =
    case place of
        SubjectPlace ->
            True

        PartPlace whole (Argument item index) _ ->
            isTreeItemOf trees item index && isNewPart trees whole

        _ ->
            False


isInside : Place -> Place -> Bool
isInside outer place =
    place
        == outer
        || (case place of
                PartPlace whole _ _ ->
                    isInside outer whole

                SubjectPlace ->
                    False
           )



-- WHAT PAYS


isRecord : Type -> Bool
isRecord kind =
    case kind of
        Checked.Record _ _ ->
            True

        _ ->
            False


canChange : Trees -> Type -> Bool
canChange trees kind =
    isRecord kind || isTree trees kind


{-| Values written in the code are made once, so they are never new.
-}
isFixed : Code -> Bool
isFixed (Code _ _ op) =
    case op of
        Constant _ ->
            True

        Case _ items ->
            List.all isFixed items

        Flat.Tuple items ->
            List.all isFixed items

        ListOf items ->
            List.all isFixed items

        _ ->
            False


{-| What a method does with its locals. `passed` has those that go to a parameter of another method, and `aliases`
a new name with the old one, the last one first. A part of a tree counts as a new name for it. `makes` says
whether it makes nodes of a tree, which can then get the place of old ones.
-}
type alias Uses =
    { updated : Set Int
    , passed : List ( Int, ( Int, Int ) )
    , aliases : List ( Int, Int )
    , makes : Bool
    }


{-| The parameters that are updated where they are, by the numbers of the methods.
-}
worthReusing : Trees -> Dict Int Method -> Dict Int (Set Int)
worthReusing trees methods =
    let
        usesOf method =
            let
                found =
                    { updated = Set.empty, passed = [], aliases = [], makes = False }
                        |> Flat.fold (updatedIn trees methods) method.body

                those is =
                    method.parameters |> List.filter (.kind >> is) |> List.map .local |> Set.fromList
            in
            ( those (canChange trees)
            , if found.makes then
                { found | updated = Set.union (those (isTree trees)) found.updated }

              else
                found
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


updatedIn : Trees -> Dict Int Method -> Code -> Uses -> Uses
updatedIn trees methods (Code kind _ op) found =
    case op of
        Update (Code _ _ (Local local)) _ ->
            { found | updated = Set.insert local found.updated }

        Call id _ items ->
            case Dict.get id methods of
                Just method ->
                    let
                        given =
                            List.map2 (\parameter item -> passedTo trees id parameter item) method.parameters items
                    in
                    { found | passed = List.filterMap identity given ++ found.passed }

                Nothing ->
                    found

        Let parameter (Code _ _ (Local local)) _ ->
            { found | aliases = ( parameter.local, local ) :: found.aliases }

        Let parameter (Code _ _ (Part (Code whole _ (Local local)) _)) _ ->
            if isTree trees whole && isTree trees parameter.kind then
                { found | aliases = ( parameter.local, local ) :: found.aliases }

            else
                found

        Match (Code whole _ (Local local)) _ branches ->
            if isTree trees whole then
                let
                    parts =
                        branches |> List.concatMap Tuple.first |> List.filter (.kind >> isTree trees)
                in
                { found | aliases = List.map (\part -> ( part.local, local )) parts ++ found.aliases }

            else
                found

        Case _ (_ :: _) ->
            { found | makes = found.makes || isTree trees kind }

        _ ->
            found


passedTo : Trees -> Int -> Parameter -> Code -> Maybe ( Int, ( Int, Int ) )
passedTo trees id parameter (Code _ _ op) =
    case op of
        Local local ->
            if canChange trees parameter.kind then
                Just ( local, ( id, parameter.local ) )

            else
                Nothing

        _ ->
            Nothing



-- READING


{-| What a method does with the trees that it is given. `held` has the locals that something may have afterwards,
`passed` those that go to another method, and `parts` the parts of a tree with the tree.
-}
type alias Reads =
    { held : Set Int, passed : List ( Int, ( Int, Int ) ), parts : List ( Int, Int ) }


{-| The parameters of each method that are trees and are only read. What is given there is still new after the call.
-}
lentIn : Trees -> Dict Int Method -> Dict Int (Set Int)
lentIn trees methods =
    let
        reads =
            methods
                |> Dict.map
                    (\_ method ->
                        ( method.parameters |> List.filter (.kind >> isTree trees) |> List.map .local |> Set.fromList
                        , { held = Set.empty, passed = [], parts = [] } |> readIn trees methods method method.body
                        )
                    )
                |> Dict.filter (\_ ( found, _ ) -> not (Set.isEmpty found))
    in
    onlyRead reads (Dict.map (\_ -> Tuple.first) reads)


onlyRead : Dict Int ( Set Int, Reads ) -> Dict Int (Set Int) -> Dict Int (Set Int)
onlyRead reads known =
    let
        isKept ( _, ( id, parameter ) ) =
            not (Dict.get id known |> Maybe.map (Set.member parameter) |> Maybe.withDefault False)

        whole ( part, tree ) held =
            if Set.member part held then
                Set.insert tree held

            else
                held

        next =
            reads
                |> Dict.map
                    (\_ ( parameters, found ) ->
                        found.passed
                            |> List.filter isKept
                            |> List.foldl (Tuple.first >> Set.insert) found.held
                            |> (\held -> found.parts |> List.foldl whole held)
                            |> Set.diff parameters
                    )
    in
    if next == known then
        known

    else
        onlyRead reads next


readIn : Trees -> Dict Int Method -> Method -> Code -> Reads -> Reads
readIn trees methods method ((Code kind _ op) as code) found =
    let
        inAll items before =
            items |> List.foldl (readIn trees methods method) before

        hold locals before =
            { before | held = Set.union locals before.held }

        given id ( parameter, (Code _ _ itemOp) as item ) before =
            case itemOp of
                Local local ->
                    if isTree trees parameter.kind then
                        { before | passed = ( local, ( id, parameter.local ) ) :: before.passed }

                    else
                        hold (Set.singleton local) before

                _ ->
                    before |> readIn trees methods method item
    in
    case op of
        Local local ->
            hold (Set.singleton local) found

        Match (Code _ _ (Local local)) _ branches ->
            let
                parts =
                    branches |> List.concatMap Tuple.first |> List.filter (.kind >> isTree trees)
            in
            { found | parts = List.map (\part -> ( part.local, local )) parts ++ found.parts }
                |> inAll (List.map Tuple.second branches)

        Part (Code _ _ (Local local)) _ ->
            if isTree trees kind then
                hold (Set.singleton local) found

            else
                found

        Call id _ items ->
            case Dict.get id methods of
                Just other ->
                    List.map2 Tuple.pair other.parameters items
                        |> List.foldl (given id) (hold (localsOf other.captures) found)

                Nothing ->
                    inAll items found

        Again items ->
            List.map2 Tuple.pair method.parameters items |> List.foldl (given method.id) found

        Closure id _ ->
            hold (Dict.get id methods |> Maybe.map (.captures >> localsOf) |> Maybe.withDefault Set.empty) found

        Value id _ ->
            hold (Dict.get id methods |> Maybe.map (.captures >> localsOf) |> Maybe.withDefault Set.empty) found

        _ ->
            inAll (Flat.children code) found


localsOf : List Parameter -> Set Int
localsOf =
    List.map .local >> Set.fromList


{-| The node that a method makes, for which a caller may give it the place of one that nothing needs. Not in a
loop, as there is only one of those.
-}
spareIn : Trees -> Method -> Maybe ( Core.Case, Type )
spareIn trees method =
    let
        look ((Code kind _ op) as code) ( isLoop, found ) =
            case op of
                Again _ ->
                    ( True, found )

                Case item (_ :: _) ->
                    if isTree trees kind && not (isFixed code) then
                        ( isLoop, Just ( item, kind ) )

                    else
                        ( isLoop, found )

                _ ->
                    ( isLoop, found )
    in
    case Flat.fold look method.body ( False, Nothing ) of
        ( False, found ) ->
            found

        _ ->
            Nothing



-- METHODS


{-| The version of a method for the parameters that are new, which is made when it is first asked for.
-}
version : Program -> Method -> Set Int -> State -> ( Version, State )
version program method new state =
    case Dict.get ( method.id, Set.toList new ) state.versions of
        Just found ->
            if found.isNew && Set.member ( method.id, Set.toList new ) state.making then
                ( found, { state | trusted = Set.insert ( method.id, Set.toList new ) state.trusted } )

            else
                ( found, state )

        Nothing ->
            state |> newVersion program method new


{-| A method that calls itself finds this version while it is being made.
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

        -- Nothing asks this of a value that is never changed.
        canBeNew =
            canChange program.trees method.result

        guess =
            { id = id, isNew = canBeNew && not (Set.member key state.old), takes = False }

        ( nodes, ready ) =
            { state
                | versions = Dict.insert key guess state.versions
                , making = Set.insert key state.making
                , last = last
                , free = 0
            }
                |> spareNode program method new

        ( ( body, isNew ), after ) =
            ready |> settled program method nodes (Set.remove spare new)

        finished =
            { method
                | id = id
                , body = body
                , isTop = method.isTop && Set.isEmpty new
                , parameters =
                    method.parameters
                        ++ List.map (\{ local, kind } -> { local = local, name = "node", kind = kind }) nodes
            }

        found =
            { id = id, isNew = isNew && canBeNew, takes = List.any (\{ local } -> Set.member local after.used) nodes }
    in
    ( found
    , { after
        | versions = Dict.insert key found after.versions
        , made = finished :: after.made
        , kept = state.kept
        , lost = state.lost
        , used = state.used
        , free = state.free
        , making = state.making
        , old =
            if isNew || not canBeNew then
                after.old

            else
                Set.insert key after.old
      }
    )


{-| Among the parameters that are new, this stands for one that a version has besides: a node that nothing needs.
-}
spare : Int
spare =
    -1


spareNode : Program -> Method -> Set Int -> State -> ( List Node, State )
spareNode program method new state =
    case ( Set.member spare new, Dict.get method.id program.spares ) of
        ( True, Just ( item, kind ) ) ->
            state |> newLocal method |> Tuple.mapFirst (\local -> [ { local = local, item = item, kind = kind } ])

        _ ->
            ( [], state )


{-| A parameter that gets an old value in one round of a loop is not new in any.
-}
settled : Program -> Method -> List Node -> Set Int -> State -> ( ( Code, Bool ), State )
settled program method nodes new state =
    let
        ( made, next ) =
            { state | kept = Set.empty, lost = Set.empty, used = Set.empty }
                |> inCode program
                    { new = new, later = Set.empty, method = method, nodes = nodes, above = Dict.empty }
                    method.body
    in
    if Set.isEmpty next.lost then
        ( made, next )

    else
        settled program method nodes (Set.diff new next.lost) next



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
    if Set.isEmpty around.new then
        state |> each (inCode program around) items

    else
        state |> inGiven program around (items |> List.map (Tuple.pair False))


{-| The same with whether each item is only read by what gets it. An item that is just a name is looked at after
all others. It is not written to before those are worked out, so it doesn't matter that they read it.
-}
inGiven : Program -> Around -> List ( Bool, Code ) -> State -> ( List ( Code, Bool ), State )
inGiven program around items state =
    let
        numbered =
            items |> List.indexedMap Tuple.pair

        names =
            numbered |> List.filter (Tuple.second >> Tuple.second >> isName)

        besideAll =
            besides program around (List.map Tuple.second items)

        besideNames =
            besides program around (List.map (Tuple.second >> Tuple.second) names)

        ( worked, afterWork ) =
            state
                |> each
                    (\( index, ( _, item ) ) ->
                        inCode program (besideAll item) item
                            >> Tuple.mapFirst (Tuple.pair index)
                    )
                    (numbered |> List.filter (Tuple.second >> Tuple.second >> isName >> not))

        ( withNames, next ) =
            afterWork
                |> each
                    (\( index, ( isRead, item ) ) ->
                        inName program (besideNames item) isRead item
                            >> Tuple.mapFirst (Tuple.pair index)
                    )
                    names
    in
    ( worked ++ withNames |> List.sortBy Tuple.first |> List.map Tuple.second, next )


{-| The surroundings of one of these items: all others are still needed. What each of them names is worked out
once, because a list can have thousands.
-}
besides : Program -> Around -> List Code -> Code -> Around
besides program around items =
    let
        localsIn code =
            mentions program code Set.empty

        users =
            items |> List.foldl (localsIn >> count) Dict.empty

        count locals found =
            locals |> Set.foldl (\local -> Dict.update local (Maybe.withDefault 0 >> (+) 1 >> Just)) found

        everything =
            users |> Dict.foldl (\local _ -> Set.insert local) around.later

        isOnlyHere local =
            Dict.get local users == Just 1 && not (Set.member local around.later)
    in
    if List.length items < 2 then
        \_ -> around

    else
        \code -> { around | later = localsIn code |> Set.filter isOnlyHere |> Set.foldl Set.remove everything }


isName : Code -> Bool
isName (Code _ _ op) =
    case op of
        Local _ ->
            True

        _ ->
            False


{-| A tree that is only read is still new afterwards.
-}
inName : Program -> Around -> Bool -> Code -> State -> ( ( Code, Bool ), State )
inName program around isRead item state =
    if isRead then
        ( ( item, False ), state )

    else
        state |> inCode program around item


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
            if canMove around local state then
                ( ( code, True ), { state | used = Set.insert local state.used } )

            else
                ( ( code, False ), keep (family around local) state )

        Part (Code whole _ (Local local)) _ ->
            if isTree program.trees whole && isTree program.trees kind then
                ( ( code, False ), keep (family around local) state )

            else
                ( ( code, False ), state )

        Part target step ->
            parts False (first code (\item -> Part item step)) [ target ]

        Value id _ ->
            case Dict.get id program.methods |> Maybe.map .body of
                Just (Code _ _ ((Case _ items) as made)) ->
                    if isTree program.trees kind && isSmall items then
                        state |> inCode program around (Code kind site made)

                    else
                        ( ( code, False ), state )

                _ ->
                    ( ( code, False ), keep (captures program id) state )

        Closure id _ ->
            ( ( code, False ), keep (captures program id) state )

        Call id given items ->
            case Dict.get id program.methods |> Maybe.andThen isHandedOn of
                Just ( view, types ) ->
                    let
                        direct =
                            External view (List.map (Flat.substitute given) types) items
                    in
                    if Set.member view folds && not (Dict.isEmpty program.trees) then
                        state |> inCode program around (Code kind site direct)

                    else
                        called program around id given items state |> withKind kind site

                Nothing ->
                    called program around id given items state |> withKind kind site

        Again items ->
            state
                |> inItems program around items
                |> (\( made, next ) -> next |> looped around made |> Tuple.pair made)
                |> Tuple.mapFirst (List.map Tuple.first >> Again)
                |> here True

        External view types items ->
            case folded program around view items state of
                Just ( ( made, isNew ), next ) ->
                    ( External view types made, next ) |> here isNew

                Nothing ->
                    parts False (External view types) items

        Case item items ->
            state |> inItems program around items |> node program around code item |> withKind kind site

        Reuse _ _ _ ->
            ( ( code, True ), state )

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
                ( ( item, inside ), afterItem ) =
                    state |> inValue program around parameter value body

                ( ( made, isNewBody ), next ) =
                    afterItem |> inCode program inside body
            in
            ( Let parameter item made, next ) |> here isNewBody

        Match ((Code whole _ (Local local)) as subject) tree branches ->
            if isTree program.trees whole then
                state |> matched program around local subject tree branches |> withKind kind site

            else
                state |> plainMatch program around subject tree branches |> withKind kind site

        Match subject tree branches ->
            state |> plainMatch program around subject tree branches |> withKind kind site

        Constant _ ->
            ( ( code, False ), state )

        Overwrite _ _ ->
            ( ( code, True ), state )

        Impossible _ ->
            ( ( code, True ), state )

        -- `Marks` makes the other forms, and that does the work of this step in another way.
        _ ->
            ( ( code, False ), state )


{-| The value of a local, and what is around the code that has it. A pattern with only one constructor, as `(Set
dict)`, comes as a part of a tree with a name. That part is new when the tree is.
-}
inValue : Program -> Around -> Parameter -> Code -> Code -> State -> ( ( Code, Around ), State )
inValue program around parameter value body state =
    let
        plain () =
            let
                ( ( item, isNew ), next ) =
                    state |> inCode program (needing program [ body ] around) value
            in
            if isNew && canChange program.trees parameter.kind then
                ( ( item, { around | new = Set.insert parameter.local around.new } ), next )

            else
                ( ( item, around ), next )
    in
    case value of
        Code _ _ (Part (Code whole _ (Local local)) (Argument item index)) ->
            if
                isTreeItemOf program.trees item index
                    && isTree program.trees parameter.kind
                    && Set.member local around.new
                    && not (Set.member local state.kept || Set.member local state.used)
            then
                ( ( value
                  , { around
                        | new = Set.insert parameter.local around.new
                        , above = Dict.insert parameter.local local around.above
                        , nodes = { local = local, item = item, kind = whole } :: around.nodes
                    }
                  )
                , state
                )

            else
                plain ()

        _ ->
            plain ()


plainMatch : Program -> Around -> Code -> Tree -> List ( List Parameter, Code ) -> State -> ( ( Op, Bool ), State )
plainMatch program around ((Code whole site _) as subject) tree branches state =
    let
        bodies =
            List.map Tuple.second branches

        ( ( item, isNew ), afterItem ) =
            state |> inCode program (needing program bodies around) subject
    in
    if isNew && isTree program.trees whole && not (isMade subject) then
        let
            ( local, withLocal ) =
                afterItem |> newLocal around.method

            ( ( op, isNewMatch ), next ) =
                withLocal
                    |> matched program
                        { around | new = Set.insert local around.new }
                        local
                        (Code whole site (Local local))
                        tree
                        branches

            wholeMatch =
                Code (kindOfBranches whole branches) site op
        in
        ( ( Let { local = local, name = "node", kind = whole } item wholeMatch, isNewMatch ), next )

    else
        let
            ( made, next ) =
                afterItem |> inBranches program around bodies
        in
        ( ( Match item tree (List.map2 (\( parameters, _ ) ( body, _ ) -> ( parameters, body )) branches made)
          , List.all Tuple.second made
          )
        , next
        )


{-| A node that is only made to be matched on is not kept anywhere, so there is no place to get.
-}
isMade : Code -> Bool
isMade (Code _ _ op) =
    case op of
        Case _ _ ->
            True

        _ ->
            False


kindOfBranches : Type -> List ( List Parameter, Code ) -> Type
kindOfBranches otherwise branches =
    case branches of
        ( _, Code kind _ _ ) :: _ ->
            kind

        [] ->
            otherwise


withKind : Type -> Int -> ( ( Op, Bool ), State ) -> ( ( Code, Bool ), State )
withKind kind site =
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
                    { now | kept = state.kept, used = state.used } |> inCode program around body
            in
            ( made, ( both next kept, next ) )

        ( all, ( byAny, after ) ) =
            ( state, state ) |> each one bodies
    in
    ( all, { after | kept = byAny.kept, used = byAny.used } )


{-| What either of two branches has kept and used.
-}
both : State -> State -> State
both next before =
    { before | kept = Set.union next.kept before.kept, used = Set.union next.used before.used }



-- NODES


{-| A tree, the trees that it is a part of, and those that are parts of it.
-}
family : Around -> Int -> Set Int
family around local =
    Set.insert local (Set.union (allAbove around local) (allBelow around local))


allAbove : Around -> Int -> Set Int
allAbove around local =
    case Dict.get local around.above of
        Just whole ->
            Set.insert whole (allAbove around whole)

        Nothing ->
            Set.empty


allBelow : Around -> Int -> Set Int
allBelow around local =
    around.above |> Dict.keys |> List.filter (allAbove around >> Set.member local) |> Set.fromList


{-| Whether a local is new, and nothing but this place needs it, a part of it, or what it is a part of.
-}
canMove : Around -> Int -> State -> Bool
canMove around local state =
    Set.member local around.new
        && not (Set.member local state.kept || Set.member local state.used)
        && (if Dict.isEmpty around.above then
                not (Set.member local around.later)

            else
                Set.isEmpty (Set.intersect (family around local) around.later)
           )


{-| The nodes that a new one of this kind can get the place of.
-}
nodesFor : Around -> Core.Case -> Type -> State -> List Node
nodesFor around item kind state =
    let
        isNeeded local =
            Set.member local state.used
                || Set.member local state.kept
                || not (Set.isEmpty (Set.intersect (Set.insert local (allAbove around local)) around.later))
    in
    around.nodes |> List.filter (\old -> old.item == item && old.kind == kind && not (isNeeded old.local))


{-| Whether a node has nothing in it but empty trees, as `Set.empty`. That is where a tree begins, so it is made
each time. Any other node that is all written in the code is made once.
-}
isSmall : List Code -> Bool
isSmall =
    List.all
        (\(Code _ _ op) ->
            case op of
                Case _ [] ->
                    True

                _ ->
                    False
        )


{-| A constructor whose items are done. It gets the place of a node that nothing needs, if there is one.
-}
node : Program -> Around -> Code -> Core.Case -> ( List ( Code, Bool ), State ) -> ( ( Op, Bool ), State )
node program around ((Code kind _ _) as code) item ( made, state ) =
    let
        items =
            List.map Tuple.first made

        isWhole =
            made
                |> List.indexedMap (\index ( _, isNew ) -> isNew || not (isTreeItemOf program.trees item index))
                |> List.all identity
    in
    if List.isEmpty items || not (isTree program.trees kind) then
        ( ( Case item items, True ), state )

    else if isSmall items then
        ( ( Reuse 0 item items, True ), state )

    else if isFixed code then
        ( ( Case item items, False ), state )

    else
        case nodesFor around item kind state of
            old :: _ ->
                ( ( Reuse old.local item items, isWhole ), { state | used = Set.insert old.local state.used } )

            [] ->
                ( ( Case item items, isWhole ), state )


{-| The first number that no local of the method has, for one that this step adds.
-}
newLocal : Method -> State -> ( Int, State )
newLocal method state =
    let
        most parameters found =
            parameters |> List.map .local |> List.foldl max found

        highest (Code _ _ op) found =
            case op of
                Local local ->
                    max local found

                Let parameter _ _ ->
                    max parameter.local found

                Match _ _ branches ->
                    branches |> List.foldl (Tuple.first >> most) found

                _ ->
                    found

        free =
            if state.free > 0 then
                state.free

            else
                1 + Flat.fold highest method.body (most (method.captures ++ method.parameters) 0)
    in
    ( free, { state | free = free + 1 } )


{-| What a leaf of a match knows: the places of its parameters, and the constructor that each node above it has.
-}
type alias Ending =
    { places : List Place, nodes : List ( Place, Core.Case ) }


leavesOf : Int -> Tree -> List Ending
leavesOf index tree =
    leavesBelow index [] tree []


leavesBelow : Int -> List ( Place, Core.Case ) -> Tree -> List Ending -> List Ending
leavesBelow index nodes tree found =
    case tree of
        Leaf at places ->
            if at == index then
                { places = places, nodes = nodes } :: found

            else
                found

        Switch place cases otherwise ->
            let
                below ( test, next ) =
                    case test of
                        Core.CaseTest item ->
                            if item.arity > 0 then
                                leavesBelow index (( place, item ) :: nodes) next

                            else
                                leavesBelow index nodes next

                        _ ->
                            leavesBelow index nodes next
            in
            cases
                |> List.foldl below
                    (otherwise
                        |> Maybe.map (\rest -> leavesBelow index nodes rest found)
                        |> Maybe.withDefault found
                    )

        Stuck _ ->
            found


{-| Which parameters of a branch are new when the subject is, and the nodes that nothing else has then. If a
parameter is a part of another one, neither is new, as each would be a way to change the other.
-}
partsOf : Trees -> List Ending -> ( List Bool, List ( Place, Core.Case ) )
partsOf trees leaves =
    let
        newIn leaf =
            List.map (isNewPart trees) leaf.places

        places leaf =
            List.map2 Tuple.pair leaf.places (newIn leaf) |> List.filter Tuple.second |> List.map Tuple.first

        isApart found =
            found
                |> List.indexedMap Tuple.pair
                |> List.all
                    (\( index, place ) ->
                        found
                            |> List.indexedMap Tuple.pair
                            |> List.all (\( other, outer ) -> other == index || not (isInside outer place))
                    )

        freeIn leaf =
            leaf.nodes
                |> List.filter
                    (\( place, _ ) ->
                        isNewPart trees place && not (List.any (\part -> isInside part place) (places leaf))
                    )
    in
    case leaves of
        [] ->
            ( [], [] )

        one :: rest ->
            if List.all (places >> isApart) leaves then
                ( rest |> List.foldl (newIn >> List.map2 (\isOne other -> isOne && other)) (newIn one)
                , rest |> List.foldl (\leaf -> List.filter (\found -> List.member found (freeIn leaf))) (freeIn one)
                )

            else
                ( List.map (\_ -> False) one.places, [] )


{-| A match on a tree that has a name. In a branch that does not name it again, its parts are new when it is.
-}
matched :
    Program
    -> Around
    -> Int
    -> Code
    -> Tree
    -> List ( List Parameter, Code )
    -> State
    -> ( ( Op, Bool ), State )
matched program around local ((Code whole _ _) as subject) tree branches state =
    let
        isNew =
            Set.member local around.new && not (Set.member local state.kept || Set.member local state.used)

        one ( index, ( parameters, body ) ) ( sofar, treeNow, now ) =
            let
                before =
                    { now | kept = state.kept, used = state.used }

                ( ( branch, isNewBranch, changedTree ), next ) =
                    before |> inBranch program around local whole isNew index treeNow parameters body
            in
            ( ( branch, isNewBranch ), ( both next sofar, changedTree, next ) )

        ( made, ( byAny, newTree, after ) ) =
            ( state, tree, state ) |> each one (List.indexedMap Tuple.pair branches)
    in
    ( ( Match subject newTree (List.map Tuple.first made), List.all Tuple.second made )
    , { after | kept = byAny.kept, used = byAny.used }
    )


inBranch :
    Program
    -> Around
    -> Int
    -> Type
    -> Bool
    -> Int
    -> Tree
    -> List Parameter
    -> Code
    -> State
    -> ( ( ( List Parameter, Code ), Bool, Tree ), State )
inBranch program around local whole isNew index tree parameters body state =
    let
        ( areNew, free ) =
            partsOf program.trees (leavesOf index tree)

        newParameters =
            List.map2 Tuple.pair parameters areNew
                |> List.filter (\( parameter, isPart ) -> isPart && isTree program.trees parameter.kind)
                |> List.map (Tuple.first >> .local)
    in
    if isNew then
        let
            ( nodes, withNames ) =
                state |> each (nodeAt around local whole) free

            inside =
                { around
                    | new = Set.union (Set.fromList newParameters) around.new
                    , nodes = List.map Tuple.first nodes ++ around.nodes
                    , above =
                        newParameters
                            ++ (nodes |> List.map (Tuple.first >> .local) |> List.filter ((/=) local))
                            |> List.foldl (\part -> Dict.insert part local) around.above
                }

            ( ( made, isNewBody ), next ) =
                withNames |> inCode program inside body

            taken =
                nodes |> List.filter (\( found, place ) -> place /= SubjectPlace && Set.member found.local next.used)

            extra =
                taken |> List.map (\( found, _ ) -> { local = found.local, name = "node", kind = found.kind })
        in
        ( ( ( parameters ++ extra, made ), isNewBody, tree |> withPlaces index (List.map Tuple.second taken) ), next )

    else
        let
            ( ( made, isNewBody ), next ) =
                state |> inCode program around body
        in
        ( ( ( parameters, made ), isNewBody, tree ), next )


{-| The node of a subject has the subject's name. One below it gets a name, for when it is used.
-}
nodeAt : Around -> Int -> Type -> ( Place, Core.Case ) -> State -> ( ( Node, Place ), State )
nodeAt around local whole ( place, item ) state =
    case place of
        SubjectPlace ->
            ( ( { local = local, item = item, kind = whole }, place ), state )

        PartPlace _ _ kind ->
            state
                |> newLocal around.method
                |> Tuple.mapFirst (\name -> ( { local = name, item = item, kind = kind }, place ))


withPlaces : Int -> List Place -> Tree -> Tree
withPlaces index more tree =
    if List.isEmpty more then
        tree

    else
        case tree of
            Leaf at places ->
                if at == index then
                    Leaf at (places ++ more)

                else
                    tree

            Switch place cases otherwise ->
                Switch place
                    (cases |> List.map (Tuple.mapSecond (withPlaces index more)))
                    (otherwise |> Maybe.map (withPlaces index more))

            Stuck _ ->
                tree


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


called : Program -> Around -> Int -> Flat.Given -> List Code -> State -> ( ( Op, Bool ), State )
called program around id given items state =
    let
        held =
            captures program id
    in
    case Dict.get id program.methods of
        Just method ->
            let
                ( made, next ) =
                    state |> inArguments program { around | later = Set.union held around.later } method items

                new =
                    List.map2 Tuple.pair method.parameters made
                        |> List.filter (\( parameter, ( _, isNew ) ) -> isNew && isWorth program id parameter)
                        |> List.map (\( parameter, _ ) -> parameter.local)
                        |> Set.fromList

                ( ( chosen, more ), after ) =
                    next |> keep held |> withSpareNode program around method given new
            in
            ( ( Call chosen.id given (List.map Tuple.first made ++ more), chosen.isNew ), after )

        Nothing ->
            state
                |> inItems program around items
                |> Tuple.mapFirst (\made -> ( Call id given (List.map Tuple.first made), False ))


{-| The version for the parameters that are new. It gets a node too, when there is one that it can use.
-}
withSpareNode : Program -> Around -> Method -> Flat.Given -> Set Int -> State -> ( ( Version, List Code ), State )
withSpareNode program around method given new state =
    let
        plain before =
            before |> version program method new |> Tuple.mapFirst (\chosen -> ( chosen, [] ))

        nodes =
            if method.id == around.method.id || Set.member method.id program.areas then
                []

            else
                case Dict.get method.id program.spares of
                    Just ( item, kind ) ->
                        nodesFor around item (Flat.substitute given kind) state

                    Nothing ->
                        []
    in
    case nodes of
        old :: _ ->
            let
                ( chosen, next ) =
                    state |> version program method (Set.insert spare new)
            in
            if chosen.takes then
                ( ( chosen, [ Code old.kind 0 (Local old.local) ] ), { next | used = Set.insert old.local next.used } )

            else
                plain next

        [] ->
            plain state


{-| As `inItems`. What a method both reads and makes nodes from is given to it, if nothing needs it afterwards.
-}
inArguments : Program -> Around -> Method -> List Code -> State -> ( List ( Code, Bool ), State )
inArguments program around method items state =
    let
        lent =
            Dict.get method.id program.lent |> Maybe.withDefault Set.empty

        isRead parameter (Code _ _ op) =
            case op of
                Local local ->
                    Set.member parameter.local lent
                        && not (isWorth program method.id parameter && canMove afterOthers local state)

                _ ->
                    False

        afterOthers =
            around |> needing program (items |> List.filter (isName >> not))
    in
    if Set.isEmpty around.new then
        state |> each (inCode program around) items

    else
        state
            |> inGiven program
                around
                (List.map2 (\parameter item -> ( isRead parameter item, item )) method.parameters items)


{-| A method that only hands its arguments to something from outside Elm, as `List.foldl` does.
-}
isHandedOn : Method -> Maybe ( String, List Type )
isHandedOn method =
    case method.body of
        Code _ _ (External view types items) ->
            if List.map (.local >> Local) method.parameters == List.map (\(Code _ _ op) -> op) items then
                Just ( view, types )

            else
                Nothing

        _ ->
            Nothing


{-| A loop over a list that hands a value on from item to item. Only the loop has that, so a new one stays new
when the function gives a new one each time.
-}
folded :
    Program
    -> Around
    -> String
    -> List Code
    -> State
    -> Maybe ( ( List Code, Bool ), State )
folded program around view items state =
    case ( Set.member view folds && not (Dict.isEmpty program.trees), items ) of
        ( True, ((Code functionKind functionSite (Closure id given)) as function) :: start :: rest ) ->
            case Dict.get id program.methods |> Maybe.map (\method -> ( method, method.parameters )) of
                Just ( method, [ _, handed ] ) ->
                    let
                        ( ( first_, isNew ), afterStart ) =
                            state |> inCode program (needing program (function :: rest) around) start

                        ( others, next ) =
                            afterStart
                                |> inItems program (needing program [ start ] around) rest
                                |> Tuple.mapSecond (keep (captures program id))

                        ( chosen, after ) =
                            next |> version program method (Set.singleton handed.local)
                    in
                    if isNew && isWorth program id handed && not (Set.member ( id, [ handed.local ] ) state.old) then
                        if chosen.isNew then
                            Just
                                ( ( Code functionKind functionSite (Closure chosen.id given)
                                        :: first_
                                        :: List.map Tuple.first others
                                  , True
                                  )
                                , after
                                )

                        else
                            Nothing

                    else
                        Nothing

                _ ->
                    Nothing

        _ ->
            Nothing


isWorth : Program -> Int -> Parameter -> Bool
isWorth program id parameter =
    not (Set.member id program.areas)
        && (Dict.get id program.worth |> Maybe.map (Set.member parameter.local) |> Maybe.withDefault False)


folds : Set String
folds =
    Set.fromList
        [ "Elm.Kernel.List.foldl", "Elm.Kernel.List.foldRange", "Elm.Kernel.List.foldReversed" ]
