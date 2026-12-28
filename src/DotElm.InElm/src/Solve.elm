module Solve exposing
    ( Arena
    , Failure(..)
    , Rest(..)
    , create
    , final
    , free
    , fresh
    , frozen
    , generalise
    , instantiate
    , isOpenAt
    , next
    , poison
    , record
    , root
    , settled
    , skolemise
    , skolemiseUsing
    , unify
    )

{-| Makes types equal, and remembers what that says about their variables.

An arena has the variables of one group of definitions at the top of a module. No later group can mention them, so it
starts an arena of its own, which stays small. Nothing in an arena is changed in place: whoever wants to go back to
what was known before keeps the arena from before.

-}

import Bitwise
import Checked exposing (..)
import Dict exposing (Dict)
import TypeText


{-| `cells` has room for the variables from `first` on, and `count` of them are in use.
-}
type alias Arena =
    { first : Int, count : Int, height : Int, cells : Cells }


{-| A tree in which two bits of a variable's place choose the branch at each height. A leaf is what is known of one
variable. `Linked` is a variable that stands for something else, and `Settled` one whose type has nothing left to look
up. A free one has the level of its scope, its rank, what it must satisfy, whether it can only be a record, and whether
it is rigid: one that a signature names, which can be nothing else.
-}
type Cells
    = Unused
    | Branch Cells Cells Cells Cells
    | Linked Type
    | Settled Type
    | Free Int Int Constraint Bool Bool


{-| Why two types cannot be equal, with the variables that the message mentions.
-}
type Failure
    = Mismatch Type Type (List VariableInfo)
    | Infinite Int Type (List VariableInfo)


type Outcome
    = Agreed Arena
    | Clash
    | Loop Int Type Arena


create : Int -> Arena
create first =
    { first = first, count = 0, height = 0, cells = Unused }


{-| The number of the next variable.
-}
next : Arena -> Int
next arena =
    arena.first + arena.count


fresh : Int -> Constraint -> Bool -> Bool -> Arena -> ( Int, Arena )
fresh level constraint recordOnly rigid arena =
    let
        { first, count, height, cells } =
            arena

        cell =
            Free level 0 constraint recordOnly rigid
    in
    ( first + count
    , if Bitwise.shiftRightBy height count == 0 then
        { first = first, count = count + 1, height = height, cells = put height count cell cells }

      else
        { first = first
        , count = count + 1
        , height = height + 2
        , cells = put (height + 2) count cell (Branch cells Unused Unused Unused)
        }
    )


cellOf : Int -> Arena -> Cells
cellOf id arena =
    find arena.height (id - arena.first) arena.cells


find : Int -> Int -> Cells -> Cells
find height place cells =
    case cells of
        Branch one two three four ->
            let
                below =
                    height - 2
            in
            case Bitwise.and 3 (Bitwise.shiftRightBy below place) of
                0 ->
                    find below place one

                1 ->
                    find below place two

                2 ->
                    find below place three

                _ ->
                    find below place four

        _ ->
            cells


put : Int -> Int -> Cells -> Cells -> Cells
put height place cell cells =
    if height == 0 then
        cell

    else
        case cells of
            Branch one two three four ->
                let
                    below =
                        height - 2
                in
                case Bitwise.and 3 (Bitwise.shiftRightBy below place) of
                    0 ->
                        Branch (put below place cell one) two three four

                    1 ->
                        Branch one (put below place cell two) three four

                    2 ->
                        Branch one two (put below place cell three) four

                    _ ->
                        Branch one two three (put below place cell four)

            _ ->
                put height place cell (Branch Unused Unused Unused Unused)


write : Int -> Cells -> Arena -> Arena
write id cell arena =
    { arena | cells = put arena.height (id - arena.first) cell arena.cells }



-- WHAT IS KNOWN OF A TYPE


{-| The outermost part of a type, followed through what is known so far. A record with only a remainder is that
remainder.
-}
root : Type -> Arena -> Type
root kind arena =
    case kind of
        Variable id ->
            case cellOf id arena of
                Linked target ->
                    root target arena

                Settled target ->
                    target

                _ ->
                    kind

        Record fields (Just tail) ->
            if Dict.isEmpty fields then
                root (Variable tail) arena

            else
                kind

        _ ->
            kind


type Tail
    = Closed
    | Open Int
    | Broken (List String)


{-| Every known field, and what follows them. A field nearer the outside hides one of the same name further in.
-}
flatten : Dict String Type -> Maybe Int -> Arena -> ( Dict String Type, Tail )
flatten fields tail arena =
    case tail of
        Nothing ->
            ( fields, Closed )

        Just id ->
            case root (Variable id) arena of
                Variable other ->
                    ( fields, Open other )

                Record inner after ->
                    flatten (Dict.union fields inner) after arena

                Poison ids ->
                    ( fields, Broken ids )

                -- Nothing else can become the rest of a record.
                _ ->
                    ( fields, Closed )


freeze : Type -> Arena -> Type
freeze kind arena =
    case root kind arena of
        Named name arguments ->
            Named name (arguments |> List.map (\item -> freeze item arena))

        Function argument result ->
            Function (freeze argument arena) (freeze result arena)

        Tuple items ->
            Tuple (items |> List.map (\item -> freeze item arena))

        Record fields tail ->
            let
                ( known, last ) =
                    flatten fields tail arena
            in
            closeRecord (known |> Dict.map (\_ item -> freeze item arena)) last

        other ->
            other


closeRecord : Dict String Type -> Tail -> Type
closeRecord fields tail =
    case tail of
        Closed ->
            Record fields Nothing

        Open id ->
            Record fields (Just id)

        Broken ids ->
            Poison ids


type Rest
    = None
    | Extendable
    | Fixed
    | Unknown


{-| The fields a record is known to have so far, and whether it could still turn out to have others.
-}
record : Dict String Type -> Maybe Int -> Arena -> ( Dict String Type, Rest )
record fields tail arena =
    let
        ( known, last ) =
            flatten fields tail arena
    in
    case last of
        Closed ->
            ( known, None )

        Broken _ ->
            ( known, Unknown )

        Open id ->
            if isRigid (cellOf id arena) then
                ( known, Fixed )

            else
                ( known, Extendable )


isRigid : Cells -> Bool
isRigid cell =
    case cell of
        Free _ _ _ _ rigid ->
            rigid

        _ ->
            False



-- ONCE NOTHING MORE WILL BE LEARNED


{-| Looks up once what each variable stands for in the end, so that whatever shares a variable shares its type.
-}
settled : Arena -> Arena
settled arena =
    List.range arena.first (next arena - 1) |> List.foldl (\id now -> settleVariable id now |> Tuple.second) arena


settleVariable : Int -> Arena -> ( Type, Arena )
settleVariable id arena =
    case cellOf id arena of
        Settled kind ->
            ( kind, arena )

        Linked (Variable other) ->
            settleVariable other arena

        Linked target ->
            if isLeaf target then
                ( target, arena )

            else
                let
                    ( kind, after ) =
                        settle target arena
                in
                ( kind, after |> write id (Settled kind) )

        _ ->
            ( Variable id, arena )


isLeaf : Type -> Bool
isLeaf kind =
    case kind of
        Named _ [] ->
            True

        Unit ->
            True

        Poison _ ->
            True

        _ ->
            False


settle : Type -> Arena -> ( Type, Arena )
settle kind arena =
    case kind of
        Variable id ->
            settleVariable id arena

        Named _ [] ->
            ( kind, arena )

        Named name arguments ->
            arena |> each settle arguments |> Tuple.mapFirst (Named name)

        Function argument result ->
            let
                ( before, after ) =
                    settle argument arena
            in
            settle result after |> Tuple.mapFirst (Function before)

        Tuple items ->
            arena |> each settle items |> Tuple.mapFirst Tuple

        Record _ _ ->
            case root kind arena of
                Record fields tail ->
                    let
                        ( known, last ) =
                            flatten fields tail arena

                        field ( name, item ) now =
                            settle item now |> Tuple.mapFirst (Tuple.pair name)
                    in
                    arena
                        |> each field (Dict.toList known)
                        |> Tuple.mapFirst (\items -> closeRecord (Dict.fromList items) last)

                other ->
                    settle other arena

        _ ->
            ( kind, arena )


{-| A type with what its variables stand for in an arena that is settled.
-}
final : Arena -> Type -> Type
final arena kind =
    case kind of
        Variable id ->
            finalVariable arena id

        Named _ [] ->
            kind

        Named name arguments ->
            Named name (arguments |> List.map (final arena))

        Function argument result ->
            Function (final arena argument) (final arena result)

        Tuple items ->
            Tuple (items |> List.map (final arena))

        Record _ _ ->
            case root kind arena of
                Record fields tail ->
                    let
                        ( known, last ) =
                            flatten fields tail arena
                    in
                    closeRecord (known |> Dict.map (\_ item -> final arena item)) last

                other ->
                    final arena other

        _ ->
            kind


finalVariable : Arena -> Int -> Type
finalVariable arena id =
    case cellOf id arena of
        Settled kind ->
            kind

        Linked (Variable other) ->
            finalVariable arena other

        Linked kind ->
            -- Only what has no parts is left like this.
            kind

        _ ->
            Variable id


{-| The variables that nothing was found out about.
-}
free : Arena -> List VariableInfo
free arena =
    List.range arena.first (next arena - 1) |> List.filterMap (\id -> describe id (cellOf id arena))


describe : Int -> Cells -> Maybe VariableInfo
describe id cell =
    case cell of
        Free _ _ constraint recordOnly _ ->
            Just { id = id, constraint = constraint, recordOnly = recordOnly }

        _ ->
            Nothing


{-| The variables of a frozen type in the order a reader meets them.
-}
variablesOf : List Type -> List Int
variablesOf kinds =
    kinds |> List.foldl gather [] |> List.reverse


gather : Type -> List Int -> List Int
gather kind found =
    let
        add id =
            if List.member id found then
                found

            else
                id :: found
    in
    case kind of
        Variable id ->
            add id

        Named _ items ->
            items |> List.foldl gather found

        Tuple items ->
            items |> List.foldl gather found

        Function argument result ->
            found |> gather argument |> gather result

        Record fields tail ->
            fields |> Dict.foldl (\_ item -> gather item) (tail |> Maybe.map add |> Maybe.withDefault found)

        _ ->
            found


{-| A type as it is known now, with the variables it mentions.
-}
frozen : Type -> Arena -> ( Type, List VariableInfo )
frozen kind arena =
    let
        now =
            freeze kind arena
    in
    ( now, described [ now ] arena )


described : List Type -> Arena -> List VariableInfo
described kinds arena =
    variablesOf kinds |> List.filterMap (\id -> describe id (cellOf id arena))



-- MAKING TYPES EQUAL


{-| The constraint that means both, if anything could satisfy it.
-}
meet : Constraint -> Constraint -> Maybe Constraint
meet left right =
    case ( left, right ) of
        ( Unconstrained, _ ) ->
            Just right

        ( _, Unconstrained ) ->
            Just left

        ( Number, Comparable ) ->
            Just Number

        ( Comparable, Number ) ->
            Just Number

        ( Number, Number ) ->
            Just Number

        ( Number, _ ) ->
            Nothing

        ( _, Number ) ->
            Nothing

        ( Comparable, Comparable ) ->
            Just Comparable

        ( Appendable, Appendable ) ->
            Just Appendable

        -- Any two of comparable, appendable and compappend that differ.
        _ ->
            Just CompAppend


andThen : (Arena -> Outcome) -> Outcome -> Outcome
andThen step outcome =
    case outcome of
        Agreed arena ->
            step arena

        failed ->
            failed


all : (item -> Arena -> Outcome) -> List item -> Arena -> Outcome
all step items arena =
    case items of
        [] ->
            Agreed arena

        item :: rest ->
            case step item arena of
                Agreed after ->
                    all step rest after

                failed ->
                    failed


agreedIf : Bool -> Arena -> Outcome
agreedIf holds arena =
    if holds then
        Agreed arena

    else
        Clash


{-| Requires that a type satisfies a constraint, passing it on to the parts it depends on.
-}
constrain : Constraint -> Type -> Arena -> Outcome
constrain needed kind arena =
    case needed of
        Unconstrained ->
            Agreed arena

        _ ->
            constrainPart needed kind arena


constrainPart : Constraint -> Type -> Arena -> Outcome
constrainPart needed kind arena =
    case root kind arena of
        Poison _ ->
            Agreed arena

        Variable id ->
            constrainVariable needed id (cellOf id arena) arena

        Named name arguments ->
            if TypeText.primitive name then
                constrainPrimitive needed name.name arguments arena

            else
                Clash

        Tuple items ->
            if needed == Comparable then
                arena |> all (constrain needed) items

            else
                Clash

        _ ->
            Clash


constrainVariable : Constraint -> Int -> Cells -> Arena -> Outcome
constrainVariable needed id cell arena =
    case cell of
        Free level rank constraint recordOnly rigid ->
            case meet constraint needed of
                Just met ->
                    if met == constraint then
                        Agreed arena

                    else if rigid || recordOnly then
                        Clash

                    else
                        Agreed (arena |> write id (Free level rank met recordOnly rigid))

                Nothing ->
                    Clash

        _ ->
            Agreed arena


constrainPrimitive : Constraint -> String -> List Type -> Arena -> Outcome
constrainPrimitive needed name arguments arena =
    case name of
        "Int" ->
            arena |> agreedIf (needed == Number || needed == Comparable)

        "Float" ->
            arena |> agreedIf (needed == Number || needed == Comparable)

        "Char" ->
            arena |> agreedIf (needed == Comparable)

        "String" ->
            arena |> agreedIf (needed /= Number)

        "List" ->
            case ( needed, arguments ) of
                ( Appendable, _ ) ->
                    Agreed arena

                ( Number, _ ) ->
                    Clash

                ( _, [ item ] ) ->
                    arena |> constrain Comparable item

                _ ->
                    Clash

        _ ->
            Clash


{-| Prepares a type, part of `whole`, to replace a variable: it must not contain the variable, nor a rigid variable that
belongs to an inner scope, and its own variables now live as far out as the one they replace.
-}
admit : Int -> Int -> Type -> Type -> Arena -> Outcome
admit id level whole kind arena =
    case root kind arena of
        Variable other ->
            if other == id then
                Loop id whole arena

            else
                case cellOf other arena of
                    Free otherLevel rank constraint recordOnly rigid ->
                        if otherLevel <= level then
                            Agreed arena

                        else if rigid then
                            Clash

                        else
                            Agreed (arena |> write other (Free level rank constraint recordOnly rigid))

                    _ ->
                        Agreed arena

        Named _ [] ->
            Agreed arena

        Named _ items ->
            arena |> all (admit id level whole) items

        Tuple items ->
            arena |> all (admit id level whole) items

        Function argument result ->
            arena |> admit id level whole argument |> andThen (admit id level whole result)

        Record fields tail ->
            (case tail of
                Just rest ->
                    arena |> admit id level whole (Variable rest)

                Nothing ->
                    Agreed arena
            )
                |> andThen (all (admit id level whole) (Dict.values fields))

        _ ->
            Agreed arena


{-| Gives a free variable a type that is not a variable.
-}
assign : Int -> Type -> Arena -> Outcome
assign id kind arena =
    case cellOf id arena of
        Free level _ constraint recordOnly rigid ->
            case kind of
                Poison _ ->
                    if rigid then
                        Agreed arena

                    else
                        Agreed (arena |> write id (Linked kind))

                _ ->
                    if rigid then
                        Clash

                    else
                        -- A type that contains the variable is reported as that, even if it would also break a
                        -- constraint.
                        case arena |> admit id level kind kind of
                            Agreed admitted ->
                                if recordOnly && not (isRecord kind) then
                                    Clash

                                else
                                    case admitted |> constrain constraint kind of
                                        Agreed after ->
                                            Agreed (after |> write id (Linked kind))

                                        failed ->
                                            failed

                            failed ->
                                failed

        _ ->
            Clash


isRecord : Type -> Bool
isRecord kind =
    case kind of
        Record _ _ ->
            True

        _ ->
            False


join : Int -> Int -> Arena -> Outcome
join left right arena =
    case ( cellOf left arena, cellOf right arena ) of
        ( Free level rank constraint recordOnly False, Free level2 rank2 constraint2 recordOnly2 False ) ->
            case meet constraint constraint2 of
                Just met ->
                    let
                        either =
                            recordOnly || recordOnly2

                        highest =
                            if rank == rank2 then
                                rank + 1

                            else
                                max rank rank2

                        cell =
                            Free (min level level2) highest met either False
                    in
                    if either && met /= Unconstrained then
                        Clash

                    else if rank >= rank2 then
                        -- The higher of the two trees stays the root, which keeps chains of links short.
                        Agreed (arena |> write left cell |> write right (Linked (Variable left)))

                    else
                        Agreed (arena |> write right cell |> write left (Linked (Variable right)))

                Nothing ->
                    Clash

        ( Free _ _ _ _ True, (Free _ _ _ _ False) as flexible ) ->
            arena |> joinRigid left (cellOf left arena) right flexible

        ( (Free _ _ _ _ False) as flexible, rigid ) ->
            arena |> joinRigid right rigid left flexible

        _ ->
            Clash


{-| A free variable becomes a rigid one, if that promises all that is asked of the free one. As in Elm, a rigid one may
stand for the rest of a record without saying so: only a type without values can then name something that is no record.
-}
joinRigid : Int -> Cells -> Int -> Cells -> Arena -> Outcome
joinRigid rigidId rigid flexibleId flexible arena =
    case ( rigid, flexible ) of
        ( Free level _ constraint _ _, Free level2 _ constraint2 _ _ ) ->
            if meet constraint constraint2 == Just constraint && level <= level2 then
                Agreed (arena |> write flexibleId (Linked (Variable rigidId)))

            else
                Clash

        _ ->
            Clash


agree : Type -> Type -> Arena -> Outcome
agree expected actual arena =
    case ( root expected arena, root actual arena ) of
        ( Variable left, Variable right ) ->
            if left == right then
                Agreed arena

            else
                arena |> join left right

        ( Variable id, kind ) ->
            arena |> assign id kind

        ( kind, Variable id ) ->
            arena |> assign id kind

        ( Poison _, _ ) ->
            Agreed arena

        ( _, Poison _ ) ->
            Agreed arena

        ( Unit, Unit ) ->
            Agreed arena

        ( Named left these, Named right those ) ->
            if left == right then
                arena |> pairwise these those

            else
                Clash

        ( Tuple these, Tuple those ) ->
            arena |> pairwise these those

        ( Function argument result, Function argument2 result2 ) ->
            arena |> agree argument argument2 |> andThen (agree result result2)

        ( Record fields tail, Record fields2 tail2 ) ->
            arena
                |> agreeOnShared [] ( fields, tail ) ( fields2, tail2 )
                |> andThen (agreeOnRest ( fields, tail ) ( fields2, tail2 ))

        _ ->
            Clash


pairwise : List Type -> List Type -> Arena -> Outcome
pairwise these those arena =
    case ( these, those ) of
        ( [], [] ) ->
            Agreed arena

        ( one :: rest, other :: others ) ->
            if List.length rest /= List.length others then
                Clash

            else
                arena |> agree one other |> andThen (pairwise rest others)

        _ ->
            Clash


type alias Fields =
    ( Dict String Type, Maybe Int )


{-| Agreeing on one shared field can reveal more of either remainder, and so more shared fields.
-}
agreeOnShared : List String -> Fields -> Fields -> Arena -> Outcome
agreeOnShared compared ( fields, tail ) ( fields2, tail2 ) arena =
    let
        ( known, _ ) =
            flatten fields tail arena

        ( known2, _ ) =
            flatten fields2 tail2 arena

        shared =
            Dict.toList known
                |> List.filterMap
                    (\( name, kind ) ->
                        if List.member name compared then
                            Nothing

                        else
                            Dict.get name known2 |> Maybe.map (\other -> ( name, kind, other ))
                    )
    in
    if List.isEmpty shared then
        Agreed arena

    else
        arena
            |> all (\( _, kind, other ) -> agree kind other) shared
            |> andThen
                (agreeOnShared (List.map (\( name, _, _ ) -> name) shared ++ compared)
                    ( fields, tail )
                    ( fields2, tail2 )
                )


agreeOnRest : Fields -> Fields -> Arena -> Outcome
agreeOnRest ( fields, tail ) ( fields2, tail2 ) arena =
    let
        ( known, last ) =
            flatten fields tail arena

        ( known2, last2 ) =
            flatten fields2 tail2 arena

        extra =
            Dict.diff known known2

        extra2 =
            Dict.diff known2 known

        becomes id more rest =
            agree (Variable id) (Record more rest)
    in
    case ( last, last2 ) of
        ( Broken _, _ ) ->
            Agreed arena

        ( _, Broken _ ) ->
            Agreed arena

        ( Closed, Closed ) ->
            arena |> agreedIf (Dict.isEmpty extra && Dict.isEmpty extra2)

        ( Open id, Closed ) ->
            if Dict.isEmpty extra then
                arena |> becomes id extra2 Nothing

            else
                Clash

        ( Closed, Open id ) ->
            if Dict.isEmpty extra2 then
                arena |> becomes id extra Nothing

            else
                Clash

        ( Open id, Open id2 ) ->
            if id == id2 then
                if Dict.isEmpty extra && Dict.isEmpty extra2 then
                    Agreed arena

                else if Dict.isEmpty extra then
                    Loop id (Record extra2 (Just id)) arena

                else
                    Loop id (Record extra (Just id)) arena

            else if Dict.isEmpty extra then
                arena |> becomes id extra2 (Just id2)

            else if Dict.isEmpty extra2 then
                arena |> becomes id2 extra (Just id)

            else
                let
                    ( rest, after ) =
                        arena |> fresh (levelOf id arena) Unconstrained True False
                in
                after |> becomes id extra2 (Just rest) |> andThen (becomes id2 extra (Just rest))


{-| Whether nothing outside this level can still say what a free variable is, and whether it can only be a number.
-}
isOpenAt : Int -> Type -> Arena -> Maybe Constraint
isOpenAt level kind arena =
    case root kind arena of
        Variable id ->
            case cellOf id arena of
                Free found _ constraint _ False ->
                    if found > level then
                        Just constraint

                    else
                        Nothing

                _ ->
                    Nothing

        _ ->
            Nothing


levelOf : Int -> Arena -> Int
levelOf id arena =
    case cellOf id arena of
        Free level _ _ _ _ ->
            level

        _ ->
            0


{-| Makes two types equal. A mismatch shows both types as they were before the attempt.
-}
unify : Type -> Type -> Arena -> Result Failure Arena
unify expected actual arena =
    case arena |> agree expected actual of
        Agreed after ->
            Ok after

        Loop id kind after ->
            -- The equation can depend on what this attempt learned.
            let
                known =
                    freeze kind after
            in
            Err (Infinite id known (described [ Variable id, known ] after))

        Clash ->
            let
                before =
                    freeze expected arena

                other =
                    freeze actual arena
            in
            Err (Mismatch before other (described [ before, other ] arena))



-- SCHEMES


{-| Replaces variables, all at once.
-}
substitute : List ( Int, Type ) -> Type -> Type
substitute replacements kind =
    case kind of
        Variable id ->
            replacements |> lookUp id |> Maybe.withDefault kind

        Named _ [] ->
            kind

        Named name items ->
            Named name (items |> List.map (substitute replacements))

        Function argument result ->
            Function (substitute replacements argument) (substitute replacements result)

        Tuple items ->
            Tuple (items |> List.map (substitute replacements))

        Record fields tail ->
            Record (fields |> Dict.map (\_ item -> substitute replacements item))
                (tail |> Maybe.map (replacedTail replacements))

        _ ->
            kind


replacedTail : List ( Int, Type ) -> Int -> Int
replacedTail replacements id =
    case lookUp id replacements of
        Just (Variable other) ->
            other

        _ ->
            id


lookUp : Int -> List ( Int, Type ) -> Maybe Type
lookUp id replacements =
    case replacements of
        [] ->
            Nothing

        ( other, kind ) :: rest ->
            if other == id then
                Just kind

            else
                lookUp id rest


{-| New variables for those of a scheme, each with the number it replaces.
-}
opened : Bool -> Int -> List VariableInfo -> Arena -> ( List ( Int, Type ), Arena )
opened rigid level variables arena =
    let
        one variable now =
            now
                |> fresh level variable.constraint variable.recordOnly rigid
                |> Tuple.mapFirst (\id -> ( variable.id, Variable id ))
    in
    arena |> each one variables


instantiate : Int -> Scheme -> Arena -> ( ( Type, List Type ), Arena )
instantiate =
    openScheme False


skolemise : Int -> Scheme -> Arena -> ( ( Type, List Type ), Arena )
skolemise =
    openScheme True


openScheme : Bool -> Int -> Scheme -> Arena -> ( ( Type, List Type ), Arena )
openScheme rigid level scheme arena =
    case scheme.variables of
        [] ->
            ( ( scheme.body, [] ), arena )

        variables ->
            let
                ( replacements, after ) =
                    arena |> opened rigid level variables
            in
            ( ( substitute replacements scheme.body, List.map Tuple.second replacements ), after )


{-| Uses again what the signatures around a definition call by the same names. Also gives all that was replaced.
-}
skolemiseUsing : Int -> List ( Int, Type ) -> Scheme -> Arena -> ( ( Type, List ( Int, Type ) ), Arena )
skolemiseUsing level shared scheme arena =
    let
        ( own, after ) =
            arena
                |> opened True
                    level
                    (scheme.variables |> List.filter (\variable -> lookUp variable.id shared == Nothing))

        replacements =
            shared ++ own
    in
    ( ( substitute replacements scheme.body, replacements ), after )


{-| Quantifies what belongs to scopes inside `outer`. The scheme keeps the arena's numbers for its own variables, so
they can never be confused with those of an enclosing function that the body still mentions.
-}
generalise : Int -> Type -> Arena -> Scheme
generalise outer kind arena =
    let
        body =
            freeze kind arena
    in
    { variables = described [ body ] arena |> List.filter (\variable -> levelOf variable.id arena > outer)
    , body = body
    }


{-| Gives up on every part of a type that is not yet known, so that one error is not reported again through them.
-}
poison : List String -> Type -> Arena -> Arena
poison ids kind arena =
    let
        give id now =
            if isRigid (cellOf id now) then
                now

            else
                now |> write id (Linked (Poison ids))
    in
    variablesOf [ freeze kind arena ] |> List.foldl give arena
