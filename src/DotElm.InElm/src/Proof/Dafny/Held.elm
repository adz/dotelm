module Proof.Dafny.Held exposing
    ( Callee
    , Name(..)
    , Names
    , Solved
    , Surroundings
    , argumentRules
    , fromPlace
    , fromStep
    , headOf
    , held
    , lambdaNames
    , ofArgument
    , ofField
    , ofItem
    , push
    , resultAfter
    , solve
    , stretched
    , taken
    , withTypes
    )

{-| Which named rules a value is known to keep, such as those of `Line` when it comes from a `List Line`. The type of an
expression doesn't say so: there a `Line` is a record as any other. But Dafny needs the types that a function for any
type is called with, and proves more when these keep the rules.

What is found here is only what Dafny is told to show. A wrong answer loses a proof, and never makes one.

-}

import Checked exposing (GlobalName, Rule(..), Scheme, Signature, Type(..), TypeName, VariableInfo, typeName)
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
        , Tree(..)
        , TypeDefinition
        )
import Dict exposing (Dict)
import Proof.Dafny.Types
import Set exposing (Set)
import Types


{-| A name with its text in Dafny and the rules that its value keeps. One that works for every type is written out in
each place that uses it, with the types of that place.
-}
type Name
    = Value String (List Rule)
    | ForEveryType (List VariableInfo) Expr Names


type alias Names =
    Dict Int Name


{-| With `isPlain`, no rule in the project is under a name, and there is nothing to find.
-}
type alias Surroundings world =
    { world
        | definitions : Dict TypeName Definition
        , types : Dict TypeName TypeDefinition
        , externals : Dict String Scheme
        , signatures : Dict TypeName Signature
        , isPlain : Bool
    }


{-| What is called: the types of what it takes and gives, as it is declared, with the rules in its signature.
-}
type alias Callee =
    { variables : List Int, takes : List ( Type, List Rule ), gives : ( Type, List Rule ) }


{-| The rules for each type variable.
-}
type alias Solved =
    Dict Int (List Rule)



-- PLACES IN A TYPE


{-| Of a value that isn't there, as the items of an empty list, every rule holds.
-}
anything : Rule
anything =
    Given 0


under : (Rule -> Maybe Rule) -> List Rule -> List Rule
under part =
    List.filterMap
        (\rule ->
            if rule == anything then
                Just anything

            else
                part rule
        )


atItem : Int -> Rule -> Maybe Rule
atItem index rule =
    case rule of
        InItem at inner ->
            when (at == index) inner

        _ ->
            Nothing


atArgument : Int -> Rule -> Maybe Rule
atArgument index rule =
    case rule of
        InArgument at inner ->
            when (at == index) inner

        _ ->
            Nothing


atField : String -> Rule -> Maybe Rule
atField label rule =
    case rule of
        InField at inner ->
            when (at == label) inner

        _ ->
            Nothing


atInput : Rule -> Maybe Rule
atInput rule =
    case rule of
        InInput inner ->
            Just inner

        _ ->
            Nothing


atOutput : Rule -> Maybe Rule
atOutput rule =
    case rule of
        InOutput inner ->
            Just inner

        _ ->
            Nothing


when : Bool -> value -> Maybe value
when isSo value =
    if isSo then
        Just value

    else
        Nothing


{-| The rules that both keep.
-}
shared : List Rule -> List Rule -> List Rule
shared first second =
    List.filter (isIn second) first ++ List.filter (\rule -> isIn first rule && not (List.member rule first)) second


isIn : List Rule -> Rule -> Bool
isIn rules rule =
    List.any (covers rule) rules


covers : Rule -> Rule -> Bool
covers rule by =
    (by == rule)
        || (by == anything)
        || (case ( rule, by ) of
                ( InItem first inner, InItem second other ) ->
                    first == second && covers inner other

                ( InArgument first inner, InArgument second other ) ->
                    first == second && covers inner other

                ( InField first inner, InField second other ) ->
                    first == second && covers inner other

                ( InOutput inner, InOutput other ) ->
                    covers inner other

                _ ->
                    False
           )


sharedByAll : List (List Rule) -> List Rule
sharedByAll every =
    case every of
        [] ->
            [ anything ]

        first :: others ->
            List.foldl shared first others


{-| The rules of an item of a tuple, of a parameter of a type and of a field, when the whole has these.
-}
ofItem : Int -> List Rule -> List Rule
ofItem index =
    under (atItem index)


ofArgument : Int -> List Rule -> List Rule
ofArgument index =
    under (atArgument index)


ofField : String -> List Rule -> List Rule
ofField label =
    under (atField label)


{-| The rules of each of so many arguments of a function value with these.
-}
taken : Int -> List Rule -> List (List Rule)
taken count rules =
    if count <= 0 then
        []

    else
        under atInput rules :: taken (count - 1) (under atOutput rules)


{-| What a rule about a declared type says of its type variables. `isTaken` is where a function takes the value. A type
such as `Codec item`, with functions that take an `item` and others that give one, does both.
-}
pull : Surroundings world -> Bool -> Type -> List Rule -> List ( Int, { isTaken : Bool, rule : Rule } )
pull world isTaken kind rules =
    case kind of
        Variable id ->
            List.map (\rule -> ( id, { isTaken = isTaken, rule = rule } )) rules

        Named name items ->
            let
                taken_ =
                    takenBySome world name

                ofItem_ index item =
                    pull world isTaken item (under (atArgument index) rules)
                        ++ (if Set.member index taken_ then
                                pull world (not isTaken) item (under (atArgument index) rules)

                            else
                                []
                           )
            in
            List.indexedMap ofItem_ items |> List.concat

        Checked.Tuple items ->
            items
                |> List.indexedMap (\index item -> pull world isTaken item (under (atItem index) rules))
                |> List.concat

        Checked.Record fields _ ->
            Dict.toList fields
                |> List.concatMap (\( label, field ) -> pull world isTaken field (under (atField label) rules))

        Function from to ->
            pull world (not isTaken) from (under atInput rules) ++ pull world isTaken to (under atOutput rules)

        _ ->
            []


{-| The parameters of a type that a function inside it takes.
-}
takenBySome : Surroundings world -> GlobalName -> Set Int
takenBySome { types } name =
    case Dict.get (typeName name) types of
        Just { parameters, cases } ->
            let
                taken_ =
                    List.concatMap Tuple.second cases |> List.concatMap Proof.Dafny.Types.takenIn |> Set.fromList
            in
            parameters
                |> List.indexedMap Tuple.pair
                |> List.filter (\( _, { id } ) -> Set.member id taken_)
                |> List.map Tuple.first
                |> Set.fromList

        Nothing ->
            Set.empty


{-| The rules about a declared type when its type variables have these.
-}
push : Solved -> Type -> List Rule
push solved kind =
    case kind of
        Variable id ->
            Dict.get id solved |> Maybe.withDefault []

        Named _ items ->
            items |> List.indexedMap (\index -> push solved >> List.map (InArgument index)) |> List.concat

        Checked.Tuple items ->
            items |> List.indexedMap (\index -> push solved >> List.map (InItem index)) |> List.concat

        Checked.Record fields _ ->
            Dict.toList fields
                |> List.concatMap (\( label, field ) -> push solved field |> List.map (InField label))

        Function from to ->
            List.map InInput (push solved from) ++ List.map InOutput (push solved to)

        _ ->
            []



-- CALLS


headOf : Surroundings world -> Expr -> Maybe Callee
headOf world (Expr _ _ form) =
    case form of
        Global name _ ->
            Dict.get (typeName name) world.definitions |> Maybe.map (ofDefinition world (typeName name))

        External view _ ->
            Dict.get view world.externals |> Maybe.map ofScheme

        Constructor { owner, index } _ ->
            Dict.get (typeName owner) world.types |> Maybe.andThen (ofCase index)

        _ ->
            Nothing


ofDefinition : Surroundings world -> TypeName -> Definition -> Callee
ofDefinition world name { quantified, body } =
    let
        (Expr kind _ form) =
            body

        ( every, last ) =
            Types.split kind

        arity =
            case form of
                Lambda parameters _ ->
                    List.length parameters

                External _ _ ->
                    List.length every

                _ ->
                    0

        { takes, gives } =
            Dict.get name world.signatures |> Maybe.withDefault { takes = [], gives = [] }

        rulesAt index =
            List.drop index takes |> List.head |> Maybe.withDefault []

        -- What is taken after the arguments belongs to the function that is the result.
        afterwards =
            List.map2 Tuple.pair (List.drop arity every) (List.range arity (List.length every))
                |> List.foldr
                    (\( one, index ) ( rest, rules ) ->
                        ( Function one rest, List.map InInput (rulesAt index) ++ List.map InOutput rules )
                    )
                    ( last, gives )
    in
    { variables = List.map .id quantified
    , takes = List.take arity every |> List.indexedMap (\index one -> ( one, rulesAt index ))
    , gives = afterwards
    }


ofScheme : Scheme -> Callee
ofScheme { variables, body } =
    let
        ( every, last ) =
            Types.split body
    in
    { variables = List.map .id variables
    , takes = List.map (\one -> ( one, [] )) every
    , gives = ( last, [] )
    }


ofCase : Int -> TypeDefinition -> Maybe Callee
ofCase index { name, parameters, cases, partRules } =
    let
        rules =
            List.drop index partRules |> List.head |> Maybe.withDefault []
    in
    List.drop index cases
        |> List.head
        |> Maybe.map
            (\( _, parts ) ->
                { variables = List.map .id parameters
                , takes = List.indexedMap (\at part -> ( part, under (atItem at) rules )) parts
                , gives = ( Named name (List.map (.id >> Variable) parameters), [] )
                }
            )


{-| The rules of a call with this many arguments. With fewer than it takes, the result is a function.
-}
resultAfter : Int -> Callee -> Solved -> List Rule
resultAfter count { takes, gives } solved =
    let
        whole ( kind, rules ) =
            push solved kind ++ rules

        left =
            List.drop count takes

        peeled times rules =
            if times <= 0 then
                rules

            else
                peeled (times - 1) (under atOutput rules)
    in
    List.foldr (\one rest -> List.map InInput (whole one) ++ List.map InOutput rest) (whole gives) left
        |> peeled (count - List.length takes)


{-| With so many arguments, as far as a function that is the result takes the rest.
-}
stretched : Int -> Callee -> Callee
stretched count ({ takes, gives } as callee) =
    case gives of
        ( Function from to, rules ) ->
            if List.length takes < count then
                stretched count
                    { callee
                        | takes = takes ++ [ ( from, under atInput rules ) ]
                        , gives = ( to, under atOutput rules )
                    }

            else
                callee

        _ ->
            callee


{-| The rules for each argument.
-}
argumentRules : Callee -> Solved -> List (List Rule)
argumentRules { takes } solved =
    List.map (\( kind, rules ) -> push solved kind ++ rules) takes


{-| The rules that the type variables have in a call. What is wanted of the result and what functions among the
arguments ask for come first, as these have to be shown anyway. Otherwise it is what all the arguments keep.
-}
solve : Surroundings world -> Names -> Callee -> List Rule -> List Expr -> Solved
solve world names head wanted arguments =
    if world.isPlain || List.isEmpty head.variables then
        Dict.empty

    else
        let
            ( lambdas, others ) =
                List.map2 Tuple.pair (List.map Tuple.first head.takes) arguments
                    |> List.partition (Tuple.second >> isLambda)

            result =
                List.foldr (\( kind, _ ) rest -> Function kind rest)
                    (Tuple.first head.gives)
                    (List.drop (List.length arguments) head.takes)

            asked =
                if List.length arguments > List.length head.takes then
                    []

                else
                    pull world False result wanted

            found =
                List.map (\( kind, argument ) -> ( kind, pull world False kind (held world names argument) )) others

            needed =
                (asked |> List.filter (Tuple.second >> .isTaken >> not))
                    ++ (found |> List.concatMap Tuple.second |> List.filter (Tuple.second >> .isTaken))
                    |> List.filter (Tuple.second >> .rule >> (/=) anything)

            ofVariable id rules =
                rules |> List.filter (Tuple.first >> (==) id) |> List.map (Tuple.second >> .rule) |> unique

            given known id =
                known
                    |> List.filter (\( kind, _ ) -> Set.member id (givenBy kind))
                    |> List.map (Tuple.second >> List.filter (Tuple.second >> .isTaken >> not) >> ofVariable id)

            decided id =
                case ofVariable id needed of
                    [] ->
                        Nothing

                    rules ->
                        Just rules

            before =
                head.variables
                    |> List.map
                        (\id -> ( id, decided id |> Maybe.withDefault (sharedByAll (given found id)) ))
                    |> Dict.fromList

            inLambda ( kind, argument ) =
                ( kind, pull world False kind (heldByLambda world names (push before kind) argument) )

            after =
                List.map inLambda lambdas
        in
        (if List.isEmpty lambdas then
            before

         else
            head.variables
                |> List.map
                    (\id ->
                        ( id
                        , decided id
                            |> Maybe.withDefault (sharedByAll (given (found ++ after) id))
                        )
                    )
                |> Dict.fromList
        )
            |> Dict.map
                (\id rules ->
                    if isOnlyCounted world head id then
                        []

                    else
                        rules
                )


{-| Whether a function gives back nothing of such a type and hands it to nobody, as `List.length`. Then it is called
with the plain type everywhere, because to Dafny it is another function for each type.
-}
isOnlyCounted : Surroundings world -> Callee -> Int -> Bool
isOnlyCounted world { takes, gives } id =
    let
        isPart =
            Proof.Dafny.Types.variablesIn >> Set.member id

        holdsOnly kind =
            case kind of
                Function _ _ ->
                    not (isPart kind)

                Named name items ->
                    List.all holdsOnly items && (not (isPart kind) || givesAll name)

                Checked.Tuple items ->
                    List.all holdsOnly items

                Checked.Record fields _ ->
                    List.all holdsOnly (Dict.values fields)

                _ ->
                    True

        givesAll name =
            case Dict.get (typeName name) world.types of
                Just definition ->
                    if Proof.Dafny.Types.isHidden definition then
                        Proof.Dafny.Types.onlyGives name

                    else
                        Set.isEmpty (takenBySome world name)

                Nothing ->
                    Proof.Dafny.Types.onlyGives name
    in
    not (isPart (Tuple.first gives)) && List.all (Tuple.first >> holdsOnly) takes


{-| The type variables of what a value of this type gives.
-}
givenBy : Type -> Set Int
givenBy kind =
    let
        ofAll =
            List.map givenBy >> List.foldl Set.union Set.empty
    in
    case kind of
        Variable id ->
            Set.singleton id

        Named _ items ->
            ofAll items

        Checked.Tuple items ->
            ofAll items

        Checked.Record fields _ ->
            ofAll (Dict.values fields)

        Function _ to ->
            givenBy to

        _ ->
            Set.empty


withoutAnything : List Rule -> List Rule
withoutAnything =
    List.filter ((/=) anything)


unique : List Rule -> List Rule
unique =
    List.foldr
        (\rule found ->
            if List.member rule found then
                found

            else
                rule :: found
        )
        []


isLambda : Expr -> Bool
isLambda (Expr _ _ form) =
    case form of
        Lambda _ _ ->
            True

        _ ->
            False



-- EXPRESSIONS


held : Surroundings world -> Names -> Expr -> List Rule
held world names ((Expr _ _ form) as expr) =
    if world.isPlain then
        []

    else
        case form of
            Local local _ ->
                case Dict.get local names of
                    Just (Value _ rules) ->
                        rules

                    _ ->
                        []

            Core.Tuple items ->
                items |> List.indexedMap (\index -> held world names >> List.map (InItem index)) |> List.concat

            ListOf items ->
                List.map (held world names) items |> sharedByAll |> List.map (InArgument 0)

            Core.Record fields ->
                List.concatMap (\( label, value ) -> held world names value |> List.map (InField label)) fields

            Update target fields ->
                let
                    isKept rule =
                        case rule of
                            InField label _ ->
                                not (List.any (Tuple.first >> (==) label) fields)

                            _ ->
                                False
                in
                List.filter isKept (held world names target)
                    ++ List.concatMap (\( label, value ) -> held world names value |> List.map (InField label)) fields

            Core.Part ((Expr kind _ _) as target) step ->
                fromStep world kind (held world names target) step

            Lambda _ _ ->
                heldByLambda world names [] expr

            Apply head arguments ->
                case headOf world head of
                    Just callee ->
                        let
                            found =
                                stretched (List.length arguments) callee
                        in
                        solve world names found [] arguments |> resultAfter (List.length arguments) found

                    Nothing ->
                        List.foldl (\_ -> under atOutput) (held world names head) arguments

            If _ yes no ->
                shared (held world names yes) (held world names no)

            Let (Group _ bindings) body ->
                held world (List.foldl (withBinding world) names bindings) body

            Match ((Expr kind _ _) as subject) tree branches ->
                let
                    rules =
                        held world names subject

                    atPlace names_ { local } place =
                        Dict.insert local (Value "" (fromPlace world kind rules place)) names_

                    ofLeaf parameters body places =
                        held world
                            (List.map2 Tuple.pair parameters places
                                |> List.foldl (\( parameter, place ) found -> atPlace found parameter place) names
                            )
                            body

                    ofBranch index (Branch parameters body) =
                        leavesOf index tree |> List.map (ofLeaf parameters body)
                in
                List.indexedMap ofBranch branches |> List.concat |> sharedByAll

            _ ->
                case headOf world expr of
                    Just found ->
                        resultAfter 0
                            found
                            (found.variables
                                |> List.filter (\id -> List.isEmpty found.takes || not (Set.member id (takenBy found)))
                                |> List.map (\id -> ( id, [ anything ] ))
                                |> Dict.fromList
                            )

                    Nothing ->
                        []


takenBy : Callee -> Set Int
takenBy { takes } =
    takes |> List.map (Tuple.first >> givenBy) |> List.foldl Set.union Set.empty


withBinding : Surroundings world -> Binding -> Names -> Names
withBinding world (Binding local _ quantified value) names =
    if List.isEmpty quantified then
        Dict.insert local (Value "" (held world names value)) names

    else
        names


heldByLambda : Surroundings world -> Names -> List Rule -> Expr -> List Rule
heldByLambda world names wanted ((Expr _ _ form) as expr) =
    case form of
        Lambda parameters body ->
            let
                ( inner, _ ) =
                    lambdaNames .name wanted parameters names

                outside rules =
                    List.foldr (\_ rest -> List.map InOutput rest) rules parameters
            in
            held world inner body |> outside

        _ ->
            held world names expr


{-| The names in a function value of which this is known, and what is wanted of its body.
-}
lambdaNames : (Parameter -> String) -> List Rule -> List Parameter -> Names -> ( Names, List Rule )
lambdaNames textOf wanted parameters names =
    List.foldl
        (\parameter ( found, rules ) ->
            ( Dict.insert parameter.local
                (Value (textOf parameter) (under atInput rules |> withoutAnything))
                found
            , under atOutput rules
            )
        )
        ( names, wanted )
        parameters


leavesOf : Int -> Tree -> List (List Place)
leavesOf index tree =
    case tree of
        Leaf at places ->
            if at == index then
                [ places ]

            else
                []

        Switch _ cases otherwise ->
            List.concatMap (Tuple.second >> leavesOf index) cases
                ++ (otherwise |> Maybe.map (leavesOf index) |> Maybe.withDefault [])

        Stuck _ ->
            []


fromPlace : Surroundings world -> Type -> List Rule -> Place -> List Rule
fromPlace world kind rules place =
    case place of
        SubjectPlace ->
            rules

        PartPlace outer step _ ->
            fromStep world (kindOf kind outer) (fromPlace world kind rules outer) step


kindOf : Type -> Place -> Type
kindOf kind place =
    case place of
        SubjectPlace ->
            kind

        PartPlace _ _ inner ->
            inner


{-| The rules of a part of a value with these.
-}
fromStep : Surroundings world -> Type -> List Rule -> Step -> List Rule
fromStep world kind rules step =
    case step of
        Item index ->
            under (atItem index) rules

        Head ->
            under (atArgument 0) rules

        Tail ->
            under
                (\rule ->
                    case rule of
                        InArgument _ _ ->
                            Just rule

                        _ ->
                            Nothing
                )
                rules

        Label label ->
            under (atField label) rules

        Argument { owner, index } at ->
            case ( Dict.get (typeName owner) world.types |> Maybe.andThen (ofCase index), kind ) of
                ( Just head, Named _ _ ) ->
                    let
                        solved =
                            List.indexedMap (\number id -> ( id, under (atArgument number) rules )) head.variables
                                |> Dict.fromList
                    in
                    argumentRules head solved |> List.drop at |> List.head |> Maybe.withDefault []

                _ ->
                    []



-- FOR EVERY TYPE


{-| An expression with other types.
-}
withTypes : (Type -> Type) -> Expr -> Expr
withTypes change (Expr kind site form) =
    let
        inside =
            withTypes change

        types =
            List.map change

        parameter one =
            { one | kind = change one.kind }
    in
    Expr (change kind) site <|
        case form of
            Local local given ->
                Local local (types given)

            Global name given ->
                Global name (types given)

            External view given ->
                External view (types given)

            Constructor constructor given ->
                Constructor constructor (types given)

            Lambda parameters body ->
                Lambda (List.map parameter parameters) (inside body)

            Match subject tree branches ->
                Match (inside subject)
                    (Core.retyped change tree)
                    (List.map (\(Branch every body) -> Branch (List.map parameter every) (inside body)) branches)

            _ ->
                Core.mapChildren inside form
