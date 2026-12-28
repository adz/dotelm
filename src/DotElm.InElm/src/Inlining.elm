module Inlining exposing (bind, called, highest, inline, inlineOnly, isTrivial, isUsed, writtenOut)

{-| Writes a small function out where it is given a function, as in `parsed |> andThen (\value -> ...)`. Compiled code
then makes no function value and has no call through one. The value, the faults and the order of calls stay the
same. Proofs read the original, and only look for the calls that need a condition in what is written out.
-}

import Checked exposing (GlobalName, ModuleId, Type(..), TypeName, VariableInfo, each, typeName)
import Core
    exposing
        ( Binding(..)
        , Branch(..)
        , Definition
        , Expr(..)
        , Form(..)
        , Group(..)
        , Module
        , Parameter
        , Place(..)
        , Tree(..)
        )
import Dict exposing (Dict)
import Set
import Types


largest : Int
largest =
    40


{-| What a parameter stands for in the copy of a function's body. `Waiting` is a function that still waits for
arguments, with those that it has. These cost nothing to work out again.
-}
type Meaning
    = Renamed Int
    | Written (List Parameter) Expr
    | Waiting Expr (List Expr)


{-| What callers need to know of a function. `small` is there when it is small enough to write out, and `isOpen` says
whether another module can reach all that it uses.
-}
type alias Known =
    { arity : Int, small : Maybe Small, isOpen : Bool }


type alias Small =
    { quantified : List VariableInfo, parameters : List Parameter, body : Expr }


{-| The number of parts, or more than the most when it has something that is not copied.
-}
size : Expr -> Int
size (Expr _ _ form) =
    let
        inside =
            1 + (Core.children form |> List.map size |> List.sum)
    in
    case form of
        Lambda _ _ ->
            largest + 1

        External _ _ ->
            largest + 1

        Negate _ ->
            largest + 1

        Update _ _ ->
            largest + 1

        Let (Group isRecursive bindings) _ ->
            if isRecursive || (bindings |> List.any (\(Binding _ _ quantified _) -> not (List.isEmpty quantified))) then
                largest + 1

            else
                inside

        _ ->
            inside


names : Expr -> List GlobalName -> List GlobalName
names (Expr _ _ form) found =
    case form of
        Global name _ ->
            name :: found

        _ ->
            Core.children form |> List.foldl names found


{-| How often a function is used, and with how many arguments it is called where it is called.
-}
uses : Int -> Expr -> List Int
uses local (Expr _ _ form) =
    let
        inside =
            Core.children form |> List.concatMap (uses local)
    in
    case form of
        Local id _ ->
            if id == local then
                [ 0 ]

            else
                []

        Apply (Expr _ _ (Local id _)) given ->
            if id == local then
                List.length given :: (given |> List.concatMap (uses local))

            else
                inside

        _ ->
            inside


isUsed : Int -> Expr -> Bool
isUsed local item =
    not (List.isEmpty (uses local item))


highest : Expr -> Int -> Int
highest (Expr _ _ form) most =
    let
        bound =
            case form of
                Lambda parameters _ ->
                    parameters |> List.map .local

                Let (Group _ bindings) _ ->
                    bindings |> List.map (\(Binding local _ _ _) -> local)

                Match _ _ branches ->
                    branches |> List.concatMap (\(Branch parameters _) -> parameters |> List.map .local)

                _ ->
                    []
    in
    Core.children form |> List.foldl highest (bound |> List.foldl max most)


isTrivial : Expr -> Bool
isTrivial (Expr _ _ form) =
    case form of
        Local _ [] ->
            True

        Constant _ ->
            True

        _ ->
            False


isFunction : Expr -> Bool
isFunction (Expr kind _ _) =
    case kind of
        Function _ _ ->
            True

        _ ->
            False


knownOf : Module -> Bool -> Definition -> Known
knownOf home isRecursive definition =
    case definition.body of
        Expr _ _ (Lambda parameters body) ->
            let
                isReachable used =
                    used.home /= home.home || Set.member used.name home.exports
            in
            if isRecursive || size body > largest then
                { arity = List.length parameters, small = Nothing, isOpen = False }

            else
                { arity = List.length parameters
                , small = Just { quantified = definition.quantified, parameters = parameters, body = body }
                , isOpen = names body [] |> List.all isReachable
                }

        _ ->
            { arity = 0, small = Nothing, isOpen = False }



-- WRITING OUT


{-| Hands on the last local that was used.
-}
fresh : Int -> ( Int, Int )
fresh last =
    ( last + 1, last + 1 )


bind : ( Parameter, Expr ) -> Expr -> Expr
bind ( parameter, value ) ((Expr kind site _) as body) =
    Expr kind site (Let (Group False [ Binding parameter.local parameter.name [] value ]) body)


{-| Applies what is left of a call, whose arguments cost nothing to work out, to its result.
-}
onward : Type -> Expr -> List Expr -> Expr
onward kind ((Expr _ site form) as item) rest =
    if List.isEmpty rest then
        item

    else
        case form of
            Apply head given ->
                Expr kind site (Apply head (given ++ rest))

            Let group body ->
                Expr kind site (Let group (onward kind body rest))

            Lambda parameters body ->
                if List.length parameters <= List.length rest then
                    called kind parameters body rest

                else
                    Expr kind site (Apply item rest)

            _ ->
                Expr kind site (Apply item rest)


{-| The body of a function with its arguments bound in their order. Constants come last, as they cost nothing.
-}
called : Type -> List Parameter -> Expr -> List Expr -> Expr
called kind parameters body given =
    let
        pairs =
            List.map2 Tuple.pair parameters given

        ( trivial, others ) =
            pairs |> List.partition (Tuple.second >> isTrivial)

        locals =
            trivial
                |> List.filterMap
                    (\( parameter, Expr _ _ form ) ->
                        case form of
                            Local id _ ->
                                Just ( parameter.local, id )

                            _ ->
                                Nothing
                    )
                |> Dict.fromList

        constants =
            trivial |> List.filter (\( parameter, _ ) -> not (Dict.member parameter.local locals))
    in
    others
        ++ constants
        |> List.foldr bind (onward kind (renamed locals body) (List.drop (List.length parameters) given))


{-| The same expression with other names for free variables. A lambda is used once, so what it binds keeps its names.
-}
renamed : Dict Int Int -> Expr -> Expr
renamed locals ((Expr kind site form) as item) =
    if Dict.isEmpty locals then
        item

    else
        case form of
            Local id types ->
                Expr kind site (Local (Dict.get id locals |> Maybe.withDefault id) types)

            _ ->
                Expr kind site (Core.mapChildren (renamed locals) form)


{-| What is the same for all of a copy: the site of the call and its types.
-}
type alias Copy =
    { site : Int, kinds : Type -> Type }


{-| A copy of a function's body, with new names for what it binds and the types of this call.
-}
copied : Copy -> Dict Int Meaning -> Expr -> Int -> ( Expr, Int )
copied copy meanings (Expr written _ form) last =
    let
        kind =
            copy.kinds written

        here =
            Tuple.mapFirst (Expr kind copy.site)
    in
    case form of
        Local id types ->
            case Dict.get id meanings of
                Just (Renamed other) ->
                    here ( Local other (types |> List.map copy.kinds), last )

                _ ->
                    here ( Impossible "a function that is written out is used as a value", last )

        Apply ((Expr _ _ (Local id _)) as head) given ->
            let
                ( items, afterItems ) =
                    last |> each (copied copy meanings) given
            in
            case Dict.get id meanings of
                Just (Written parameters body) ->
                    ( called kind parameters body items, afterItems )

                Just (Waiting function held) ->
                    here ( Apply function (held ++ items), afterItems )

                _ ->
                    copied copy meanings head afterItems |> Tuple.mapFirst (\function -> Apply function items) |> here

        Global name types ->
            here ( Global name (types |> List.map copy.kinds), last )

        Constructor item types ->
            here ( Constructor item (types |> List.map copy.kinds), last )

        Let (Group isRecursive [ Binding old name quantified value ]) body ->
            let
                ( local, afterLocal ) =
                    fresh last

                ( newValue, afterValue ) =
                    copied copy meanings value afterLocal
            in
            copied copy (Dict.insert old (Renamed local) meanings) body afterValue
                |> Tuple.mapFirst (Let (Group isRecursive [ Binding local name quantified newValue ]))
                |> here

        Lambda parameters body ->
            let
                ( Branch own inside, next ) =
                    last |> copiedBranch copy meanings (Branch parameters body)
            in
            here ( Lambda own inside, next )

        Match subject tree branches ->
            let
                ( newBranches, afterBranches ) =
                    last |> each (copiedBranch copy meanings) branches
            in
            copied copy meanings subject afterBranches
                |> Tuple.mapFirst (\value -> Match value (Core.retyped copy.kinds tree) newBranches)
                |> here

        _ ->
            last
                |> each (copied copy meanings) (Core.children form)
                |> Tuple.mapFirst (Core.withChildren form)
                |> here


{-| A definition's body at the types of one use, with new names for all that it binds.
-}
writtenOut : Int -> Definition -> List Type -> Int -> ( Expr, Int )
writtenOut site definition types last =
    let
        chosen =
            List.map2 (\variable kind -> ( variable.id, kind )) definition.quantified types |> Dict.fromList

        kinds =
            Types.substitute (\id -> Dict.get id chosen |> Maybe.withDefault (Variable id))
    in
    case definition.body of
        Expr kind _ (Lambda parameters body) ->
            let
                ( Branch own inside, next ) =
                    copiedBranch { site = site, kinds = kinds } Dict.empty (Branch parameters body) last
            in
            ( Expr (kinds kind) site (Lambda own inside), next )

        body ->
            copied { site = site, kinds = kinds } Dict.empty body last


copiedBranch : Copy -> Dict Int Meaning -> Branch -> Int -> ( Branch, Int )
copiedBranch copy meanings (Branch parameters body) last =
    let
        ( own, afterOwn ) =
            last
                |> each
                    (\parameter ->
                        fresh
                            >> Tuple.mapFirst
                                (\local -> { parameter | local = local, kind = copy.kinds parameter.kind })
                    )
                    parameters

        inside =
            List.map2 (\old new -> ( old.local, Renamed new.local )) parameters own
                |> List.foldl (\( id, meaning ) -> Dict.insert id meaning) meanings
    in
    copied copy inside body afterOwn |> Tuple.mapFirst (Branch own)


{-| What to put in the place of an argument, and what must be worked out before.
-}
meaningOf :
    (GlobalName -> Int)
    -> List Int
    -> Parameter
    -> Expr
    -> Int
    -> ( ( Meaning, List ( Parameter, Expr ) ), Int )
meaningOf arity counts parameter ((Expr kind _ form) as value) last =
    let
        plain =
            fresh last
                |> Tuple.mapFirst
                    (\local -> ( Renamed local, [ ( { parameter | local = local, kind = kind }, value ) ] ))

        ( head, given ) =
            case form of
                Apply function items ->
                    ( function, items )

                _ ->
                    ( value, [] )

        waitsFor count =
            if List.length given < count then
                waiting parameter head given last

            else
                plain

        (Expr _ _ headForm) =
            head
    in
    case ( counts, form, headForm ) of
        ( [ 0 ], _, _ ) ->
            plain

        ( [ count ], Lambda parameters body, _ ) ->
            if List.length parameters <= count then
                ( ( Written parameters body, [] ), last )

            else
                plain

        ( [ _ ], _, Global name _ ) ->
            waitsFor (arity name)

        ( [ _ ], _, Constructor item _ ) ->
            waitsFor item.arity

        _ ->
            plain


waiting : Parameter -> Expr -> List Expr -> Int -> ( ( Meaning, List ( Parameter, Expr ) ), Int )
waiting parameter head given last =
    let
        hold ((Expr kind site _) as item) before =
            if isTrivial item then
                ( ( item, Nothing ), before )

            else
                fresh before
                    |> Tuple.mapFirst
                        (\local ->
                            ( Expr kind site (Local local [])
                            , Just ( { local = local, name = parameter.name, kind = kind }, item )
                            )
                        )
    in
    last
        |> each hold given
        |> Tuple.mapFirst
            (\held -> ( Waiting head (held |> List.map Tuple.first), held |> List.filterMap Tuple.second ))


isRenamed : ( Meaning, before ) -> Bool
isRenamed ( meaning, _ ) =
    case meaning of
        Renamed _ ->
            True

        _ ->
            False


{-| The call with the function written out, unless that saves no function value.
-}
write : (GlobalName -> Int) -> Small -> Expr -> List Type -> List Expr -> Int -> ( Expr, Int )
write arity small ((Expr _ site _) as whole) types given last =
    let
        ( meanings, afterMeanings ) =
            last
                |> each (\( parameter, value ) -> meaningOf arity (uses parameter.local small.body) parameter value)
                    (List.map2 Tuple.pair small.parameters given)

        chosen =
            List.map2 (\variable kind -> ( variable.id, kind )) small.quantified types |> Dict.fromList

        kinds =
            Types.substitute (\id -> Dict.get id chosen |> Maybe.withDefault (Variable id))
    in
    if List.all isRenamed meanings then
        ( whole, afterMeanings )

    else
        copied { site = site, kinds = kinds }
            (List.map2 (\parameter ( meaning, _ ) -> ( parameter.local, meaning )) small.parameters meanings
                |> Dict.fromList
            )
            small.body
            afterMeanings
            |> Tuple.mapFirst (\body -> meanings |> List.concatMap Tuple.second |> List.foldr bind body)


rewrite : Dict TypeName Known -> ModuleId -> Expr -> Int -> ( Expr, Int )
rewrite known home (Expr kind site form) last =
    let
        ( inner, afterInner ) =
            last |> each (rewrite known home) (Core.children form) |> Tuple.mapFirst (Core.withChildren form)

        item =
            Expr kind site inner

        arity name =
            Dict.get (typeName name) known |> Maybe.map .arity |> Maybe.withDefault 0
    in
    case inner of
        Apply (Expr _ _ (Global name types)) given ->
            case Dict.get (typeName name) known |> Maybe.andThen (copyable home name given) of
                Just small ->
                    write arity small item types given afterInner

                Nothing ->
                    ( item, afterInner )

        _ ->
            ( item, afterInner )


{-| A function that can be written out in this module, when one of its arguments is a function and none is missing.
-}
copyable : ModuleId -> GlobalName -> List Expr -> Known -> Maybe Small
copyable home name given known =
    if
        (known.isOpen || name.home == home)
            && (List.length given == known.arity)
            && List.any isFunction given
    then
        known.small

    else
        Nothing


{-| The modules to compile.
-}
inline : List Module -> List Module
inline =
    inlineOnly { isWritten = \_ -> True, isChanged = \_ -> True }


{-| `isWritten` says which functions may be written out, and `isChanged` in which definitions.
-}
inlineOnly : { isWritten : Definition -> Bool, isChanged : Definition -> Bool } -> List Module -> List Module
inlineOnly { isWritten, isChanged } modules =
    let
        known =
            modules |> List.concatMap knownIn |> Dict.fromList

        knownIn item =
            item.definitions
                |> List.concatMap
                    (\( isRecursive, members ) ->
                        members
                            |> List.map
                                (\definition ->
                                    ( typeName definition.name
                                    , definition |> knownOf item isRecursive |> written definition
                                    )
                                )
                    )

        written definition found =
            if isWritten definition then
                found

            else
                { found | small = Nothing }

        inModule item =
            { item | definitions = definitionsOf item }

        definitionsOf item =
            item.definitions
                |> List.concatMap Tuple.second
                |> List.foldl (.body >> highest) 0
                |> each
                    (\( isRecursive, members ) ->
                        each (inDefinition item) members >> Tuple.mapFirst (Tuple.pair isRecursive)
                    )
                    item.definitions
                |> Tuple.first

        inDefinition item definition last =
            if isChanged definition then
                rewrite known item.home definition.body last
                    |> Tuple.mapFirst (\body -> { definition | body = body })

            else
                ( definition, last )
    in
    modules |> List.map inModule
