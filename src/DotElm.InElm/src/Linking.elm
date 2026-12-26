module Linking exposing (Linked, Sources, State, link)

{-| Finds what a program's roots reach, and makes a method of each function in it, also of those inside others.
Methods and new locals are numbered in the order they are found.
-}

import Checked exposing (GlobalName, ModuleId, Scheme, Type(..), TypeName, each, typeName)
import Core exposing (Definition, Expr(..), Parameter, TypeDefinition)
import Dict exposing (Dict)
import Flat exposing (Code(..), Given, Method, Op)
import Set exposing (Set)


{-| `arity` has how many arguments each external takes at once. `contents` has, for a type that is equal by its
contents, the function that lists them.
-}
type alias Sources =
    { definitions : Dict TypeName ( ModuleId, Definition )
    , types : Dict TypeName TypeDefinition
    , externals : Dict String Scheme
    , contents : Dict TypeName GlobalName
    , arity : Dict String Int
    }


{-| What a definition has become. One that only names something else is that thing.
-}
type Target
    = Function Int
    | Same Expr
    | Constant Int


{-| A function inside another. `value` is a local for it as a value, made only if a use needs it.
-}
type alias Inner =
    { method : Int, takes : Int, quantified : List Int, value : Maybe Int }


type alias Scope =
    { home : ModuleId, owner : String, functions : Dict Int Inner }


{-| `waiting` has the bodies that are still to be done, the last one first. `used` has the values of inner functions
that something needs.
-}
type alias State =
    { methods : Dict Int Method
    , nextMethod : Int
    , nextLocal : Int
    , nameCounts : Dict ( ( String, List String ), String ) Int
    , targets : Dict TypeName Target
    , externals : Dict String Int
    , constructors : Dict ( TypeName, Int ) Int
    , waiting : List ( Int, Scope, Expr )
    , used : Set Int
    }


type alias Linked =
    { methods : Dict Int Method, contents : Dict TypeName Int }


{-| Something that is used, with what it is given.
-}
type alias Application =
    { scope : Scope, kind : Type, site : Int, items : List Code }


impossible : Type -> Int -> String -> Code
impossible kind site fault =
    Code kind site (Flat.Impossible fault)


newLocal : State -> ( Int, State )
newLocal state =
    ( state.nextLocal - 1, { state | nextLocal = state.nextLocal - 1 } )


create : Scope -> String -> Bool -> List Parameter -> Type -> State -> ( Int, State )
create scope name isTop parameters result state =
    let
        id =
            state.nextMethod

        method =
            { id = id
            , home = scope.home
            , name = name
            , owner = scope.owner
            , isTop = isTop
            , parameters = parameters
            , result = result
            , body = impossible result 0 (name ++ " has no body")
            , captures = []
            , keys = []
            , guarded = False
            , delayed = False
            , inheriting = Set.empty
            , isMarked = False
            }
    in
    ( id, { state | methods = Dict.insert id method state.methods, nextMethod = id + 1 } )


setBody : Int -> Code -> State -> State
setBody id body state =
    { state | methods = Dict.update id (Maybe.map (\method -> { method | body = body })) state.methods }


{-| A name for something inside a definition, which nothing else in the module has.
-}
innerName : Scope -> String -> State -> ( String, State )
innerName scope name state =
    let
        full =
            scope.owner ++ "." ++ name

        key =
            ( ( scope.home.package, scope.home.name ), full )

        count =
            1 + (Dict.get key state.nameCounts |> Maybe.withDefault 0)
    in
    ( if count == 1 then
        full

      else
        full ++ "." ++ String.fromInt count
    , { state | nameCounts = Dict.insert key count state.nameCounts }
    )


{-| The type of what is left of a function after this many arguments.
-}
after : Int -> Type -> Type
after count kind =
    case ( count, kind ) of
        ( 0, _ ) ->
            kind

        ( _, Checked.Function _ result ) ->
            after (count - 1) result

        _ ->
            Poison [ "a function has fewer arguments than it is given" ]


arguments : Int -> Type -> List Type
arguments count kind =
    case ( count, kind ) of
        ( 0, _ ) ->
            []

        ( _, Checked.Function argument result ) ->
            argument :: arguments (count - 1) result

        _ ->
            [ Poison [ "a function has fewer arguments than it is given" ] ]


applyRemaining : Application -> Code -> Code
applyRemaining application value =
    if List.isEmpty application.items then
        value

    else
        Code (after (List.length application.items) application.kind)
            application.site
            (Flat.Apply value application.items)


{-| Whether working it out runs no code, so that it need not come before a call.
-}
isReady : Code -> Bool
isReady (Code _ _ op) =
    case op of
        Flat.Local _ ->
            True

        Flat.Constant _ ->
            True

        Flat.Closure _ _ ->
            True

        _ ->
            False


{-| Uses something that takes this many arguments at once. With fewer, `whole` makes a function value of it. A call
runs the body, so all arguments are worked out before it, also those that are for its result.
-}
call : Application -> Int -> (List Code -> Op) -> (State -> ( Code, State )) -> State -> ( Code, State )
call application takes operation whole state =
    let
        count =
            List.length application.items

        make items =
            Code (after takes application.kind) application.site (operation (List.take takes items))
    in
    if count < takes then
        whole state |> Tuple.mapFirst (applyRemaining application)

    else if count == takes then
        ( make application.items, state )

    else if application.items |> List.drop takes |> List.all isReady then
        ( overapplied application takes make application.items, state )

    else
        let
            ( kept, next ) =
                state |> each keep application.items
        in
        ( kept
            |> List.foldr binding (overapplied application takes make (kept |> List.map Tuple.first))
        , next
        )


overapplied : Application -> Int -> (List Code -> Code) -> List Code -> Code
overapplied application takes make items =
    Code (after (List.length items) application.kind)
        application.site
        (Flat.Apply (make items) (List.drop takes items))


{-| An argument as it is used, with the local that it is kept in when it has to be worked out before.
-}
keep : Code -> State -> ( ( Code, Maybe ( Parameter, Code ) ), State )
keep item state =
    if isReady item then
        ( ( item, Nothing ), state )

    else
        let
            (Code kind site _) =
                item

            ( local, next ) =
                newLocal state
        in
        ( ( Code kind site (Flat.Local local)
          , Just ( { local = local, name = "argument", kind = kind }, item )
          )
        , next
        )


binding : ( Code, Maybe ( Parameter, Code ) ) -> Code -> Code
binding ( _, kept ) rest =
    case kept of
        Just ( parameter, value ) ->
            bind parameter value rest

        Nothing ->
            rest


bind : Parameter -> Code -> Code -> Code
bind parameter value rest =
    let
        (Code kind site _) =
            rest
    in
    Code kind site (Flat.Let parameter value rest)



-- NAMES


{-| What a definition has become, made when something first asks for it.
-}
targetOf : Sources -> GlobalName -> State -> ( Maybe Target, State )
targetOf sources name state =
    case ( Dict.get (typeName name) state.targets, Dict.get (typeName name) sources.definitions ) of
        ( Just known, _ ) ->
            ( Just known, state )

        ( Nothing, Just ( home, definition ) ) ->
            let
                (Expr kind _ form) =
                    definition.body

                scope =
                    { home = home, owner = name.name, functions = Dict.empty }

                remember ( target, next ) =
                    ( Just target, { next | targets = Dict.insert (typeName name) target next.targets } )

                waitingFor body ( id, next ) =
                    ( id, { next | waiting = ( id, scope, body ) :: next.waiting } )
            in
            case form of
                Core.Lambda parameters ((Expr result _ _) as body) ->
                    create scope name.name True parameters result state
                        |> waitingFor body
                        |> Tuple.mapFirst Function
                        |> remember

                _ ->
                    if isAlias form then
                        remember ( Same definition.body, state )

                    else
                        create scope name.name True [] kind state
                            |> waitingFor definition.body
                            |> Tuple.mapFirst Constant
                            |> remember

        ( Nothing, Nothing ) ->
            ( Nothing, state )


isAlias : Core.Form -> Bool
isAlias form =
    case form of
        Core.Global _ _ ->
            True

        Core.External _ _ ->
            True

        Core.Constructor _ _ ->
            True

        _ ->
            False


{-| Uses something by its name. Only names are used this way, never an expression that has to be worked out.
-}
use : Sources -> Application -> Core.Form -> State -> ( Code, State )
use sources application form state =
    case form of
        Core.Global name types ->
            useGlobal sources application name types state

        Core.External view types ->
            useExternal sources application view types state

        Core.Constructor item types ->
            useConstructor sources application item types state

        Core.Local local types ->
            case Dict.get local application.scope.functions of
                Just inner ->
                    useInner application inner types state

                Nothing ->
                    ( applyRemaining application (Code application.kind application.site (Flat.Local local)), state )

        _ ->
            ( impossible application.kind application.site "an expression is used as a name", state )


useInner : Application -> Inner -> List Type -> State -> ( Code, State )
useInner application inner types state =
    let
        given =
            List.map2 Tuple.pair inner.quantified types |> Dict.fromList
    in
    case inner.value of
        Just value ->
            if List.length application.items < inner.takes then
                ( applyRemaining application (Code application.kind application.site (Flat.Local value))
                , { state | used = Set.insert value state.used }
                )

            else
                callMethod application inner.method inner.takes given state

        Nothing ->
            callMethod application inner.method inner.takes given state


callMethod : Application -> Int -> Int -> Given -> State -> ( Code, State )
callMethod application method takes given state =
    call application
        takes
        (Flat.Call method given)
        (Tuple.pair (Code application.kind application.site (Flat.Closure method given)))
        state


useGlobal : Sources -> Application -> GlobalName -> List Type -> State -> ( Code, State )
useGlobal sources application name types state =
    let
        ( target, next ) =
            targetOf sources name state

        given =
            Dict.get (typeName name) sources.definitions
                |> Maybe.map (\( _, definition ) -> definition.quantified |> List.map .id)
                |> Maybe.withDefault []
                |> (\ids -> List.map2 Tuple.pair ids types)
                |> Dict.fromList
    in
    case target of
        Just (Function method) ->
            let
                takes =
                    Dict.get method next.methods |> Maybe.map (.parameters >> List.length) |> Maybe.withDefault 0
            in
            callMethod application method takes given next

        Just (Constant method) ->
            ( applyRemaining application (Code application.kind application.site (Flat.Value method given)), next )

        Just (Same (Expr _ _ form)) ->
            use sources application (withTypes (List.map (Flat.substitute given)) form) next

        Nothing ->
            ( impossible application.kind application.site ("there is no definition of " ++ name.name), next )


withTypes : (List Type -> List Type) -> Core.Form -> Core.Form
withTypes change form =
    case form of
        Core.Global name types ->
            Core.Global name (change types)

        Core.External view types ->
            Core.External view (change types)

        Core.Constructor item types ->
            Core.Constructor item (change types)

        _ ->
            form


useExternal : Sources -> Application -> String -> List Type -> State -> ( Code, State )
useExternal sources application view types state =
    case ( Dict.get view sources.arity, Dict.get view sources.externals ) of
        ( Just takes, Just scheme ) ->
            let
                ids =
                    scheme.variables |> List.map .id

                whole before =
                    wrapper application
                        view
                        (arguments takes scheme.body)
                        (after takes scheme.body)
                        (Flat.External view (ids |> List.map Variable))
                        (Dict.get view before.externals)
                        before
                        |> (\( method, next ) ->
                                ( Code application.kind
                                    application.site
                                    (Flat.Closure method (List.map2 Tuple.pair ids types |> Dict.fromList))
                                , { next | externals = Dict.insert view method next.externals }
                                )
                           )
            in
            call application takes (Flat.External view types) whole state

        _ ->
            ( impossible application.kind application.site ("nothing implements " ++ view), state )


useConstructor : Sources -> Application -> Core.Case -> List Type -> State -> ( Code, State )
useConstructor sources application item types state =
    let
        key =
            ( typeName item.owner, item.index )

        info =
            Dict.get (typeName item.owner) sources.types

        ids =
            info |> Maybe.map (.parameters >> List.map .id) |> Maybe.withDefault []

        fields =
            info
                |> Maybe.map (.cases >> List.drop item.index >> List.concatMap Tuple.second >> List.take item.arity)
                |> Maybe.withDefault []

        whole before =
            wrapper application
                item.name
                fields
                (Named item.owner (ids |> List.map Variable))
                (Flat.Case item)
                (Dict.get key before.constructors)
                before
                |> (\( method, next ) ->
                        ( Code application.kind
                            application.site
                            (Flat.Closure method (List.map2 Tuple.pair ids types |> Dict.fromList))
                        , { next | constructors = Dict.insert key method next.constructors }
                        )
                   )
    in
    call application item.arity (Flat.Case item) whole state


{-| A method that does one thing with its parameters, for where that thing is used as a value. It is made once.
-}
wrapper : Application -> String -> List Type -> Type -> (List Code -> Op) -> Maybe Int -> State -> ( Int, State )
wrapper application name kinds result operation known state =
    case known of
        Just method ->
            ( method, state )

        Nothing ->
            let
                ( parameters, afterParameters ) =
                    state |> each wrapped (kinds |> List.indexedMap Tuple.pair)

                ( full, afterName ) =
                    innerName application.scope name afterParameters

                ( method, next ) =
                    create application.scope full False parameters result afterName
            in
            ( method
            , next
                |> setBody method
                    (Code result application.site (operation (parameters |> List.map (reading application.site))))
            )


wrapped : ( Int, Type ) -> State -> ( Parameter, State )
wrapped ( index, kind ) state =
    newLocal state |> Tuple.mapFirst (\local -> { local = local, name = "item" ++ String.fromInt index, kind = kind })


reading : Int -> Parameter -> Code
reading site parameter =
    Code parameter.kind site (Flat.Local parameter.local)



-- EXPRESSIONS


convert : Sources -> Scope -> Expr -> State -> ( Code, State )
convert sources scope expression state =
    let
        (Expr kind site form) =
            expression

        all items before =
            before |> each (convert sources scope) items

        named fields before =
            before |> each (\( name, value ) -> convert sources scope value >> Tuple.mapFirst (Tuple.pair name)) fields

        made =
            Tuple.mapFirst (Code kind site)

        useName headKind headForm items =
            use sources { scope = scope, kind = headKind, site = site, items = items } headForm
    in
    case form of
        Core.Constant value ->
            ( Code kind site (Flat.Constant value), state )

        Core.Apply ((Expr headKind _ headForm) as head) items ->
            if isAlias headForm || isLocal headForm then
                let
                    ( given, next ) =
                        all items state
                in
                useName headKind headForm given next

            else
                let
                    ( function, afterHead ) =
                        convert sources scope head state
                in
                all items afterHead |> Tuple.mapFirst (Flat.Apply function) |> made

        Core.Tuple items ->
            all items state |> Tuple.mapFirst Flat.Tuple |> made

        Core.ListOf items ->
            all items state |> Tuple.mapFirst Flat.ListOf |> made

        Core.Record fields ->
            named fields state |> Tuple.mapFirst Flat.Record |> made

        Core.Update target fields ->
            let
                ( subject, next ) =
                    convert sources scope target state
            in
            named fields next |> Tuple.mapFirst (Flat.Update subject) |> made

        Core.Part target step ->
            convert sources scope target state |> Tuple.mapFirst (\subject -> Flat.Part subject step) |> made

        Core.Negate inner ->
            convert sources scope inner state |> Tuple.mapFirst Flat.Negate |> made

        Core.If condition yes no ->
            case all [ condition, yes, no ] state of
                ( [ test, whenTrue, whenFalse ], next ) ->
                    ( Code kind site (Flat.If test whenTrue whenFalse), next )

                ( _, next ) ->
                    ( impossible kind site "a condition has lost a branch", next )

        Core.Lambda parameters ((Expr result _ _) as body) ->
            let
                ( name, afterName ) =
                    innerName scope "function" state

                ( method, afterMethod ) =
                    create scope name False parameters result afterName

                ( content, next ) =
                    convert sources scope body afterMethod
            in
            ( Code kind site (Flat.Closure method Dict.empty), setBody method content next )

        Core.Match subject tree branches ->
            let
                ( value, afterSubject ) =
                    convert sources scope subject state

                branch (Core.Branch parameters body) =
                    convert sources scope body >> Tuple.mapFirst (Tuple.pair parameters)
            in
            afterSubject |> each branch branches |> Tuple.mapFirst (Flat.Match value tree) |> made

        Core.Let (Core.Group isRecursive bindings) body ->
            if isRecursive then
                recursive sources scope bindings body state

            else
                sequential sources scope bindings body state

        Core.Impossible fault ->
            ( impossible kind site fault, state )

        _ ->
            useName kind form [] state


isLocal : Core.Form -> Bool
isLocal form =
    case form of
        Core.Local _ _ ->
            True

        _ ->
            False


{-| A method for what is bound inside a definition, with the body that it still has to get.
-}
bindingMethod : Scope -> Core.Binding -> State -> ( ( Int, List Parameter, Expr ), State )
bindingMethod scope (Core.Binding _ name _ body) state =
    let
        (Expr kind _ form) =
            body

        ( full, afterName ) =
            innerName scope name state

        ( parameters, inside, result ) =
            case form of
                Core.Lambda own ((Expr ownResult _ _) as content) ->
                    ( own, content, ownResult )

                _ ->
                    ( [], body, kind )
    in
    create scope full False parameters result afterName
        |> Tuple.mapFirst (\method -> ( method, parameters, inside ))


innerOf : Core.Binding -> Int -> List Parameter -> Maybe Int -> Inner
innerOf (Core.Binding _ _ quantified _) method parameters value =
    { method = method, takes = List.length parameters, quantified = quantified |> List.map .id, value = value }


{-| As it is known after its own body. Without type variables, one value of it can serve every use.
-}
outside : Core.Binding -> Int -> List Parameter -> State -> ( Inner, State )
outside ((Core.Binding _ _ quantified _) as bound) method parameters state =
    if List.isEmpty quantified then
        newLocal state |> Tuple.mapFirst (Just >> innerOf bound method parameters)

    else
        ( innerOf bound method parameters Nothing, state )


addInner : ( Core.Binding, Inner ) -> Scope -> Scope
addInner ( Core.Binding local _ _ _, inner ) scope =
    { scope | functions = Dict.insert local inner scope.functions }


{-| Puts the function values that the code needs before it.
-}
addNeeded : List ( Core.Binding, Inner ) -> ( Code, State ) -> ( Code, State )
addNeeded functions ( code, state ) =
    let
        add ( Core.Binding _ name _ (Expr kind site _), inner ) rest =
            case inner.value of
                Just value ->
                    if Set.member value state.used then
                        bind { local = value, name = name, kind = kind }
                            (Code kind site (Flat.Closure inner.method Dict.empty))
                            rest

                    else
                        rest

                Nothing ->
                    rest
    in
    ( functions |> List.foldr add code, state )


recursive : Sources -> Scope -> List Core.Binding -> Expr -> State -> ( Code, State )
recursive sources scope bindings body state =
    let
        ( methods, afterMethods ) =
            state |> each (\bound -> bindingMethod scope bound >> Tuple.mapFirst (Tuple.pair bound)) bindings

        within =
            methods
                |> List.foldl
                    (\( bound, ( method, parameters, _ ) ) ->
                        addInner ( bound, innerOf bound method parameters Nothing )
                    )
                    scope

        fill ( _, ( method, _, content ) ) before =
            convert sources within content before |> (\( code, next ) -> setBody method code next)

        ( outer, afterOuter ) =
            methods
                |> List.foldl fill afterMethods
                |> each
                    (\( bound, ( method, parameters, _ ) ) ->
                        outside bound method parameters >> Tuple.mapFirst (Tuple.pair bound)
                    )
                    methods
    in
    afterOuter |> convert sources (outer |> List.foldl addInner scope) body |> addNeeded outer


sequential : Sources -> Scope -> List Core.Binding -> Expr -> State -> ( Code, State )
sequential sources scope bindings body state =
    case bindings of
        [] ->
            convert sources scope body state

        ((Core.Binding local name quantified value) as bound) :: rest ->
            let
                (Expr kind _ form) =
                    value
            in
            if isLambda form || not (List.isEmpty quantified) then
                let
                    ( ( method, parameters, content ), afterMethod ) =
                        bindingMethod scope bound state

                    ( code, afterBody ) =
                        convert sources scope content afterMethod

                    ( inner, afterInner ) =
                        if isLambda form then
                            afterBody |> setBody method code |> outside bound method parameters

                        else
                            ( innerOf bound method parameters Nothing, setBody method code afterBody )
                in
                sequential sources (addInner ( bound, inner ) scope) rest body afterInner
                    |> addNeeded [ ( bound, inner ) ]

            else
                let
                    ( code, afterValue ) =
                        convert sources scope value state
                in
                sequential sources scope rest body afterValue
                    |> Tuple.mapFirst (bind { local = local, name = name, kind = kind } code)


isLambda : Core.Form -> Bool
isLambda form =
    case form of
        Core.Lambda _ _ ->
            True

        _ ->
            False



-- THE PROGRAM


{-| The method for a definition. Roots, and what lists the contents of a type, need one even when the definition only
names something else.
-}
methodFor : Sources -> GlobalName -> State -> ( Maybe Int, State )
methodFor sources name state =
    let
        ( target, next ) =
            targetOf sources name state
    in
    case target of
        Just (Function method) ->
            ( Just method, next )

        Just (Constant method) ->
            ( Just method, next )

        Just (Same (Expr kind site form)) ->
            let
                scope =
                    { home = name.home
                    , owner = name.name
                    , functions = Dict.empty
                    }

                takes =
                    case kind of
                        Checked.Function _ _ ->
                            1

                        _ ->
                            0

                ( parameters, afterParameters ) =
                    next
                        |> each
                            (\item ->
                                newLocal >> Tuple.mapFirst (\local -> { local = local, name = "item", kind = item })
                            )
                            (arguments takes kind)

                ( method, afterMethod ) =
                    create scope name.name True parameters (after takes kind) afterParameters

                ( body, afterBody ) =
                    use sources
                        { scope = scope, kind = kind, site = site, items = parameters |> List.map (reading site) }
                        form
                        afterMethod

                made =
                    if takes == 0 then
                        Constant method

                    else
                        Function method
            in
            ( Just method
            , { afterBody | targets = Dict.insert (typeName name) made afterBody.targets } |> setBody method body
            )

        Nothing ->
            ( Nothing, next )


link : Sources -> List GlobalName -> Linked
link sources roots =
    let
        listing ( kind, listed ) =
            if Dict.member kind sources.types && Dict.member (typeName listed) sources.definitions then
                methodFor sources listed >> Tuple.mapFirst (Maybe.map (Tuple.pair kind))

            else
                Tuple.pair Nothing

        ( contents, found ) =
            { methods = Dict.empty
            , nextMethod = 0
            , nextLocal = 0
            , nameCounts = Dict.empty
            , targets = Dict.empty
            , externals = Dict.empty
            , constructors = Dict.empty
            , waiting = []
            , used = Set.empty
            }
                |> each (methodFor sources) roots
                |> Tuple.second
                |> each listing (Dict.toList sources.contents)
    in
    { methods = (finish sources found).methods, contents = contents |> List.filterMap identity |> Dict.fromList }


{-| Does the bodies that wait, in the order they were found, until none is left.
-}
finish : Sources -> State -> State
finish sources state =
    if List.isEmpty state.waiting then
        state

    else
        state.waiting
            |> List.foldr
                (\( method, scope, body ) before ->
                    convert sources scope body before |> (\( code, next ) -> setBody method code next)
                )
                { state | waiting = [] }
            |> finish sources
