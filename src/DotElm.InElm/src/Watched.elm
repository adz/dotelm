module Watched exposing (afterArrows, conditionChecks, externals, guard, localExpr, run, withInvariants)

{-| Turns proof conditions and type invariants into runtime faults: all of them for a replay, and for `Border` those of
what other languages can call.
-}

import Checked exposing (GlobalName, ModuleId, Scheme, Type, VariableInfo)
import Core
    exposing
        ( Binding(..)
        , Constant(..)
        , Definition
        , Expr(..)
        , Form(..)
        , Group(..)
        , Invariant
        , Module
        , Parameter
        , Step(..)
        )
import Dict exposing (Dict)
import Set exposing (Set)
import Syntax exposing (ConditionKind(..), Range(..))
import Types


type alias Key =
    ( String, List String, String )


type alias ModuleKey =
    ( String, List String )


type alias Context =
    { invariants : Dict Key (List ( Module, Invariant ))
    , invariantNames : Set Key
    , paths : Dict ModuleKey String
    , nextLocal : Int
    }


type alias Check =
    { condition : Expr
    , kind : String
    , text : String
    , range : Range
    , sourcePath : String
    , result : Maybe Expr
    , isFromOutside : Bool
    }


moduleKey : ModuleId -> ModuleKey
moduleKey home =
    ( home.package, home.name )


keyOf : GlobalName -> Key
keyOf name =
    ( name.home.package, name.home.name, name.name )


typeOfExpr : Expr -> Type
typeOfExpr (Expr kind _ _) =
    kind


siteOfExpr : Expr -> Int
siteOfExpr (Expr _ site _) =
    site


coreType : String -> String -> Type
coreType moduleName ownName =
    Checked.Named { home = { package = "elm/core@1.0.5", name = [ moduleName ] }, name = ownName } []


boolType : Type
boolType =
    coreType "Basics" "Bool"


intType : Type
intType =
    coreType "Basics" "Int"


stringType : Type
stringType =
    coreType "String" "String"


emptyRange : Range
emptyRange =
    Range 0 1 1 0 1 1


pack : Range -> Int
pack (Range _ startLine startColumn _ endLine endColumn) =
    startLine * 17592186044416 + min 4095 startColumn * 4294967296 + endLine * 4096 + min 4095 endColumn


afterArrows : Int -> Type -> Type
afterArrows count kind =
    if count <= 0 then
        kind

    else
        case kind of
            Checked.Function _ result ->
                afterArrows (count - 1) result

            Checked.Variable _ ->
                kind

            Checked.Named _ _ ->
                kind

            Checked.Unit ->
                kind

            Checked.Tuple _ ->
                kind

            Checked.Record _ _ ->
                kind

            Checked.Poison _ ->
                kind


freshLocal : Context -> ( Int, Context )
freshLocal context =
    let
        next =
            context.nextLocal + 1
    in
    ( next, { context | nextLocal = next } )


stringExpr : String -> Int -> Expr
stringExpr written site =
    Expr stringType site (Constant (Text written))


intExpr : Int -> Int -> Expr
intExpr numberValue site =
    Expr intType site (Constant (Number (String.fromInt numberValue)))


localExpr : Int -> Parameter -> Expr
localExpr site parameter =
    Expr parameter.kind site (Local parameter.local [])


applyCondition : Int -> Expr -> List Expr -> Expr
applyCondition site predicate arguments =
    case arguments of
        [] ->
            predicate

        _ ->
            Expr (Tuple.second (Types.split (typeOfExpr predicate))) site (Apply predicate arguments)


faultExpr : ModuleId -> String -> Check -> Type -> Int -> Expr
faultExpr moduleId functionName check resultType site =
    let
        home =
            String.join "." moduleId.name

        place =
            check.sourcePath ++ " " ++ home ++ "." ++ functionName

        failing =
            if check.isFromOutside then
                "Elm.Kernel.Watched.refuse"

            else
                "Elm.Kernel.Watched.fail"

        arguments =
            [ stringExpr check.kind site
            , stringExpr check.text site
            , stringExpr place site
            , intExpr (pack check.range) site
            ]
    in
    case check.result of
        Just result ->
            let
                externalType =
                    Checked.Function stringType
                        (Checked.Function stringType
                            (Checked.Function stringType
                                (Checked.Function intType (Checked.Function resultType resultType))
                            )
                        )
            in
            let
                head =
                    Expr externalType site (External "Elm.Kernel.Watched.failWith" [ resultType ])
            in
            Expr resultType site (Apply head (arguments ++ [ result ]))

        Nothing ->
            let
                externalType =
                    Checked.Function stringType
                        (Checked.Function stringType
                            (Checked.Function stringType (Checked.Function intType resultType))
                        )
            in
            let
                head =
                    Expr externalType site (External failing [ resultType ])
            in
            Expr resultType site (Apply head arguments)


guard : ModuleId -> String -> Int -> List Check -> Expr -> Expr
guard moduleId functionName site checks body =
    List.foldr
        (\check rest ->
            let
                fault =
                    faultExpr moduleId functionName check (typeOfExpr rest) site
            in
            Expr (typeOfExpr rest) site (If check.condition rest fault)
        )
        body
        checks


targetName : Invariant -> Maybe GlobalName
targetName invariant =
    case invariant.target of
        Checked.Named name _ ->
            Just name

        Checked.Variable _ ->
            Nothing

        Checked.Function _ _ ->
            Nothing

        Checked.Unit ->
            Nothing

        Checked.Tuple _ ->
            Nothing

        Checked.Record _ _ ->
            Nothing

        Checked.Poison _ ->
            Nothing


hasInvariant : Dict Key (List ( Module, Invariant )) -> Type -> Bool
hasInvariant invariants kind =
    case kind of
        Checked.Named name _ ->
            Dict.member (keyOf name) invariants

        Checked.Record fields rest ->
            case rest of
                Nothing ->
                    Dict.values fields |> List.any (hasInvariant invariants)

                Just _ ->
                    False

        Checked.Tuple items ->
            List.any (hasInvariant invariants) items

        Checked.Variable _ ->
            False

        Checked.Function _ _ ->
            False

        Checked.Unit ->
            False

        Checked.Poison _ ->
            False


pathOf : Context -> ModuleId -> String
pathOf context home =
    Dict.get (moduleKey home) context.paths |> Maybe.withDefault ""


invariantRange : Module -> Invariant -> Range
invariantRange invariantModule invariant =
    let
        at =
            siteOfExpr invariant.definition.body
    in
    if at < 0 then
        emptyRange

    else
        List.head (List.drop at invariantModule.sites)
            |> Maybe.withDefault emptyRange


invariantChecks : Context -> Int -> Expr -> List Check
invariantChecks context site value =
    case typeOfExpr value of
        Checked.Named name arguments ->
            case Dict.get (keyOf name) context.invariants of
                Nothing ->
                    []

                Just invariants ->
                    invariants
                        |> List.map
                            (\( invariantModule, invariant ) ->
                                let
                                    typeArguments =
                                        if List.isEmpty invariant.definition.quantified then
                                            []

                                        else
                                            arguments

                                    predicate =
                                        Expr (typeOfExpr invariant.definition.body)
                                            site
                                            (Global invariant.definition.name typeArguments)
                                in
                                { condition = applyCondition site predicate [ value ]
                                , kind = "invariant"
                                , text = invariant.text
                                , range = invariantRange invariantModule invariant
                                , sourcePath = pathOf context invariantModule.home
                                , result = Nothing
                                , isFromOutside = False
                                }
                            )

        Checked.Record fields rest ->
            case rest of
                Nothing ->
                    Dict.toList fields
                        |> List.concatMap
                            (\( fieldName, fieldKind ) ->
                                invariantChecks context
                                    site
                                    (Expr fieldKind site (Part value (Label fieldName)))
                            )

                Just _ ->
                    []

        Checked.Tuple items ->
            items
                |> List.indexedMap
                    (\index itemKind ->
                        invariantChecks context site (Expr itemKind site (Part value (Item index)))
                    )
                |> List.concat

        Checked.Variable _ ->
            []

        Checked.Function _ _ ->
            []

        Checked.Unit ->
            []

        Checked.Poison _ ->
            []


conditionChecks :
    String
    -> Int
    -> List Parameter
    -> Type
    -> Maybe Int
    -> List Core.Condition
    -> List Check
conditionChecks sourcePath site parameters resultType results conditions =
    conditions
        |> List.map
            (\condition ->
                let
                    maybeResult =
                        case results of
                            Just local ->
                                Just (Expr resultType site (Local local []))

                            Nothing ->
                                Nothing

                    arguments =
                        List.map (localExpr site) parameters
                            ++ (case maybeResult of
                                    Just item ->
                                        [ item ]

                                    Nothing ->
                                        []
                               )

                    result =
                        case condition.kind of
                            Requires ->
                                Nothing

                            Ensures ->
                                maybeResult
                in
                { condition = applyCondition site condition.predicate arguments
                , kind =
                    case condition.kind of
                        Requires ->
                            "requires"

                        Ensures ->
                            "ensures"
                , text = condition.text
                , range = condition.range
                , sourcePath = sourcePath
                , result = result
                , isFromOutside = False
                }
            )


rewriteSelf : GlobalName -> GlobalName -> Expr -> Expr
rewriteSelf oldName newName (Expr kind site form) =
    let
        changed =
            case form of
                Global name types ->
                    if name == oldName then
                        Global newName types

                    else
                        form

                _ ->
                    Core.withChildren form (Core.children form |> List.map (rewriteSelf oldName newName))
    in
    Expr kind site changed


guardedBody :
    Context
    -> ModuleId
    -> Definition
    -> List Parameter
    -> Type
    -> List Core.Condition
    -> List Core.Condition
    -> Int
    -> Expr
    -> Int
    -> Expr
    -> Expr
guardedBody context moduleId definition parameters resultType requires ensures resultLocal resultValue site compute =
    let
        modulePath =
            pathOf context moduleId

        pre =
            conditionChecks modulePath site parameters resultType Nothing requires
                ++ (parameters
                        |> List.concatMap
                            (\parameter ->
                                invariantChecks context site (localExpr site parameter)
                            )
                   )

        post =
            conditionChecks modulePath site parameters resultType (Just resultLocal) ensures
                ++ invariantChecks context site resultValue

        after =
            if List.isEmpty post then
                resultValue

            else
                guard moduleId definition.name.name site post resultValue

        computed =
            if List.isEmpty post then
                compute

            else
                Expr resultType
                    site
                    (Let
                        (Group False
                            [ Binding resultLocal "$watchedResult" [] compute ]
                        )
                        after
                    )
    in
    guard moduleId definition.name.name site pre computed


watchDefinition :
    Context
    -> Module
    -> ModuleId
    -> Definition
    -> ( Definition, List Definition, Context )
watchDefinition context owner moduleId definition =
    if Set.member (keyOf definition.name) context.invariantNames then
        ( definition, [], context )

    else
        let
            conditions =
                owner.conditions |> List.filter (\condition -> condition.function == definition.name)

            ( parameters, resultType, originalBody ) =
                case definition.body of
                    Expr kind _ (Lambda arguments body) ->
                        ( arguments, afterArrows (List.length arguments) kind, body )

                    _ ->
                        ( [], typeOfExpr definition.body, definition.body )

            isFunction =
                case definition.body of
                    Expr _ _ (Lambda _ _) ->
                        True

                    _ ->
                        False

            guardedParameter =
                List.any (\parameter -> hasInvariant context.invariants parameter.kind) parameters

            guardedResult =
                hasInvariant context.invariants resultType
        in
        if List.isEmpty conditions && not guardedParameter && not guardedResult then
            ( definition, [], context )

        else
            let
                site =
                    max 0 (siteOfExpr definition.body)

                requires =
                    conditions |> List.filter (\condition -> condition.kind == Requires)

                ensures =
                    conditions |> List.filter (\condition -> condition.kind == Ensures)

                ( resultLocal, nextContext ) =
                    freshLocal context

                resultValue =
                    Expr resultType site (Local resultLocal [])

                bodyFor compute =
                    guardedBody nextContext
                        moduleId
                        definition
                        parameters
                        resultType
                        requires
                        ensures
                        resultLocal
                        resultValue
                        site
                        compute
            in
            if isFunction then
                let
                    workerName =
                        { home = definition.name.home, name = definition.name.name ++ "$watched" }

                    typeArguments =
                        definition.quantified |> List.map (\variable -> Checked.Variable variable.id)

                    callee =
                        Expr (typeOfExpr definition.body) site (Global workerName typeArguments)

                    workerCall =
                        Expr resultType site (Apply callee (List.map (localExpr site) parameters))

                    body =
                        Expr (typeOfExpr definition.body) site (Lambda parameters (bodyFor workerCall))

                    worker =
                        { definition
                            | name = workerName
                            , body = rewriteSelf definition.name workerName definition.body
                        }
                in
                ( { definition | body = body }, [ worker ], nextContext )

            else
                ( { definition | body = bodyFor originalBody }, [], nextContext )


usesName : GlobalName -> Expr -> Bool
usesName wanted (Expr _ _ form) =
    case form of
        Global name _ ->
            name == wanted

        _ ->
            Core.children form |> List.any (usesName wanted)


watchGroup :
    Context
    -> Module
    -> ModuleId
    -> ( Bool, List Definition )
    -> ( ( Bool, List Definition ), List Definition, Context )
watchGroup context owner moduleId ( recursive, members ) =
    let
        step member ( keptMembers, keptExtras, nextContext ) =
            let
                ( watchedMember, moreExtras, memberContext ) =
                    watchDefinition nextContext owner moduleId member
            in
            ( watchedMember :: keptMembers
            , List.foldl (\worker found -> worker :: found) keptExtras moreExtras
            , memberContext
            )

        ( watchedMembers, extras, finalContext ) =
            List.foldl step ( [], [], context ) members
    in
    ( ( recursive, List.reverse watchedMembers ), List.reverse extras, finalContext )


watchModule : Context -> Module -> ( Module, Context )
watchModule context owner =
    let
        step group ( keptGroups, keptWorkers, nextContext ) =
            let
                ( watchedGroup, moreWorkers, groupContext ) =
                    watchGroup nextContext owner owner.home group
            in
            ( watchedGroup :: keptGroups
            , List.foldl (\worker found -> worker :: found) keptWorkers moreWorkers
            , groupContext
            )

        ( groups, workers, finalContext ) =
            List.foldl step ( [], [], context ) owner.definitions

        workerGroups =
            workers
                |> List.reverse
                |> List.map
                    (\worker ->
                        ( usesName worker.name worker.body, [ worker ] )
                    )

        definitions =
            List.reverse groups ++ workerGroups

        allExternals =
            Dict.toList externals
                |> List.foldl (\( view, scheme ) found -> Dict.insert view scheme found) owner.externals
    in
    ( { owner | definitions = definitions, externals = allExternals }, finalContext )


externals : Dict String Scheme
externals =
    let
        variable =
            { id = 0, constraint = Checked.Unconstrained, recordOnly = False }

        value =
            Checked.Variable 0

        once =
            Checked.Function stringType
                (Checked.Function stringType
                    (Checked.Function stringType (Checked.Function intType value))
                )

        withResult =
            Checked.Function stringType
                (Checked.Function stringType
                    (Checked.Function stringType
                        (Checked.Function intType (Checked.Function value value))
                    )
                )
    in
    Dict.fromList
        [ ( "Elm.Kernel.Watched.fail", { variables = [ variable ], body = once } )
        , ( "Elm.Kernel.Watched.refuse", { variables = [ variable ], body = once } )
        , ( "Elm.Kernel.Watched.failWith", { variables = [ variable ], body = withResult } )
        ]


{-| The invariants as functions of their modules, which they are not while nothing asks for them.
-}
withInvariants : List Module -> List Module
withInvariants modules =
    modules
        |> List.map
            (\owner ->
                if List.isEmpty owner.invariants then
                    owner

                else
                    let
                        present =
                            owner.definitions
                                |> List.concatMap Tuple.second
                                |> List.map (\definition -> keyOf definition.name)
                                |> Set.fromList

                        add =
                            owner.invariants
                                |> List.map .definition
                                |> List.filter (\definition -> not (Set.member (keyOf definition.name) present))
                    in
                    if List.isEmpty add then
                        owner

                    else
                        { owner | definitions = owner.definitions ++ [ ( False, add ) ] }
            )


addInvariantEntry :
    ( Module, Invariant )
    -> Dict Key (List ( Module, Invariant ))
    -> Dict Key (List ( Module, Invariant ))
addInvariantEntry (( owner, invariant ) as pair) found =
    case targetName invariant of
        Nothing ->
            found

        Just target ->
            Dict.update (keyOf target)
                (\before -> Just (Maybe.withDefault [] before ++ [ pair ]))
                found


run : Dict ( String, List String ) String -> List Module -> List Module
run paths modules =
    let
        complete =
            withInvariants modules

        invariantList =
            complete
                |> List.concatMap
                    (\owner ->
                        owner.invariants |> List.map (\invariant -> ( owner, invariant ))
                    )

        invariants =
            List.foldl addInvariantEntry Dict.empty invariantList

        names =
            invariantList
                |> List.map (\( _, invariant ) -> keyOf invariant.definition.name)
                |> Set.fromList

        context =
            { invariants = invariants
            , invariantNames = names
            , paths = paths
            , nextLocal = 900000000
            }

        step ownerModule ( kept, nextContext ) =
            let
                ( watched, afterContext ) =
                    watchModule nextContext ownerModule
            in
            ( watched :: kept, afterContext )

        ( watchedModules, _ ) =
            List.foldl step ( [], context ) complete
    in
    List.reverse watchedModules
