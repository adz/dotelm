module Proof.Contracts exposing (Prepared, hasContracts, prepare, references)

{-| Conditions become ordinary Boolean core obligations. Their proofs are checked without running the program.
-}

import Array
import Checked exposing (GlobalName, ModuleId, Rule(..), Type(..), TypeName, VariableInfo, typeName)
import Core
    exposing
        ( Binding(..)
        , Branch(..)
        , Condition
        , Constant(..)
        , Definition
        , Expr(..)
        , Form(..)
        , Group(..)
        , Module
        , Parameter
        )
import Dict exposing (Dict)
import Inlining
import Proof.Handed as Handed
import Proof.Model as Model exposing (Contract, Modules)
import Proof.Wording as Wording
import Set exposing (Set)
import Syntax exposing (ConditionKind(..), Range(..))
import Types


type alias Prepared =
    { modules : Modules
    , forced : Set TypeName
    , contracts : List Contract
    , problems : List Model.Problem
    , consistency : Dict TypeName TypeName
    , safety : Dict TypeName TypeName
    , depends : Dict TypeName (Set TypeName)
    , premises : Dict TypeName Expr
    , locations : Dict TypeName (List Condition)
    , hints : Dict TypeName String
    }


{-| `handed` are the functions that the inspected definition hands on, about which `Kept` asks. `asked` are the rules
that the signature of the definition has for its result, by the site where it is made: `Kept` asks for them there.
-}
type alias State =
    { prepared : Prepared
    , nextLocal : Int
    , handed : Set Handed.Use
    , asked : Dict Int (List Rule)
    }


{-| `hint` says what to do when it is about something that a program gives to its functions.
-}
type alias CallUse =
    { contract : Contract
    , site : Int
    , parameters : List Parameter
    , check : Expr
    , hint : Maybe String
    }


type alias CallObligation =
    { caller : GlobalName
    , definition : Definition
    , use : CallUse
    }


references : Expr -> Set TypeName
references (Expr _ _ form) =
    case form of
        Global name _ ->
            Set.singleton (typeName name)

        _ ->
            Core.children form |> List.map references |> List.foldl Set.union Set.empty


hasContracts : Modules -> Bool
hasContracts modules =
    Dict.values modules |> List.any (\owner -> not (List.isEmpty owner.conditions))


freshLocal : State -> ( Int, State )
freshLocal state =
    let
        number =
            state.nextLocal + 1
    in
    ( number, { state | nextLocal = number } )


placeExpression : Int -> Expr -> Expr
placeExpression site (Expr kind _ form) =
    Expr kind site form


typeOf : Expr -> Type
typeOf (Expr kind _ _) =
    kind


siteOf : Expr -> Int
siteOf (Expr _ site _) =
    site


formOf : Expr -> Form
formOf (Expr _ _ form) =
    form


coreName : String -> String -> GlobalName
coreName moduleName name =
    { home = { package = "elm/core@1.0.5", name = [ moduleName ] }, name = name }


boolType : Type
boolType =
    Named (coreName "Basics" "Bool") []


falseExpression : Int -> Expr
falseExpression site =
    expression site boolType (Constant (Bool False))


expression : Int -> Type -> Form -> Expr
expression site kind form =
    Expr kind site form


truth : Int -> Expr
truth site =
    expression site boolType (Constant (Bool True))


guarded : Int -> Expr -> Expr -> Expr
guarded site condition body =
    expression site boolType (If condition body (truth site))


conjunction : Int -> List Expr -> Expr
conjunction site conditions =
    List.foldr
        (\condition rest ->
            expression site boolType (If condition rest (falseExpression site))
        )
        (truth site)
        conditions


call : Int -> Expr -> List Expr -> Expr
call site head arguments =
    let
        placed =
            placeExpression site head
    in
    if List.isEmpty arguments then
        placed

    else
        expression site (resultAfter (typeOf head) arguments) (Apply placed arguments)


resultAfter : Type -> List Expr -> Type
resultAfter kind arguments =
    case arguments of
        [] ->
            kind

        _ :: rest ->
            case kind of
                Function _ next ->
                    resultAfter next rest

                _ ->
                    resultAfter kind rest


lambda : Int -> List Parameter -> Expr -> Expr
lambda site parameters body =
    if List.isEmpty parameters then
        body

    else
        expression site
            (Checked.arrows (List.map .kind parameters) (typeOf body))
            (Lambda parameters body)


argumentsOf : Type -> List Type
argumentsOf kind =
    Types.split kind |> Tuple.first


parametersFor : String -> List Type -> State -> ( List Parameter, State )
parametersFor prefix kinds state =
    let
        indexed =
            List.indexedMap (\index kind -> ( index, kind )) kinds
    in
    mapState
        (\( index, kind ) next ->
            let
                ( local, after ) =
                    freshLocal next
            in
            ( { local = local
              , name = prefix ++ String.fromInt (index + 1)
              , kind = kind
              }
            , after
            )
        )
        indexed
        state


parametersStarting : Int -> String -> List Type -> State -> ( List Parameter, State )
parametersStarting first prefix kinds state =
    let
        indexed =
            List.indexedMap (\index kind -> ( first + index, kind )) kinds
    in
    mapState
        (\( number, kind ) next ->
            let
                ( local, after ) =
                    freshLocal next
            in
            ( { local = local
              , name = prefix ++ String.fromInt number
              , kind = kind
              }
            , after
            )
        )
        indexed
        state


mapState : (item -> State -> ( made, State )) -> List item -> State -> ( List made, State )
mapState step items state =
    case items of
        [] ->
            ( [], state )

        item :: rest ->
            let
                ( one, next ) =
                    step item state

                ( more, end ) =
                    mapState step rest next
            in
            ( one :: more, end )


argumentsFor : Int -> List Parameter -> List Expr
argumentsFor site parameters =
    parameters
        |> List.map (\parameter -> expression site parameter.kind (Local parameter.local []))


requiredArguments : Contract -> List Expr -> List Expr
requiredArguments contract arguments =
    List.take (List.length (argumentsOf (typeOf contract.requires))) arguments


quantifiedArguments : Definition -> List Type
quantifiedArguments definition =
    List.map (\variable -> Variable variable.id) definition.quantified


moduleKey : ModuleId -> ( String, List String )
moduleKey home =
    ( home.package, home.name )


emitProperty : Bool -> Definition -> State -> State
emitProperty isProperty definition state =
    let
        key =
            moduleKey definition.name.home
    in
    case Dict.get key state.prepared.modules of
        Nothing ->
            state

        Just owner ->
            let
                exports =
                    if isProperty then
                        Set.insert definition.name.name owner.exports

                    else
                        owner.exports

                updatedOwner =
                    { owner
                        | definitions = owner.definitions ++ [ ( False, [ definition ] ) ]
                        , exports = exports
                    }

                prepared =
                    state.prepared

                forced =
                    if isProperty then
                        Set.insert (typeName definition.name) prepared.forced

                    else
                        prepared.forced
            in
            { state
                | prepared =
                    { prepared
                        | modules = Dict.insert key updatedOwner prepared.modules
                        , forced = forced
                    }
            }


updatePrepared : (Prepared -> Prepared) -> State -> State
updatePrepared change state =
    { state | prepared = change state.prepared }


contractsFor : Definition -> List Condition -> State -> ( List Contract, State )
contractsFor definition conditions state =
    case conditions of
        [] ->
            ( [], state )

        first :: _ ->
            let
                preconditions =
                    List.filter isRequires conditions

                postconditions =
                    List.filter isEnsures conditions

                site =
                    siteOf first.predicate

                argumentTypes =
                    contractArgumentTypes preconditions postconditions

                ( parameters, afterParameters ) =
                    parametersFor "argument" argumentTypes state

                arguments =
                    argumentsFor site parameters

                requires =
                    contractRequires site preconditions parameters arguments

                ( labelled, afterEnsures ) =
                    postconditionPairs definition site parameters afterParameters postconditions
            in
            ( List.map
                (\( label, ensures ) ->
                    makeContract definition preconditions requires label ensures
                )
                labelled
            , afterEnsures
            )


contractArgumentTypes : List Condition -> List Condition -> List Type
contractArgumentTypes preconditions postconditions =
    case ( preconditions, postconditions ) of
        ( firstRequires :: _, _ ) ->
            argumentsOf (typeOf firstRequires.predicate)

        ( [], firstEnsures :: _ ) ->
            withoutLast (argumentsOf (typeOf firstEnsures.predicate))

        ( [], [] ) ->
            []


contractRequires :
    Int
    -> List Condition
    -> List Parameter
    -> List Expr
    -> Expr
contractRequires site preconditions parameters arguments =
    preconditions
        |> List.map
            (\condition ->
                call (siteOf condition.predicate) condition.predicate arguments
            )
        |> conjunction site
        |> lambda site parameters


makeContract :
    Definition
    -> List Condition
    -> Expr
    -> String
    -> Expr
    -> Contract
makeContract definition preconditions requires label ensures =
    let
        baseName =
            definition.name
    in
    { declaration =
        { name = { baseName | name = baseName.name ++ "/" ++ label }
        , quantified = definition.quantified
        , body = ensures
        }
    , function = definition
    , requires = requires
    , ensures = ensures
    , preconditions = preconditions
    }


isRequires : Condition -> Bool
isRequires condition =
    case condition.kind of
        Requires ->
            True

        Ensures ->
            False


isEnsures : Condition -> Bool
isEnsures condition =
    case condition.kind of
        Ensures ->
            True

        Requires ->
            False


withoutLast : List Type -> List Type
withoutLast items =
    case List.reverse items of
        [] ->
            []

        _ :: rest ->
            List.reverse rest


postconditionPairs :
    Definition
    -> Int
    -> List Parameter
    -> State
    -> List Condition
    -> ( List ( String, Expr ), State )
postconditionPairs definition site parameters state postconditions =
    if not (List.isEmpty postconditions) then
        ( List.map
            (\condition ->
                ( "ensures" ++ String.fromInt condition.number, condition.predicate )
            )
            postconditions
        , state
        )

    else
        let
            resultKind =
                dropArguments (List.length parameters) (typeOf definition.body)

            ( resultLocal, afterResult ) =
                freshLocal state

            result =
                { local = resultLocal, name = "result", kind = resultKind }

            entry =
                lambda site (parameters ++ [ result ]) (truth site)
        in
        ( [ ( "$entry", entry ) ], afterResult )


dropArguments : Int -> Type -> Type
dropArguments count kind =
    if count <= 0 then
        kind

    else
        case kind of
            Function _ rest ->
                dropArguments (count - 1) rest

            _ ->
                dropArguments (count - 1) kind


definePredicate : String -> Contract -> Expr -> State -> ( Expr, State )
definePredicate label contract body state =
    let
        declaration =
            contract.declaration

        baseName =
            declaration.name

        name =
            { baseName | name = "$" ++ label ++ "/" ++ baseName.name }

        definition =
            { name = name, quantified = contract.function.quantified, body = body }

        next =
            emitProperty False definition state
    in
    ( expression (siteOf body)
        (typeOf body)
        (Global name (quantifiedArguments contract.function))
    , next
    )


definePredicates : State -> List Contract -> ( List Contract, State )
definePredicates state contracts =
    let
        foldOne contract ( definedReversed, requiredPredicates, current ) =
            let
                functionKey =
                    typeName contract.function.name
            in
            case Dict.get functionKey requiredPredicates of
                Just requires ->
                    let
                        ( ensures, afterEnsures ) =
                            definePredicate "ensures" contract contract.ensures current
                    in
                    ( { contract | requires = requires, ensures = ensures } :: definedReversed
                    , requiredPredicates
                    , afterEnsures
                    )

                Nothing ->
                    let
                        ( requires, afterRequires ) =
                            definePredicate "requires" contract contract.requires current

                        requiredAfter =
                            Dict.insert functionKey requires requiredPredicates

                        ( ensures, afterEnsures ) =
                            definePredicate "ensures" contract contract.ensures afterRequires
                    in
                    ( { contract | requires = requires, ensures = ensures } :: definedReversed
                    , requiredAfter
                    , afterEnsures
                    )

        ( finalDefinedReversed, _, finalState ) =
            List.foldl foldOne ( [], Dict.empty, state ) contracts

        defined =
            List.reverse finalDefinedReversed
    in
    ( defined
    , updatePrepared (\prepared -> { prepared | contracts = defined }) finalState
    )


emitPostcondition :
    Dict TypeName (List Contract)
    -> Contract
    -> State
    -> State
emitPostcondition byFunction contract state =
    let
        site =
            siteOf contract.declaration.body

        ( parameters, afterParameters ) =
            parametersFor "arg" (argumentsOf (typeOf contract.requires)) state

        arguments =
            argumentsFor site parameters

        requires =
            postconditionRequires byFunction site contract arguments

        actual =
            postconditionActual site contract arguments

        ( check, afterResult ) =
            postconditionCheck site contract arguments actual afterParameters

        namedParameters =
            case contract.function.body of
                Expr _ _ (Lambda original _) ->
                    List.map2 (\parameter source -> { parameter | name = source.name }) parameters original
                        ++ List.drop (List.length original) parameters

                _ ->
                    parameters

        definition =
            { name = contract.declaration.name
            , quantified = contract.function.quantified
            , body = lambda site namedParameters (guarded site requires check)
            }

        afterEmit =
            emitProperty True definition afterResult
    in
    afterEmit
        |> updatePrepared
            (\prepared ->
                { prepared
                    | depends =
                        Dict.insert (typeName definition.name)
                            (Set.singleton (typeName contract.function.name))
                            prepared.depends
                }
            )
        |> emitSafety parameters arguments contract


postconditionRequires :
    Dict TypeName (List Contract)
    -> Int
    -> Contract
    -> List Expr
    -> Expr
postconditionRequires byFunction site contract arguments =
    byFunction
        |> Dict.get (typeName contract.function.name)
        |> Maybe.withDefault []
        |> List.map (\one -> call site one.requires (requiredArguments one arguments))
        |> conjunction site


postconditionActual : Int -> Contract -> List Expr -> Expr
postconditionActual site contract arguments =
    call site
        (expression site
            (typeOf contract.function.body)
            (Global contract.function.name (quantifiedArguments contract.function))
        )
        (requiredArguments contract arguments)


postconditionCheck :
    Int
    -> Contract
    -> List Expr
    -> Expr
    -> State
    -> ( Expr, State )
postconditionCheck site contract arguments actual state =
    let
        ( resultLocal, afterResult ) =
            freshLocal state

        resultBinding =
            Binding resultLocal "result" [] actual

        ensures =
            call site
                contract.ensures
                (requiredArguments contract arguments
                    ++ [ expression site (typeOf actual) (Local resultLocal []) ]
                )
    in
    ( expression site boolType (Let (Group False [ resultBinding ]) ensures)
    , afterResult
    )


emitSafety : List Parameter -> List Expr -> Contract -> State -> State
emitSafety parameters arguments contract state =
    if List.isEmpty contract.preconditions then
        state

    else
        let
            site =
                siteOf contract.declaration.body

            declaration =
                contract.declaration

            baseName =
                declaration.name

            name =
                { baseName | name = "$requiresSafe/" ++ baseName.name }

            predicate =
                call site contract.requires (requiredArguments contract arguments) |> withoutUnused state

            ( conditionLocal, afterCondition ) =
                freshLocal state

            evaluated =
                Binding conditionLocal "condition" [] predicate

            body =
                expression site boolType (Let (Group False [ evaluated ]) (truth site))

            definition =
                { name = name
                , quantified = contract.function.quantified
                , body = lambda site (neededIn body parameters) body
                }

            afterEmit =
                emitProperty True definition afterCondition
        in
        updatePrepared
            (\prepared ->
                { prepared
                    | safety =
                        Dict.insert (typeName name)
                            (typeName contract.function.name)
                            prepared.safety
                }
            )
            afterEmit


{-| The parameters that this uses. The others can be of a type that no value can be made of here, such as a reader.
-}
neededIn : Expr -> List Parameter -> List Parameter
neededIn body parameters =
    case List.filter (\{ local } -> mentionsLocal local body) parameters of
        [] ->
            parameters

        needed ->
            needed


emitEntryPremise : GlobalName -> List Contract -> State -> State
emitEntryPremise target contracts state =
    case contracts of
        [] ->
            state

        first :: _ ->
            let
                site =
                    siteOf first.declaration.body

                ( parameters, afterParameters ) =
                    parametersFor "arg" (argumentsOf (typeOf first.requires)) state

                arguments =
                    argumentsFor site parameters

                premise =
                    contracts
                        |> List.map (\one -> call site one.requires (requiredArguments one arguments))
                        |> conjunction site

                afterConsistency =
                    emitInhabitedPremise target first site parameters premise afterParameters
            in
            emitAllPremise target first contracts site parameters arguments afterConsistency


emitInhabitedPremise :
    GlobalName
    -> Contract
    -> Int
    -> List Parameter
    -> Expr
    -> State
    -> State
emitInhabitedPremise target first site parameters premise state =
    if List.isEmpty first.preconditions then
        state

    else
        let
            baseName =
                first.declaration.name

            name =
                { baseName | name = "$requiresInhabited/" ++ baseName.name }

            negated =
                expression site boolType (If (withoutUnused state premise) (falseExpression site) (truth site))

            inhabitedDefinition =
                { name = name
                , quantified = first.function.quantified
                , body = lambda site (neededIn negated parameters) negated
                }
        in
        emitProperty True inhabitedDefinition state
            |> updatePrepared
                (\prepared ->
                    { prepared
                        | consistency =
                            Dict.insert (typeName name) (typeName target) prepared.consistency
                    }
                )


emitAllPremise :
    GlobalName
    -> Contract
    -> List Contract
    -> Int
    -> List Parameter
    -> List Expr
    -> State
    -> State
emitAllPremise target first contracts site parameters arguments state =
    let
        premiseName =
            { target | name = "$requiresAll/" ++ target.name }

        targetSite =
            siteOf first.function.body

        targetArguments =
            List.map (placeExpression targetSite) arguments

        targetPremise =
            contracts
                |> List.map
                    (\one ->
                        call targetSite
                            (placeExpression targetSite one.requires)
                            (requiredArguments one targetArguments)
                    )
                |> conjunction targetSite

        body =
            lambda targetSite parameters targetPremise

        premiseDefinition =
            { name = premiseName
            , quantified = first.function.quantified
            , body = body
            }

        final =
            emitProperty False premiseDefinition state
    in
    updatePrepared
        (\prepared ->
            { prepared
                | premises =
                    Dict.insert (typeName target)
                        (expression targetSite
                            (typeOf body)
                            (Global premiseName (quantifiedArguments first.function))
                        )
                        prepared.premises
            }
        )
        final


zipPairs : List a -> List b -> List ( a, b )
zipPairs first second =
    case ( first, second ) of
        ( left :: leftRest, right :: rightRest ) ->
            ( left, right ) :: zipPairs leftRest rightRest

        _ ->
            []


instantiate : List VariableInfo -> List Type -> Type -> Type
instantiate variables arguments kind =
    if List.isEmpty variables then
        kind

    else
        let
            replacements =
                zipPairs variables arguments
                    |> List.map (\( variable, argument ) -> ( variable.id, argument ))
                    |> Dict.fromList
        in
        Types.substitute
            (\number ->
                Dict.get number replacements |> Maybe.withDefault (Variable number)
            )
            kind


instantiateRequires : List Type -> Contract -> Contract
instantiateRequires given contract =
    if List.isEmpty given then
        contract

    else
        let
            change =
                instantiate contract.function.quantified given

            placed (Expr kind site form) =
                case form of
                    Global predicate arguments ->
                        Expr (change kind) site (Global predicate (List.map change arguments))

                    _ ->
                        Expr (change kind) site form
        in
        { contract | requires = placed contract.requires }


requiredCalls :
    State
    -> Int
    -> List Contract
    -> List Type
    -> List Expr
    -> ( List CallUse, State )
requiredCalls state site contracts given arguments =
    case contracts |> List.take 1 |> List.filter (\one -> not (List.isEmpty one.preconditions)) of
        [] ->
            ( [], state )

        first :: _ ->
            let
                contract =
                    instantiateRequires given first

                kinds =
                    argumentsOf (typeOf contract.requires)

                supplied =
                    List.take (List.length kinds) arguments

                remainingKinds =
                    List.drop (List.length supplied) kinds

                ( remaining, next ) =
                    parametersFor "remaining" remainingKinds state

                values =
                    supplied ++ argumentsFor site remaining

                check =
                    call site contract.requires values |> withoutUnused state

                use =
                    { contract = contract
                    , site = site
                    , parameters = remaining
                    , check = check
                    , hint = Nothing
                    }
            in
            ( [ use ], next )


{-| The same without arguments that nothing is asked about, when they are only names or functions. So a rule of one
argument does not wait for what is known of another.
-}
withoutUnused : State -> Expr -> Expr
withoutUnused state ((Expr kind site form) as check) =
    let
        isPlain item =
            case formOf item of
                Global _ _ ->
                    True

                Local _ _ ->
                    True

                Lambda _ _ ->
                    True

                _ ->
                    False

        without parameters body items =
            let
                shorter =
                    withoutUnused state body

                isUsed ( parameter, item ) =
                    not (isPlain item) || mentionsLocal parameter.local shorter

                ( used, unused ) =
                    List.map2 Tuple.pair parameters items |> List.partition isUsed

                ( names, values ) =
                    List.unzip used
            in
            if List.length items /= List.length parameters || List.isEmpty unused || List.isEmpty used then
                check

            else
                expression site kind (Apply (lambda site names shorter) values)
    in
    case form of
        If test yes no ->
            expression site kind (If (withoutUnused state test) (withoutUnused state yes) (withoutUnused state no))

        Apply (Expr _ _ (Lambda parameters body)) items ->
            without parameters body items

        Apply (Expr _ _ (Global { home, name } [])) items ->
            case definitionOf state home name |> Maybe.map (.body >> formOf) of
                Just (Lambda parameters body) ->
                    without parameters body items

                _ ->
                    check

        _ ->
            check


transformUses : (Expr -> Expr) -> List CallUse -> List CallUse
transformUses change uses =
    List.map (\use -> { use | check = change use.check }) uses


flattenApplication : Expr -> List Expr -> ( Expr, List Expr )
flattenApplication head arguments =
    case formOf head of
        Apply inner before ->
            flattenApplication inner (before ++ arguments)

        _ ->
            ( head, arguments )


targetUse :
    Dict TypeName (List Contract)
    -> Int
    -> Expr
    -> List Expr
    -> State
    -> ( List CallUse, State )
targetUse byFunction site head arguments state =
    case formOf head of
        Global name given ->
            case Dict.get (typeName name) byFunction of
                Just contracts ->
                    if Set.member ( typeName name, siteOf head ) state.handed then
                        ( [], state )

                    else
                        requiredCalls state site contracts given arguments

                Nothing ->
                    ( [], state )

        _ ->
            collectUses byFunction head state


collectUses :
    Dict TypeName (List Contract)
    -> Expr
    -> State
    -> ( List CallUse, State )
collectUses byFunction item state =
    let
        site =
            siteOf item
    in
    case formOf item of
        Global _ _ ->
            targetUse byFunction site item [] state

        Apply head arguments ->
            collectApplyUses byFunction site head arguments state

        Lambda parameters body ->
            collectLambdaUses byFunction parameters body state

        If condition whenTrue whenFalse ->
            collectIfUses byFunction site condition whenTrue whenFalse state

        Let group body ->
            collectLetUses byFunction site group body state

        Match subject tree branches ->
            matchUses byFunction item subject tree branches state

        _ ->
            let
                ( usesPerChild, final ) =
                    mapState (collectUses byFunction) (Core.children (formOf item)) state
            in
            ( List.concat usesPerChild, final )


collectApplyUses :
    Dict TypeName (List Contract)
    -> Int
    -> Expr
    -> List Expr
    -> State
    -> ( List CallUse, State )
collectApplyUses byFunction site head arguments state =
    let
        ( flatHead, flatArguments ) =
            flattenApplication head arguments
    in
    case composed site flatHead flatArguments of
        Just written ->
            collectUses byFunction written state

        Nothing ->
            collectCallUses byFunction site flatHead flatArguments state


{-| `(first >> second) value` written as the calls that it makes, which show what `second` is given.
-}
composed : Int -> Expr -> List Expr -> Maybe Expr
composed site head arguments =
    let
        inOrder first second value =
            Just (call site second [ call site first [ value ] ])
    in
    case ( formOf head, arguments ) of
        ( Global { home, name } _, [ left, right, value ] ) ->
            if not (isComposition { home = home, name = name }) then
                Nothing

            else if name == "composeR" then
                inOrder left right value

            else
                inOrder right left value

        _ ->
            Nothing


{-| `>>` and `<<`.
-}
isComposition : GlobalName -> Bool
isComposition { home, name } =
    String.startsWith "elm/core@" home.package
        && (home.name == [ "Basics" ])
        && (name == "composeR" || name == "composeL")


collectCallUses :
    Dict TypeName (List Contract)
    -> Int
    -> Expr
    -> List Expr
    -> State
    -> ( List CallUse, State )
collectCallUses byFunction site flatHead flatArguments state =
    let
        ( fromHead, afterHead ) =
            targetUse byFunction site flatHead flatArguments state

        ( fromArguments, afterArguments ) =
            case eachItem afterHead flatHead flatArguments of
                Just walk ->
                    collectItemUses byFunction site walk afterHead

                Nothing ->
                    case programArguments afterHead site flatHead of
                        Just kinds ->
                            mapState (\( kind, argument ) -> collectHandedUses byFunction kind Dict.empty argument)
                                (List.map2 Tuple.pair kinds flatArguments)
                                afterHead
                                |> Tuple.mapFirst List.concat

                        Nothing ->
                            mapState (collectUses byFunction) flatArguments afterHead
                                |> Tuple.mapFirst List.concat
    in
    ( fromHead ++ fromArguments, afterArguments )


{-| What is known of a value that a program gives to its functions: the rules that are asked where it is made. Without
one that is needed, `hint` says what to do.
-}
type alias Given =
    { rules : List Rule, hint : String }


{-| The type of an argument of the function that makes a program, with what is known of the values of its variables.
-}
type alias Handing =
    { kind : Type, known : Type -> Given }


{-| A running program gives `update` and `view` only what `init` and `update` made. The signature of the definition with
the program can name the types of the model and the messages, and then they are asked where they are made. Nobody asks
about the flags, which come from outside.
-}
programArguments : State -> Int -> Expr -> Maybe (List Handing)
programArguments state site head =
    let
        asked =
            Dict.get site state.asked |> Maybe.withDefault []

        ofArgument index =
            asked
                |> List.filterMap
                    (\rule ->
                        case rule of
                            InArgument at inner ->
                                if at == index then
                                    Just inner

                                else
                                    Nothing

                            _ ->
                                Nothing
                    )

        fact index =
            if index == 0 then
                { rules = [], hint = Wording.flagsHint }

            else
                { rules = ofArgument index, hint = Wording.programHint }

        known arguments one =
            arguments
                |> List.indexedMap (\index argument -> ( argument == one && isVariable one, fact index ))
                |> List.filter Tuple.first
                |> List.head
                |> Maybe.map Tuple.second
                |> Maybe.withDefault { rules = [], hint = Wording.programHint }
    in
    case formOf head of
        Global { home, name } _ ->
            case definitionOf state home name |> Maybe.map (.body >> typeOf >> Types.split) of
                Just ( kinds, Checked.Named made arguments ) ->
                    if made.name == "Program" && made.home.name == [ "Platform" ] then
                        kinds
                            |> List.map (\kind -> { kind = kind, known = known arguments })
                            |> Just

                    else
                        Nothing

                _ ->
                    Nothing

        _ ->
            Nothing


isVariable : Type -> Bool
isVariable kind =
    case kind of
        Checked.Variable _ ->
            True

        _ ->
            False


{-| The uses in a function that is given to a program. Nothing is asked about a rule that a signature names when it is
asked where the program gets the value. `given` are the names of what the program gives.
-}
collectHandedUses :
    Dict TypeName (List Contract)
    -> Handing
    -> Dict Int Given
    -> Expr
    -> State
    -> ( List CallUse, State )
collectHandedUses byFunction { kind, known } given item state =
    let
        isWritten { contract } =
            contract.preconditions |> List.any (.isFromName >> not)

        inParts parts =
            mapState
                (\( partKind, part ) -> collectHandedUses byFunction { kind = partKind, known = known } given part)
                parts
                state
                |> Tuple.mapFirst List.concat

        kindOfField label =
            case kind of
                Checked.Record fields _ ->
                    Dict.get label fields |> Maybe.withDefault kind

                _ ->
                    kind
    in
    case formOf item of
        Lambda parameters body ->
            let
                named =
                    List.map2 (\{ local } input -> ( local, known input )) parameters (argumentsOf kind)

                hintFor use =
                    named
                        |> List.filter (\( local, _ ) -> mentionsLocal local use.check)
                        |> List.head
                        |> Maybe.map (Tuple.second >> .hint)

                finished use =
                    { use
                        | parameters = parameters ++ use.parameters
                        , hint = use.hint |> Maybe.map Just |> Maybe.withDefault (hintFor use)
                    }
            in
            collectHandedUses byFunction
                { kind = dropArguments (List.length parameters) kind, known = known }
                (Dict.union (Dict.fromList named) given)
                body
                state
                |> Tuple.mapFirst (List.map finished)

        Core.Record fields ->
            inParts (List.map (Tuple.mapFirst kindOfField) fields)

        ListOf items ->
            inParts (List.map (Tuple.pair kind) items)

        Core.Tuple items ->
            inParts (List.map (Tuple.pair kind) items)

        _ ->
            let
                ( head, arguments ) =
                    flattenApplication item []

                factOf argument =
                    case formOf argument of
                        Local local _ ->
                            Dict.get local given

                        _ ->
                            Nothing

                facts =
                    List.map factOf arguments ++ List.map (known >> Just) (argumentsOf kind)

                isAsked rules fact =
                    List.all (\rule -> fact |> Maybe.map (.rules >> List.member rule) |> Maybe.withDefault False) rules

                unasked =
                    List.map2 Tuple.pair (takenBy state head) facts
                        |> List.filter (\( rules, fact ) -> not (isAsked rules fact))
                        |> List.map Tuple.second

                hint =
                    unasked |> List.filterMap (Maybe.map .hint) |> List.head

                isOnlyGiven =
                    List.all (factOf >> (/=) Nothing) arguments

                ( uses, after ) =
                    collectUses byFunction item state
            in
            if isOnlyGiven && isGlobal head && List.isEmpty unasked then
                ( List.filter isWritten uses, after )

            else
                ( List.map (\use -> { use | hint = hint }) uses, after )


isGlobal : Expr -> Bool
isGlobal item =
    case formOf item of
        Global _ _ ->
            True

        _ ->
            False


{-| The rules that the signature of a function has for each of its arguments.
-}
takenBy : State -> Expr -> List (List Rule)
takenBy { prepared } item =
    case formOf item of
        Global name _ ->
            Dict.get (moduleKey name.home) prepared.modules
                |> Maybe.andThen (.signatures >> Dict.get (typeName name))
                |> Maybe.map .takes
                |> Maybe.withDefault []

        _ ->
            []


{-| The rules of the result of a definition, at each site where the result is made.
-}
askedOf : State -> Definition -> Dict Int (List Rule)
askedOf { prepared } { name, body } =
    let
        made count ((Expr _ _ form) as item) =
            case form of
                Lambda parameters inner ->
                    if List.length parameters <= count then
                        made (count - List.length parameters) inner

                    else
                        []

                If _ yes no ->
                    made count yes ++ made count no

                Let _ inner ->
                    made count inner

                Match _ _ branches ->
                    List.concatMap (\(Branch _ inner) -> made count inner) branches

                _ ->
                    if count == 0 then
                        [ siteOf item ]

                    else
                        []
    in
    case Dict.get (moduleKey name.home) prepared.modules |> Maybe.andThen (.signatures >> Dict.get (typeName name)) of
        Just { takes, gives } ->
            if List.isEmpty gives then
                Dict.empty

            else
                made (List.length takes) body |> List.map (\site -> ( site, gives )) |> Dict.fromList

        Nothing ->
            Dict.empty


{-| `given` are the lists that the first arguments of the function come from.
-}
type alias Walk =
    { function : Expr, others : List Expr, list : Expr, given : List Expr }


{-| A call that gives nothing but the items of a list to a function first, or the keys and values of a Dict. The type
of the called function shows it: it has a variable for the items, and values of that type only come from the list. Only
elm's own packages count, because a .NET function could make a value of any type out of nothing.
-}
eachItem : State -> Expr -> List Expr -> Maybe Walk
eachItem state head arguments =
    case ( formOf head, arguments, List.reverse arguments ) of
        ( Global { home, name } _, function :: rest, list :: _ ) ->
            if String.startsWith "elm/" home.package && not (List.isEmpty rest) then
                let
                    walk given =
                        { function = function
                        , others = List.take (List.length rest - 1) rest
                        , list = list
                        , given = given
                        }

                    itemsBy listed kinds kind =
                        call (siteOf list)
                            (expression (siteOf list)
                                (Checked.arrows [ typeOf list ] (Checked.Named listType [ kind ]))
                                (Global listed kinds)
                            )
                            [ list ]
                in
                case ( definitionOf state home name |> Maybe.map givesItems, typeOf list ) of
                    ( Just ( count, 1 ), _ ) ->
                        if count == List.length arguments then
                            Just (walk [ list ])

                        else
                            Nothing

                    ( Just ( count, 2 ), Checked.Named dict [ key, value ] ) ->
                        if count == List.length arguments then
                            Just
                                (walk
                                    [ itemsBy { dict | name = "keys" } [ key, value ] key
                                    , itemsBy { dict | name = "values" } [ key, value ] value
                                    ]
                                )

                        else
                            Nothing

                    _ ->
                        Nothing

            else
                Nothing

        _ ->
            Nothing


listType : GlobalName
listType =
    coreName "List" "List"


definitionOf : State -> ModuleId -> String -> Maybe Definition
definitionOf { prepared } home name =
    Dict.get ( home.package, home.name ) prepared.modules
        |> Maybe.andThen
            (.definitions
                >> flattenDefinitions
                >> List.filter (\definition -> definition.name.name == name)
                >> List.head
            )


{-| How many arguments a function has that gives the items of its last one to its first one, and how many it gives at
once: the item of a list, or the key and the value of a Dict. It is 0 for any other.
-}
givesItems : Definition -> ( Int, Int )
givesItems { quantified, body } =
    let
        ( parameters, _ ) =
            Types.split (typeOf body)

        isFree id =
            quantified
                |> List.filter (\variable -> variable.id == id)
                |> List.map .constraint
                |> List.any (\constraint -> constraint == Checked.Unconstrained || constraint == Checked.Comparable)

        mentions kind id =
            Set.member id (Types.mentioned kind Set.empty)

        between =
            List.drop 1 parameters |> List.reverse |> List.drop 1

        gives ids others =
            if
                List.all isFree ids
                    && not (List.any (\kind -> List.any (mentions kind) ids) (others ++ between))
                    && Set.size (Set.fromList ids)
                    == List.length ids
            then
                ( List.length parameters, List.length ids )

            else
                ( 0, 0 )

        isFrom name kind =
            kind.name == name && kind.home == (coreName name name).home
    in
    case ( parameters, List.reverse parameters ) of
        ( (Checked.Function (Checked.Variable first) made) :: _ :: _, last :: _ ) ->
            case ( last, made ) of
                ( Checked.Named list [ Checked.Variable item ], _ ) ->
                    if isFrom "List" list && item == first then
                        gives [ item ] [ made ]

                    else
                        ( 0, 0 )

                ( Checked.Named dict [ key, value ], Checked.Function (Checked.Variable second) rest ) ->
                    if isFrom "Dict" dict && key == Checked.Variable first && value == Checked.Variable second then
                        gives [ first, second ] [ rest ]

                    else
                        ( 0, 0 )

                _ ->
                    ( 0, 0 )

        _ ->
            ( 0, 0 )


{-| What the function needs is asked for the items of the list, and not for every value.
-}
collectItemUses :
    Dict TypeName (List Contract)
    -> Int
    -> Walk
    -> State
    -> ( List CallUse, State )
collectItemUses byFunction site { function, others, list, given } state =
    let
        count =
            List.length given

        ( ( items, body ), afterItems ) =
            case formOf function of
                Lambda parameters inner ->
                    if List.length parameters >= count then
                        ( ( List.take count parameters, lambda site (List.drop count parameters) inner ), state )

                    else
                        applied

                _ ->
                    applied

        applied =
            parametersFor "item" (argumentsOf (typeOf function) |> List.take count) state
                |> Tuple.mapFirst (\own -> ( own, call site function (argumentsFor site own) ))

        ( ofFunction, afterFunction ) =
            collectUses byFunction body afterItems

        ( ofOthers, final ) =
            mapState (collectUses byFunction) (others ++ [ list ]) afterFunction

        -- It is asked for each value and any key, or for each key when that is all that it is about.
        asked use =
            case
                List.map2 Tuple.pair items given
                    |> List.reverse
                    |> List.partition (\( item, _ ) -> mentionsLocal item.local use.check)
            of
                ( ( item, from ) :: alsoAbout, _ ) ->
                    { use
                        | parameters = List.map Tuple.first alsoAbout ++ use.parameters
                        , check = forAll item from use.check
                    }

                ( [], ( item, from ) :: _ ) ->
                    { use | check = forAll item from use.check }

                ( [], [] ) ->
                    use

        -- The rule of a type says each part for all items, and so does this.
        forAll item from =
            conditionsIn final >> List.map (forEach item from) >> conjunction site

        forEach item from check =
            expression site
                boolType
                (Apply
                    (expression site
                        (Checked.arrows [ Checked.arrows [ item.kind ] boolType, typeOf from ] boolType)
                        (Global { home = listType.home, name = "all" } [ item.kind ])
                    )
                    [ lambda site [ item ] check, from ]
                )
    in
    ( List.map asked ofFunction ++ List.concat ofOthers, final )


{-| The conditions that a check is made of. All of them hold just when it does, and each is only looked at when those
before it hold.
-}
conditionsIn : State -> Expr -> List Expr
conditionsIn state ((Expr _ site form) as check) =
    let
        inBody parameters items body =
            case conditionsIn state body of
                [ _ ] ->
                    [ check ]

                several ->
                    several |> List.map (\one -> expression site boolType (Apply (lambda site parameters one) items))
    in
    case form of
        If test yes (Expr _ _ (Constant (Bool False))) ->
            conditionsIn state test ++ conditionsIn state yes

        Constant (Bool True) ->
            []

        Apply (Expr _ _ (Lambda parameters body)) items ->
            inBody parameters items body

        Apply (Expr _ _ (Global { home, name } [])) items ->
            case ( String.startsWith "$requires/" name, definitionOf state home name |> Maybe.map (.body >> formOf) ) of
                ( True, Just (Lambda parameters body) ) ->
                    inBody parameters items body

                _ ->
                    [ check ]

        _ ->
            [ check ]


mentionsLocal : Int -> Expr -> Bool
mentionsLocal wanted (Expr _ _ form) =
    case form of
        Local local _ ->
            local == wanted

        _ ->
            Core.children form |> List.any (mentionsLocal wanted)


collectLambdaUses :
    Dict TypeName (List Contract)
    -> List Parameter
    -> Expr
    -> State
    -> ( List CallUse, State )
collectLambdaUses byFunction parameters body state =
    let
        ( uses, afterBody ) =
            collectUses byFunction body state
    in
    ( List.map
        (\use -> { use | parameters = parameters ++ use.parameters })
        uses
    , afterBody
    )


collectIfUses :
    Dict TypeName (List Contract)
    -> Int
    -> Expr
    -> Expr
    -> Expr
    -> State
    -> ( List CallUse, State )
collectIfUses byFunction site condition whenTrue whenFalse state =
    let
        ( conditionUses, afterCondition ) =
            collectUses byFunction condition state

        ( trueUses, afterTrue ) =
            collectUses byFunction whenTrue afterCondition

        ( falseUses, afterFalse ) =
            collectUses byFunction whenFalse afterTrue
    in
    ( conditionUses
        ++ transformUses (guarded site condition) trueUses
        ++ transformUses
            (\check -> expression site boolType (If condition (truth site) check))
            falseUses
    , afterFalse
    )


collectLetUses :
    Dict TypeName (List Contract)
    -> Int
    -> Group
    -> Expr
    -> State
    -> ( List CallUse, State )
collectLetUses byFunction site group body state =
    let
        ( bodyUses, afterBody ) =
            collectUses byFunction body state

        ( bindingUses, afterBindings ) =
            mapState (collectUses byFunction) (bindingsBodies group) afterBody
    in
    ( (bodyUses ++ List.concat bindingUses)
        |> transformUses
            (\check -> expression site boolType (Let group check))
    , afterBindings
    )


bindingsBodies : Group -> List Expr
bindingsBodies (Group _ bindings) =
    List.map (\(Binding _ _ _ value) -> value) bindings


matchUses :
    Dict TypeName (List Contract)
    -> Expr
    -> Expr
    -> Core.Tree
    -> List Branch
    -> State
    -> ( List CallUse, State )
matchUses byFunction item subject tree branches state =
    let
        site =
            siteOf item

        ( subjectUses, afterSubject ) =
            collectUses byFunction subject state

        ( branchUses, final ) =
            collectBranches byFunction site subject tree branches branches 0 afterSubject
    in
    ( subjectUses ++ branchUses, final )


collectBranches :
    Dict TypeName (List Contract)
    -> Int
    -> Expr
    -> Core.Tree
    -> List Branch
    -> List Branch
    -> Int
    -> State
    -> ( List CallUse, State )
collectBranches byFunction site subject tree allBranches branches index state =
    case branches of
        [] ->
            ( [], state )

        (Branch _ body) :: rest ->
            let
                ( uses, afterBody ) =
                    collectUses byFunction body state

                changed =
                    List.map
                        (\use ->
                            { use
                                | check =
                                    expression site
                                        boolType
                                        (Match subject tree (checkedBranches allBranches index use.check site))
                            }
                        )
                        uses

                ( more, final ) =
                    collectBranches byFunction site subject tree allBranches rest (index + 1) afterBody
            in
            ( changed ++ more, final )


checkedBranches : List Branch -> Int -> Expr -> Int -> List Branch
checkedBranches branches selectedIndex selectedCheck site =
    List.indexedMap
        (\branchIndex (Branch parameters body) ->
            Branch parameters
                (if branchIndex == selectedIndex then
                    selectedCheck

                 else
                    truth site
                )
        )
        branches


predicateOwners : List Contract -> Dict TypeName ( Contract, Bool )
predicateOwners contracts =
    let
        one contract =
            (case formOf contract.requires of
                Global name _ ->
                    [ ( typeName name, ( contract, False ) ) ]

                _ ->
                    []
            )
                ++ (case formOf contract.ensures of
                        Global name _ ->
                            [ ( typeName name, ( contract, True ) ) ]

                        _ ->
                            []
                   )
    in
    contracts |> List.concatMap one |> Dict.fromList


inspectDefinition :
    Dict TypeName (List Contract)
    -> Dict TypeName ( Contract, Bool )
    -> Definition
    -> State
    -> ( List CallObligation, State )
inspectDefinition byFunction owners definition state =
    let
        ( completeBody, allParameters, afterRemaining ) =
            inspectBody definition state

        rootArguments =
            argumentsFor (siteOf completeBody) allParameters

        ( premises, caller ) =
            inspectPremise byFunction owners definition completeBody rootArguments

        ( uses, final ) =
            collectUses byFunction completeBody afterRemaining
    in
    ( List.map (inspectUse caller definition allParameters premises) uses, final )


inspectBody :
    Definition
    -> State
    -> ( Expr, List Parameter, State )
inspectBody definition state =
    let
        ( parameters, body ) =
            case formOf definition.body of
                Lambda params inner ->
                    ( params, inner )

                _ ->
                    ( [], definition.body )

        ( remaining, afterRemaining ) =
            parametersStarting (List.length parameters + 1)
                "arg"
                (argumentsOf (typeOf body))
                state

        completeBody =
            if List.isEmpty remaining then
                body

            else
                call (siteOf body) body (argumentsFor (siteOf body) remaining)
    in
    ( completeBody, parameters ++ remaining, afterRemaining )


inspectPremise :
    Dict TypeName (List Contract)
    -> Dict TypeName ( Contract, Bool )
    -> Definition
    -> Expr
    -> List Expr
    -> ( List Expr, GlobalName )
inspectPremise byFunction owners definition completeBody rootArguments =
    let
        foundOwner =
            Dict.get (typeName definition.name) owners

        own =
            case foundOwner of
                Just ( contract, True ) ->
                    [ contract ]

                _ ->
                    byFunction
                        |> Dict.get (typeName definition.name)
                        |> Maybe.withDefault []

        premises =
            List.map
                (\contract ->
                    call (siteOf completeBody)
                        contract.requires
                        (requiredArguments contract rootArguments)
                )
                own

        caller =
            case foundOwner of
                Just ( contract, _ ) ->
                    contract.function.name

                Nothing ->
                    definition.name
    in
    ( premises, caller )


inspectUse :
    GlobalName
    -> Definition
    -> List Parameter
    -> List Expr
    -> CallUse
    -> CallObligation
inspectUse caller definition allParameters premises use =
    { caller = caller
    , definition = definition
    , use =
        { use
            | parameters = allParameters ++ use.parameters
            , check = guarded use.site (conjunction use.site premises) use.check
        }
    }


flattenDefinitions : List ( Bool, List Definition ) -> List Definition
flattenDefinitions groups =
    groups |> List.concatMap Tuple.second


{-| The modules with small functions written out where they are given a function that needs a condition. In
`found |> Maybe.map half`, `half` is only called with what `found` has, and what is written out shows that. A function
with a condition of its own, or that calls one, stays a call, so that none is lost or asked twice.
-}
withFunctionsPlaced : Dict TypeName (List Contract) -> Modules -> Modules
withFunctionsPlaced byFunction modules =
    let
        needsCondition definition =
            references definition.body |> Set.toList |> List.any (\name -> Dict.member name byFunction)

        choice =
            { isWritten =
                \definition ->
                    not
                        (Dict.member (typeName definition.name) byFunction
                            || needsCondition definition
                            || isComposition definition.name
                        )
            , isChanged = needsCondition
            }
    in
    List.map2 Tuple.pair (Dict.keys modules) (Inlining.inlineOnly choice (Dict.values modules)) |> Dict.fromList


findCalls :
    Dict TypeName (List Contract)
    -> Modules
    -> Prepared
    -> State
    -> ( List CallObligation, State )
findCalls byFunction original prepared state =
    let
        owners =
            predicateOwners prepared.contracts

        declarations =
            prepared.contracts
                |> List.map (\contract -> typeName contract.declaration.name)
                |> Set.fromList

        inspected =
            withFunctionsPlaced byFunction original
                |> Dict.toList
                |> List.map
                    (\( key, owner ) ->
                        let
                            predicates =
                                prepared.modules
                                    |> Dict.get key
                                    |> Maybe.map (.definitions >> flattenDefinitions)
                                    |> Maybe.withDefault []
                                    |> List.filter (\definition -> Dict.member (typeName definition.name) owners)
                        in
                        ( key
                        , { owner | definitions = owner.definitions ++ [ ( False, predicates ) ] }
                        )
                    )
                |> Dict.fromList

        definitions =
            inspected |> Dict.values |> List.concatMap (.definitions >> flattenDefinitions)

        known =
            Handed.knownOf original

        handed =
            known.definitions |> Dict.map (\_ -> Handed.inDefinition known >> .followed)
    in
    inspectAll { byFunction = byFunction, owners = owners, declarations = declarations, handed = handed }
        definitions
        state


type alias Inspecting =
    { byFunction : Dict TypeName (List Contract)
    , owners : Dict TypeName ( Contract, Bool )
    , declarations : Set TypeName
    , handed : Dict TypeName (Set Handed.Use)
    }


inspectAll : Inspecting -> List Definition -> State -> ( List CallObligation, State )
inspectAll inspecting definitions state =
    case definitions of
        [] ->
            ( [], state )

        definition :: rest ->
            let
                key =
                    typeName definition.name
            in
            if Set.member key inspecting.declarations then
                inspectAll inspecting rest state

            else
                let
                    ( found, afterFound ) =
                        { state
                            | handed = Dict.get key inspecting.handed |> Maybe.withDefault Set.empty
                            , asked = askedOf state definition
                        }
                            |> inspectDefinition inspecting.byFunction inspecting.owners definition

                    ( more, final ) =
                        inspectAll inspecting rest afterFound
                in
                ( found ++ more, final )


groupByFirst : (item -> comparable) -> List item -> List ( comparable, List item )
groupByFirst keyOfItem items =
    let
        add item foundGroups =
            let
                key =
                    keyOfItem item
            in
            addToGroup key item foundGroups

        found =
            List.foldl add [] items
    in
    List.map (\( key, listed ) -> ( key, List.reverse listed )) found


addToGroup : comparable -> item -> List ( comparable, List item ) -> List ( comparable, List item )
addToGroup key item groups =
    case groups of
        [] ->
            [ ( key, [ item ] ) ]

        ( foundKey, listed ) :: rest ->
            if foundKey == key then
                ( foundKey, item :: listed ) :: rest

            else
                ( foundKey, listed ) :: addToGroup key item rest


emitCalls : Modules -> Prepared -> List CallObligation -> Prepared
emitCalls original prepared calls =
    let
        groups =
            groupByFirst (\obligation -> typeName obligation.caller) calls

        emitGroup ( _, listed ) current =
            case listed of
                [] ->
                    current

                first :: _ ->
                    emitCaller original current first.caller listed
    in
    List.foldl emitGroup prepared groups


emitCaller : Modules -> Prepared -> GlobalName -> List CallObligation -> Prepared
emitCaller original prepared caller listed =
    case Dict.get (moduleKey caller.home) original of
        Nothing ->
            prepared

        Just owner ->
            let
                ordered =
                    orderedCalls owner listed
            in
            List.foldl (emitIndexedCall caller) prepared (List.indexedMap Tuple.pair ordered)


orderedCalls : Module -> List CallObligation -> List CallObligation
orderedCalls owner listed =
    let
        sites =
            owner.sites |> Array.fromList

        position obligation =
            let
                (Range start _ _ stop _ _) =
                    Array.get obligation.use.site sites
                        |> Maybe.withDefault (Range 0 0 0 0 0 0)
            in
            ( start, stop )
    in
    listed
        |> List.indexedMap Tuple.pair
        |> List.sortBy
            (\( originalIndex, obligation ) ->
                let
                    ( start, stop ) =
                        position obligation
                in
                ( start, stop, originalIndex )
            )
        |> List.map Tuple.second


emitIndexedCall :
    GlobalName
    -> ( Int, CallObligation )
    -> Prepared
    -> Prepared
emitIndexedCall caller ( index, obligation ) current =
    emitOneCall caller index obligation current


emitOneCall : GlobalName -> Int -> CallObligation -> Prepared -> Prepared
emitOneCall caller index obligation current =
    let
        usage =
            obligation.use

        target =
            String.join "."
                (usage.contract.function.name.home.name
                    ++ [ usage.contract.function.name.name ]
                )

        name =
            { caller
                | name =
                    caller.name
                        ++ "/requires"
                        ++ String.fromInt (index + 1)
                        ++ " of "
                        ++ target
            }

        definition =
            { name = name
            , quantified = obligation.definition.quantified
            , body = lambda usage.site usage.parameters usage.check
            }

        afterEmit =
            emitState True definition current
    in
    { afterEmit
        | hints = Dict.update (typeName name) (\_ -> usage.hint) afterEmit.hints
        , locations =
            Dict.insert (typeName name) usage.contract.preconditions afterEmit.locations
        , depends =
            Dict.insert (typeName name)
                (Set.fromList
                    [ typeName caller, typeName usage.contract.function.name ]
                )
                afterEmit.depends
    }


emitState : Bool -> Definition -> Prepared -> Prepared
emitState isProperty definition prepared =
    let
        key =
            moduleKey definition.name.home
    in
    case Dict.get key prepared.modules of
        Nothing ->
            prepared

        Just owner ->
            let
                exports =
                    if isProperty then
                        Set.insert definition.name.name owner.exports

                    else
                        owner.exports

                updatedOwner =
                    { owner
                        | definitions = owner.definitions ++ [ ( False, [ definition ] ) ]
                        , exports = exports
                    }

                forced =
                    if isProperty then
                        Set.insert (typeName definition.name) prepared.forced

                    else
                        prepared.forced
            in
            { prepared
                | modules = Dict.insert key updatedOwner prepared.modules
                , forced = forced
            }


prepare : Modules -> Prepared
prepare modules =
    let
        definitions =
            modules
                |> Dict.values
                |> List.concatMap (.definitions >> flattenDefinitions)
                |> List.map (\definition -> ( typeName definition.name, definition ))
                |> Dict.fromList

        initial =
            initialState modules

        ( contracts, afterContracts ) =
            makeContracts definitions modules initial

        ( defined, afterDefined ) =
            definePredicates afterContracts contracts

        grouped =
            groupContractsByFunction defined

        byFunction =
            grouped
                |> List.map (\( key, ( _, listed ) ) -> ( key, listed ))
                |> Dict.fromList

        afterPostconditions =
            List.foldl (emitPostcondition byFunction) afterDefined defined

        afterPremises =
            List.foldl
                (\( _, ( target, listed ) ) current ->
                    emitEntryPremise target listed current
                )
                afterPostconditions
                grouped

        ( calls, afterCalls ) =
            findCalls byFunction modules afterPremises.prepared afterPremises
    in
    emitCalls modules afterCalls.prepared calls


initialState : Modules -> State
initialState modules =
    { prepared =
        { modules = modules
        , forced = Set.empty
        , contracts = []
        , problems = []
        , consistency = Dict.empty
        , safety = Dict.empty
        , depends = Dict.empty
        , premises = Dict.empty
        , locations = Dict.empty
        , hints = Dict.empty
        }
    , nextLocal = 2000000
    , handed = Set.empty
    , asked = Dict.empty
    }


groupContractsByFunction : List Contract -> List ( TypeName, ( GlobalName, List Contract ) )
groupContractsByFunction defined =
    groupByFirst (\contract -> typeName contract.function.name) defined
        |> List.filterMap
            (\( key, listed ) ->
                case listed of
                    first :: _ ->
                        Just ( key, ( first.function.name, listed ) )

                    [] ->
                        Nothing
            )
        |> List.sortBy Tuple.first


makeContracts :
    Dict TypeName Definition
    -> Modules
    -> State
    -> ( List Contract, State )
makeContracts definitions modules state =
    let
        groups =
            modules
                |> Dict.values
                |> List.concatMap
                    (\owner ->
                        groupByFirst (\condition -> typeName condition.function) owner.conditions
                    )

        addGroup ( key, listed ) ( made, current ) =
            case Dict.get key definitions of
                Just definition ->
                    let
                        ( found, next ) =
                            contractsFor definition listed current
                    in
                    ( made ++ found, next )

                Nothing ->
                    ( made, current )
    in
    List.foldl addGroup ( [], state ) groups
