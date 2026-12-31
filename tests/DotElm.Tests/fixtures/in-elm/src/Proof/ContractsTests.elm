module Proof.ContractsTests exposing (all)

import Checked exposing (GlobalName, ModuleId, Type(..), typeName)
import Core
    exposing
        ( Binding(..)
        , Condition
        , Constant(..)
        , Definition
        , Expr(..)
        , Form(..)
        , Group(..)
        , Module
        , Parameter
        )
import Dict
import Proof.Contracts as Contracts
import Proof.Model as Model
import Set
import Syntax exposing (ConditionKind(..), Range(..))


all : List ( String, Bool )
all =
    [ ( "contracts.hasContracts needs a condition"
      , not (Contracts.hasContracts (modulesWith [ plainModule "M" [] [] [ "f" ] ]))
            && Contracts.hasContracts (modulesWith [ moduleWithCondition ])
      )
    , ( "contracts.references finds every global and no local"
      , let
            home =
                homeOf "M"

            first =
                nameIn home "first"

            second =
                nameIn home "second"

            third =
                nameIn home "third"

            nested =
                Expr boolType
                    0
                    (Apply
                        (Expr boolType 0 (Global first []))
                        [ Expr boolType
                            0
                            (If
                                (Expr boolType 0 (Global second []))
                                (Expr boolType 0 (Global third []))
                                (constantBool 0)
                            )
                        ]
                    )
        in
        Contracts.references nested
            == Set.fromList [ typeName first, typeName second, typeName third ]
            && Set.isEmpty (Contracts.references (constantBool 0))
      )
    , ( "contracts.prepare does nothing without conditions"
      , let
            owner =
                plainModule "M" [] [ ( False, [ functionDefinition (homeOf "M") "f" ] ) ] [ "f" ]

            prepared =
                Contracts.prepare (modulesWith [ owner ])
        in
        List.isEmpty prepared.contracts
            && Set.isEmpty prepared.forced
            && Dict.isEmpty prepared.consistency
            && Dict.isEmpty prepared.safety
            && Dict.isEmpty prepared.depends
            && Dict.isEmpty prepared.premises
            && Dict.isEmpty prepared.locations
            && List.member "f" (definitionNames prepared.modules)
      )
    , ( "contracts.prepare makes an entry check for ensures only"
      , let
            home =
                homeOf "M"

            functionName =
                nameIn home "f"

            ensuresName =
                nameIn home "ensuresPredicate"

            owner =
                plainModule "M"
                    [ conditionOf functionName Ensures 1 (ensuresPredicate 0 ensuresName) ]
                    [ ( False, [ functionDefinition home "f" ] ) ]
                    [ "f" ]

            prepared =
                Contracts.prepare (modulesWith [ owner ])

            names =
                definitionNames prepared.modules
        in
        case prepared.contracts of
            [ contract ] ->
                contract.declaration.name.name
                    == "f/ensures1"
                    && globalNameOf contract.requires
                    == Just (nameIn home "$requires/f/ensures1")
                    && globalNameOf contract.ensures
                    == Just (nameIn home "$ensures/f/ensures1")
                    && Dict.isEmpty prepared.consistency
                    && Dict.isEmpty prepared.safety
                    && Dict.member (typeName functionName) prepared.premises
                    && List.member "$requires/f/ensures1" names
                    && List.member "$ensures/f/ensures1" names
                    && List.member "f/ensures1" names
                    && List.member "$requiresAll/f" names
                    && not (List.member "$requiresSafe/f/ensures1" names)
                    && Set.member (typeName (nameIn home "f/ensures1")) prepared.forced
                    && not (Set.member (typeName (nameIn home "$requiresAll/f")) prepared.forced)

            _ ->
                False
      )
    , ( "contracts.prepare adds safety and inhabitation for requires"
      , let
            home =
                homeOf "M"

            functionName =
                nameIn home "f"

            requiresName =
                nameIn home "requiresPredicate"

            ensuresName =
                nameIn home "ensuresPredicate"

            owner =
                plainModule "M"
                    [ conditionOf functionName Requires 1 (requiresPredicate 0 requiresName)
                    , conditionOf functionName Ensures 1 (ensuresPredicate 0 ensuresName)
                    ]
                    [ ( False, [ functionDefinition home "f" ] ) ]
                    [ "f" ]

            prepared =
                Contracts.prepare (modulesWith [ owner ])

            safetyName =
                nameIn home "$requiresSafe/f/ensures1"

            inhabitedName =
                nameIn home "$requiresInhabited/f/ensures1"

            names =
                definitionNames prepared.modules
        in
        case prepared.contracts of
            [ contract ] ->
                List.length contract.preconditions
                    == 1
                    && (Dict.get (typeName safetyName) prepared.safety
                            == Just (typeName functionName)
                       )
                    && (Dict.get (typeName inhabitedName) prepared.consistency
                            == Just (typeName functionName)
                       )
                    && List.member "$requiresSafe/f/ensures1" names
                    && List.member "$requiresInhabited/f/ensures1" names
                    && Set.member (typeName safetyName) prepared.forced
                    && Set.member (typeName inhabitedName) prepared.forced

            _ ->
                False
      )
    , ( "contracts.prepare makes one contract for each ensures"
      , let
            home =
                homeOf "M"

            functionName =
                nameIn home "f"

            firstEnsures =
                nameIn home "firstEnsures"

            secondEnsures =
                nameIn home "secondEnsures"

            owner =
                plainModule "M"
                    [ conditionOf functionName Ensures 1 (ensuresPredicate 0 firstEnsures)
                    , conditionOf functionName Ensures 2 (ensuresPredicate 0 secondEnsures)
                    ]
                    [ ( False, [ functionDefinition home "f" ] ) ]
                    [ "f" ]

            prepared =
                Contracts.prepare (modulesWith [ owner ])

            names =
                definitionNames prepared.modules
        in
        case prepared.contracts of
            [ first, second ] ->
                List.map (.declaration >> .name >> .name) prepared.contracts
                    == [ "f/ensures1", "f/ensures2" ]
                    && globalNameOf first.requires
                    == Just (nameIn home "$requires/f/ensures1")
                    && globalNameOf second.requires
                    == Just (nameIn home "$requires/f/ensures1")
                    && globalNameOf first.ensures
                    == Just (nameIn home "$ensures/f/ensures1")
                    && globalNameOf second.ensures
                    == Just (nameIn home "$ensures/f/ensures2")
                    && List.member "$ensures/f/ensures1" names
                    && List.member "$ensures/f/ensures2" names
                    && Dict.isEmpty prepared.safety
                    && Dict.isEmpty prepared.consistency

            _ ->
                False
      )
    , ( "contracts.prepare records a call to a function with requires"
      , let
            targetHome =
                homeOf "B"

            callerHome =
                homeOf "A"

            targetName =
                nameIn targetHome "target"

            callerName =
                nameIn callerHome "caller"

            requiresExpr =
                requiresPredicate 0 (nameIn targetHome "requiresPredicate")

            targetDefinition =
                functionDefinition targetHome "target"

            callerParam =
                parameterOf 1 "value" intType

            callExpr =
                Expr boolType
                    5
                    (Apply
                        (Expr (Checked.Function intType boolType) 5 (Global targetName []))
                        [ Expr intType 5 (Local callerParam.local []) ]
                    )

            callerDefinition =
                definitionOf callerName
                    (lambda 0 [ callerParam ] callExpr)

            targetOwner =
                plainModule "B"
                    [ conditionOf targetName Requires 1 requiresExpr ]
                    [ ( False, [ targetDefinition ] ) ]
                    [ "target" ]

            callerOwner =
                plainModule "A"
                    []
                    [ ( False, [ callerDefinition ] ) ]
                    [ "caller" ]

            prepared =
                Contracts.prepare (modulesWith [ callerOwner, targetOwner ])

            generated =
                nameIn callerHome "caller/requires1 of B.target"
        in
        List.member "caller/requires1 of B.target" (definitionNames prepared.modules)
            && Set.member (typeName generated) prepared.forced
            && ((Dict.get (typeName generated) prepared.locations
                    |> Maybe.map List.length
                )
                    == Just 1
               )
            && (Dict.get (typeName generated) prepared.depends
                    == Just (Set.fromList [ typeName callerName, typeName targetName ])
               )
      )
    , ( "contracts.prepare keeps a remaining parameter for a partial call"
      , let
            targetHome =
                homeOf "B"

            callerHome =
                homeOf "A"

            targetName =
                nameIn targetHome "target2"

            callerName =
                nameIn callerHome "caller2"

            requiresType =
                Checked.Function intType (Checked.Function intType boolType)

            requiresExpr =
                Expr requiresType 0 (Global (nameIn targetHome "requiresPredicate") [])

            targetParam1 =
                parameterOf 1 "first" intType

            targetParam2 =
                parameterOf 2 "second" intType

            targetDefinition =
                definitionOf targetName
                    (lambda 0 [ targetParam1, targetParam2 ] (constantBool 0))

            callerParam =
                parameterOf 1 "value" intType

            callExpr =
                Expr boolType
                    0
                    (Apply
                        (Expr requiresType 0 (Global targetName []))
                        [ Expr intType 0 (Local callerParam.local []) ]
                    )

            callerDefinition =
                definitionOf callerName
                    (lambda 0 [ callerParam ] callExpr)

            targetOwner =
                plainModule "B"
                    [ conditionOf targetName Requires 1 requiresExpr ]
                    [ ( False, [ targetDefinition ] ) ]
                    [ "target2" ]

            callerOwner =
                plainModule "A"
                    []
                    [ ( False, [ callerDefinition ] ) ]
                    [ "caller2" ]

            prepared =
                Contracts.prepare (modulesWith [ callerOwner, targetOwner ])

            generated =
                nameIn callerHome "caller2/requires1 of B.target2"

            parameterNames =
                findDefinition "caller2/requires1 of B.target2" (Dict.get ( "app", [ "A" ] ) prepared.modules)
                    |> Maybe.map .body
                    |> Maybe.map parameterNamesOfLambda
                    |> Maybe.withDefault []
        in
        parameterNames
            == [ "value", "remaining1" ]
            && Dict.member (typeName generated) prepared.locations
      )
    , ( "contracts.prepare wraps a call in its let"
      , let
            targetHome =
                homeOf "B"

            callerHome =
                homeOf "A"

            targetName =
                nameIn targetHome "target"

            callerName =
                nameIn callerHome "caller"

            requiresExpr =
                requiresPredicate 0 (nameIn targetHome "requiresPredicate")

            targetDefinition =
                functionDefinition targetHome "target"

            callerParam =
                parameterOf 1 "value" intType

            boundCall =
                Expr boolType
                    4
                    (Apply
                        (Expr (Checked.Function intType boolType) 4 (Global targetName []))
                        [ Expr intType 4 (Local callerParam.local []) ]
                    )

            letExpr =
                Expr boolType
                    0
                    (Let
                        (Group False [ Binding 7 "bound" [] boundCall ])
                        (Expr boolType 0 (Local 7 []))
                    )

            callerDefinition =
                definitionOf callerName (lambda 0 [ callerParam ] letExpr)

            targetOwner =
                plainModule "B"
                    [ conditionOf targetName Requires 1 requiresExpr ]
                    [ ( False, [ targetDefinition ] ) ]
                    [ "target" ]

            callerOwner =
                plainModule "A"
                    []
                    [ ( False, [ callerDefinition ] ) ]
                    [ "caller" ]

            prepared =
                Contracts.prepare (modulesWith [ callerOwner, targetOwner ])

            generatedBody =
                findDefinition "caller/requires1 of B.target"
                    (Dict.get ( "app", [ "A" ] ) prepared.modules)
                    |> Maybe.map .body
        in
        (generatedBody
            |> Maybe.map hasLet
        )
            == Just True
      )
    , ( "contracts.prepare names call checks by source order"
      , let
            targetAHome =
                homeOf "A"

            targetBHome =
                homeOf "B"

            callerHome =
                homeOf "Caller"

            targetAName =
                nameIn targetAHome "targetA"

            targetBName =
                nameIn targetBHome "targetB"

            callerName =
                nameIn callerHome "caller"

            targetADefinition =
                functionDefinition targetAHome "targetA"

            targetBDefinition =
                functionDefinition targetBHome "targetB"

            callerParam =
                parameterOf 1 "value" intType

            condition =
                Expr boolType 5 (Global (nameIn callerHome "condition") [])

            whenTrue =
                Expr boolType
                    20
                    (Apply
                        (Expr (Checked.Function intType boolType) 20 (Global targetBName []))
                        [ Expr intType 20 (Local callerParam.local []) ]
                    )

            whenFalse =
                Expr boolType
                    10
                    (Apply
                        (Expr (Checked.Function intType boolType) 10 (Global targetAName []))
                        [ Expr intType 10 (Local callerParam.local []) ]
                    )

            callerBody =
                Expr boolType 30 (If condition whenTrue whenFalse)

            callerDefinition =
                definitionOf callerName (lambda 30 [ callerParam ] callerBody)

            moduleA =
                plainModule "A"
                    [ conditionOf targetAName
                        Requires
                        1
                        (requiresPredicate 0 (nameIn targetAHome "requiresPredicate"))
                    ]
                    [ ( False, [ targetADefinition ] ) ]
                    [ "targetA" ]

            moduleB =
                plainModule "B"
                    [ conditionOf targetBName
                        Requires
                        1
                        (requiresPredicate 0 (nameIn targetBHome "requiresPredicate"))
                    ]
                    [ ( False, [ targetBDefinition ] ) ]
                    [ "targetB" ]

            callerOwner =
                plainModule "Caller"
                    []
                    [ ( False, [ callerDefinition ] ) ]
                    [ "caller" ]

            prepared =
                Contracts.prepare (modulesWith [ moduleA, moduleB, callerOwner ])

            callNames =
                definitionNames prepared.modules
                    |> List.filter (String.startsWith "caller/requires")
        in
        callNames
            == [ "caller/requires1 of A.targetA", "caller/requires2 of B.targetB" ]
      )
    , ( "contracts.prepare handles a zero-argument condition"
      , let
            home =
                homeOf "M"

            functionName =
                nameIn home "f0"

            requiresName =
                nameIn home "requiresPredicate"

            ensuresName =
                nameIn home "ensuresPredicate"

            requiresExpr =
                Expr boolType 0 (Global requiresName [])

            ensuresExpr =
                Expr (Checked.Function boolType boolType) 0 (Global ensuresName [])

            definition =
                definitionOf functionName (constantBool 0)

            owner =
                plainModule "M"
                    [ conditionOf functionName Requires 1 requiresExpr
                    , conditionOf functionName Ensures 1 ensuresExpr
                    ]
                    [ ( False, [ definition ] ) ]
                    [ "f0" ]

            prepared =
                Contracts.prepare (modulesWith [ owner ])

            safetyName =
                nameIn home "$requiresSafe/f0/ensures1"

            inhabitedName =
                nameIn home "$requiresInhabited/f0/ensures1"
        in
        case prepared.contracts of
            [ contract ] ->
                contract.declaration.name.name
                    == "f0/ensures1"
                    && (Dict.get (typeName safetyName) prepared.safety
                            == Just (typeName functionName)
                       )
                    && (Dict.get (typeName inhabitedName) prepared.consistency
                            == Just (typeName functionName)
                       )
                    && List.member "$requiresAll/f0" (definitionNames prepared.modules)

            _ ->
                False
      )
    ]


homeOf : String -> ModuleId
homeOf valueName =
    { package = "app", name = [ valueName ] }


nameIn : ModuleId -> String -> GlobalName
nameIn home valueName =
    { home = home, name = valueName }


coreType : String -> String -> Checked.Type
coreType moduleName valueName =
    Checked.Named
        { home = { package = "elm/core@1.0.5", name = [ moduleName ] }, name = valueName }
        []


intType : Checked.Type
intType =
    coreType "Basics" "Int"


boolType : Checked.Type
boolType =
    coreType "Basics" "Bool"


typeOf : Expr -> Checked.Type
typeOf (Expr kind _ _) =
    kind


formOf : Expr -> Form
formOf (Expr _ _ form) =
    form


parameterOf : Int -> String -> Checked.Type -> Parameter
parameterOf local valueName kind =
    { local = local, name = valueName, kind = kind }


lambda : Int -> List Parameter -> Expr -> Expr
lambda site parameters body =
    Expr (Checked.arrows (List.map .kind parameters) (typeOf body)) site (Lambda parameters body)


constantBool : Int -> Expr
constantBool site =
    Expr boolType site (Constant (Bool True))


requiresPredicate : Int -> GlobalName -> Expr
requiresPredicate site name =
    Expr (Checked.Function intType boolType) site (Global name [])


ensuresPredicate : Int -> GlobalName -> Expr
ensuresPredicate site name =
    Expr (Checked.Function intType (Checked.Function boolType boolType)) site (Global name [])


conditionOf : GlobalName -> ConditionKind -> Int -> Expr -> Condition
conditionOf functionName kind number predicate =
    { function = functionName
    , kind = kind
    , isFromName = False
    , number = number
    , predicate = predicate
    , text = ""
    , range = Range 0 0 0 0 0 0
    }


definitionOf : GlobalName -> Expr -> Definition
definitionOf name body =
    { name = name, quantified = [], body = body }


functionDefinition : ModuleId -> String -> Definition
functionDefinition home valueName =
    let
        parameter =
            parameterOf 1 "value" intType
    in
    { name = nameIn home valueName
    , quantified = []
    , body = lambda 0 [ parameter ] (constantBool 0)
    }


modulesWith : List Module -> Model.Modules
modulesWith listed =
    listed
        |> List.map (\owner -> ( ( owner.home.package, owner.home.name ), owner ))
        |> Dict.fromList


sitesRange : List Range
sitesRange =
    List.range 0 40
        |> List.map (\index -> Range (index * 10) 1 1 (index * 10 + 5) 1 5)


plainModule :
    String
    -> List Condition
    -> List ( Bool, List Definition )
    -> List String
    -> Module
plainModule moduleName conditions definitions exports =
    { home = homeOf moduleName
    , annotations = Dict.empty
    , signatures = Dict.empty
    , ruleTexts = Dict.empty
    , conditions = conditions
    , invariants = []
    , types = []
    , aliases = []
    , hidden = []
    , definitions = definitions
    , exports = Set.fromList exports
    , externals = Dict.empty
    , sites = sitesRange
    , derived = Dict.empty
    }


moduleWithCondition : Module
moduleWithCondition =
    let
        home =
            homeOf "M"

        functionName =
            nameIn home "f"

        requires =
            requiresPredicate 0 (nameIn home "requiresPredicate")
    in
    plainModule "M"
        [ conditionOf functionName Requires 1 requires ]
        [ ( False, [ functionDefinition home "f" ] ) ]
        [ "f" ]


definitionNames : Model.Modules -> List String
definitionNames modules =
    modules
        |> Dict.values
        |> List.concatMap (.definitions >> List.concatMap Tuple.second)
        |> List.map (.name >> .name)


globalNameOf : Expr -> Maybe GlobalName
globalNameOf (Expr _ _ form) =
    case form of
        Global name _ ->
            Just name

        _ ->
            Nothing


findDefinition : String -> Maybe Module -> Maybe Definition
findDefinition valueName foundOwner =
    foundOwner
        |> Maybe.map .definitions
        |> Maybe.withDefault []
        |> List.concatMap Tuple.second
        |> List.filter (\definition -> definition.name.name == valueName)
        |> List.head


parameterNamesOfLambda : Expr -> List String
parameterNamesOfLambda expr =
    case formOf expr of
        Lambda parameters _ ->
            List.map .name parameters

        _ ->
            []


hasLet : Expr -> Bool
hasLet (Expr _ _ form) =
    case form of
        Let _ _ ->
            True

        _ ->
            Core.children form |> List.any hasLet
