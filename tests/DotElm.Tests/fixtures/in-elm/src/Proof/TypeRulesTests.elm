module Proof.TypeRulesTests exposing (all)

import Checked exposing (GlobalName, ModuleId, TypeName, typeName)
import Core exposing (Definition, Module)
import Dict exposing (Dict)
import Proof.Model as Model
import Proof.Rules as Rules
import Proof.TypeRules as TypeRules
import Proof.Wording as Wording
import Set exposing (Set)
import Syntax exposing (ConditionKind(..), Range(..))


all : List ( String, Bool )
all =
    [ ( "inputs empty", inputsEmpty )
    , ( "inputs groups by type in order", inputsGroups )
    , ( "consistency proved blocks obligation", consistencyProved )
    , ( "consistency refuted with compiled phrase allows obligation", consistencyRefutedCompiled )
    , ( "consistency refuted without phrase makes obligation unknown", consistencyRefutedOther )
    , ( "bounded proved obligation becomes unknown", boundedObligation )
    , ( "contradictory argument type makes answer unknown", contradictoryArgument )
    , ( "uncertain argument type makes answer unknown", uncertainArgument )
    , ( "contradictory rules produce an answer with both names", contradictoryRules )
    , ( "problems produce answers with their hint", problemHint )
    , ( "quotes the condition on an ensures answer", quotedEnsures )
    , ( "a function that makes the type itself is not excused", makesTheType )
    , ( "a function that passes on what another made is excused", passesOnTheType )
    ]


{-| The verdict on `f/rule`, which nobody could decide, when this is what `f` returns.
-}
verdictWhen : Core.Expr -> Maybe Model.Verdict
verdictWhen body =
    let
        owner =
            moduleWith "M" [ { name = global "M" "f", quantified = [], body = body }, obligation ]

        obligation =
            booleanDefinition "M" "f/rule" 2

        base =
            emptyPrepared (modulesOf [ owner ])

        prepared =
            { base | obligations = Dict.singleton (typeName obligation.name) ( someType, False ) }
    in
    [ answer owner obligation Model.Unknown Nothing "tested" ]
        |> TypeRules.finish (\_ -> False) (modulesOf [ owner ]) prepared
        |> findAnswer obligation.name
        |> Maybe.map .verdict


constructorOf : GlobalName -> Core.Expr
constructorOf owner =
    Core.Expr someType 0 (Core.Constructor { owner = owner, name = "Made", index = 0, arity = 0 } [])


makesTheType : Bool
makesTheType =
    verdictWhen (constructorOf (global "M" "T")) == Just Model.Unknown


passesOnTheType : Bool
passesOnTheType =
    verdictWhen (constructorOf (global "M" "Other")) == Just Model.Proved


moduleId : String -> ModuleId
moduleId name =
    { package = "app", name = [ name ] }


global : String -> String -> GlobalName
global moduleName name =
    { home = moduleId moduleName, name = name }


coreName : List String -> String -> GlobalName
coreName moduleName name =
    { home = { package = "elm/core@1.0.5", name = moduleName }, name = name }


boolType : Checked.Type
boolType =
    Checked.Named (coreName [ "Basics" ] "Bool") []


someType : Checked.Type
someType =
    Checked.Named (global "M" "T") []


emptyModule : String -> Module
emptyModule name =
    { home = moduleId name
    , annotations = Dict.empty
    , signatures = Dict.empty
    , ruleTexts = Dict.empty
    , conditions = []
    , invariants = []
    , types = []
    , aliases = []
    , hidden = []
    , definitions = []
    , exports = Set.empty
    , externals = Dict.empty
    , sites = []
    , derived = Dict.empty
    }


moduleWith : String -> List Definition -> Module
moduleWith name definitions =
    let
        owner =
            emptyModule name
    in
    { owner | definitions = [ ( False, definitions ) ] }


booleanDefinition : String -> String -> Int -> Definition
booleanDefinition moduleName name site =
    { name = global moduleName name
    , quantified = []
    , body = Core.Expr boolType site (Core.Constant (Core.Bool True))
    }


functionDefinition : String -> String -> Int -> Checked.Type -> Definition
functionDefinition moduleName name site result =
    { name = global moduleName name
    , quantified = []
    , body = Core.Expr (Checked.Function someType result) site (Core.Constant (Core.Bool True))
    }


modulesOf : List Module -> Model.Modules
modulesOf owners =
    owners
        |> List.map (\owner -> ( ( owner.home.package, owner.home.name ), owner ))
        |> Dict.fromList


emptyPrepared : Model.Modules -> Rules.Prepared
emptyPrepared modules =
    { modules = modules
    , forced = Set.empty
    , consistency = Dict.empty
    , obligations = Dict.empty
    , rules = []
    , problems = []
    , delegates = Dict.empty
    , crossCalls = Set.empty
    , assumptions = Dict.empty
    }


answer : Module -> Definition -> Model.Verdict -> Maybe String -> String -> Model.Answer
answer owner definition verdict example reason =
    Wording.answer owner definition verdict example reason


findAnswer : GlobalName -> List Model.Answer -> Maybe Model.Answer
findAnswer wanted answers =
    answers
        |> List.filter (\result -> typeName result.property == typeName wanted)
        |> List.head


owns : String -> Model.Answer -> Bool
owns name result =
    result.property.name == name


inputsEmpty : Bool
inputsEmpty =
    Dict.isEmpty (TypeRules.inputs [])


inputsGroups : Bool
inputsGroups =
    let
        target =
            someType

        first =
            booleanDefinition "M" "r1" 3

        second =
            booleanDefinition "M" "r2" 7

        rules =
            [ { definition = first, target = target, text = "", label = "r1" }
            , { definition = second, target = target, text = "", label = "r2" }
            ]

        found =
            Dict.get (Model.typeKey target) (TypeRules.inputs rules)
                |> Maybe.withDefault []
    in
    case found of
        [ one, two ] ->
            one
                == Core.Expr boolType 3 (Core.Global first.name [])
                && two
                == Core.Expr boolType 7 (Core.Global second.name [])

        _ ->
            False


consistencyProved : Bool
consistencyProved =
    let
        owner =
            moduleWith "M" []

        consistencyKey =
            "$inhabited/T"

        consistencyDef =
            booleanDefinition "M" consistencyKey 1

        obligationKey =
            "f/rule"

        obligationDef =
            booleanDefinition "M" obligationKey 2

        consistencyAnswer =
            answer owner consistencyDef Model.Proved Nothing "ok"

        obligationAnswer =
            answer owner obligationDef Model.Proved Nothing "holds"

        prepared =
            let
                base =
                    emptyPrepared (modulesOf [ owner ])
            in
            { base
                | consistency = Dict.singleton (typeName consistencyDef.name) someType
                , obligations = Dict.singleton (typeName obligationDef.name) ( someType, False )
            }

        results =
            TypeRules.finish (\_ -> False)
                (modulesOf [ owner ])
                prepared
                [ consistencyAnswer, obligationAnswer ]
    in
    case findAnswer obligationDef.name results of
        Just result ->
            result.verdict
                == Model.Unknown
                && String.contains "the type has no values: its rules are contradictory" result.found
                && result.hint
                == "Make the rules jointly satisfiable before relying on them."

        Nothing ->
            False


consistencyRefutedCompiled : Bool
consistencyRefutedCompiled =
    let
        owner =
            moduleWith "M" []

        consistencyDef =
            booleanDefinition "M" "$inhabited/T" 1

        obligationDef =
            booleanDefinition "M" "f/rule" 2

        consistencyAnswer =
            answer owner consistencyDef Model.Refuted Nothing "returned False in compiled code"

        obligationAnswer =
            answer owner obligationDef Model.Proved Nothing "holds"

        prepared =
            let
                base =
                    emptyPrepared (modulesOf [ owner ])
            in
            { base
                | consistency = Dict.singleton (typeName consistencyDef.name) someType
                , obligations = Dict.singleton (typeName obligationDef.name) ( someType, False )
            }

        results =
            TypeRules.finish (\_ -> False)
                (modulesOf [ owner ])
                prepared
                [ consistencyAnswer, obligationAnswer ]
    in
    case findAnswer obligationDef.name results of
        Just result ->
            result.verdict == Model.Proved && result.code == "Q001"

        Nothing ->
            False


consistencyRefutedOther : Bool
consistencyRefutedOther =
    let
        owner =
            moduleWith "M" []

        consistencyDef =
            booleanDefinition "M" "$inhabited/T" 1

        obligationDef =
            booleanDefinition "M" "f/rule" 2

        consistencyAnswer =
            answer owner consistencyDef Model.Refuted Nothing "some other failure"

        obligationAnswer =
            answer owner obligationDef Model.Proved Nothing "holds"

        prepared =
            let
                base =
                    emptyPrepared (modulesOf [ owner ])
            in
            { base
                | consistency = Dict.singleton (typeName consistencyDef.name) someType
                , obligations = Dict.singleton (typeName obligationDef.name) ( someType, False )
            }

        results =
            TypeRules.finish (\_ -> False)
                (modulesOf [ owner ])
                prepared
                [ consistencyAnswer, obligationAnswer ]
    in
    case findAnswer obligationDef.name results of
        Just result ->
            result.verdict
                == Model.Unknown
                && String.contains "rule consistency is unknown: refuted: some other failure" result.found

        Nothing ->
            False


boundedObligation : Bool
boundedObligation =
    let
        owner =
            moduleWith "M" []

        obligationDef =
            booleanDefinition "M" "f/rule" 2

        obligationAnswer =
            answer owner obligationDef Model.Proved Nothing "holds"

        prepared =
            let
                base =
                    emptyPrepared (modulesOf [ owner ])
            in
            { base
                | obligations = Dict.singleton (typeName obligationDef.name) ( someType, True )
            }

        results =
            TypeRules.finish (\_ -> False) (modulesOf [ owner ]) prepared [ obligationAnswer ]
    in
    case findAnswer obligationDef.name results of
        Just result ->
            result.verdict
                == Model.Unknown
                && String.contains
                    "contract coverage contains bounded lists, recursion or function-valued escapes"
                    result.found
                && result.hint
                == "Use a closed nonrecursive data result, or check a bounded step property."

        Nothing ->
            False


contradictoryArgument : Bool
contradictoryArgument =
    let
        functionDef =
            functionDefinition "M" "f" 1 boolType

        owner =
            moduleWith "M" [ functionDef ]

        consistencyDef =
            booleanDefinition "M" "$inhabited/T" 1

        consistencyAnswer =
            answer owner consistencyDef Model.Proved Nothing "ok"

        functionAnswer =
            answer owner functionDef Model.Proved Nothing "holds"

        prepared =
            let
                base =
                    emptyPrepared (modulesOf [ owner ])
            in
            { base
                | consistency = Dict.singleton (typeName consistencyDef.name) someType
            }

        results =
            TypeRules.finish (\_ -> False)
                (modulesOf [ owner ])
                prepared
                [ consistencyAnswer, functionAnswer ]
    in
    case findAnswer functionDef.name results of
        Just result ->
            result.verdict
                == Model.Unknown
                && String.contains "an argument type has no values (its rules are contradictory)" result.found
                && result.reason
                == Nothing

        Nothing ->
            False


uncertainArgument : Bool
uncertainArgument =
    let
        functionDef =
            functionDefinition "M" "f" 1 boolType

        owner =
            moduleWith "M" [ functionDef ]

        consistencyDef =
            booleanDefinition "M" "$inhabited/T" 1

        consistencyAnswer =
            answer owner consistencyDef Model.Unknown Nothing "unsure"

        functionAnswer =
            answer owner functionDef Model.Proved Nothing "holds"

        prepared =
            let
                base =
                    emptyPrepared (modulesOf [ owner ])
            in
            { base
                | consistency = Dict.singleton (typeName consistencyDef.name) someType
            }

        results =
            TypeRules.finish (\_ -> False)
                (modulesOf [ owner ])
                prepared
                [ consistencyAnswer, functionAnswer ]
    in
    case findAnswer functionDef.name results of
        Just result ->
            result.verdict
                == Model.Unknown
                && String.contains "argument type rule consistency has no safe compiled witness" result.found

        Nothing ->
            False


contradictoryRules : Bool
contradictoryRules =
    let
        firstDef =
            booleanDefinition "M" "r1" 1

        secondDef =
            booleanDefinition "M" "r2" 2

        owner =
            moduleWith "M" []

        consistencyDef =
            booleanDefinition "M" "$inhabited/T" 3

        consistencyAnswer =
            answer owner consistencyDef Model.Proved Nothing "ok"

        prepared =
            let
                base =
                    emptyPrepared (modulesOf [ owner ])
            in
            { base
                | consistency = Dict.singleton (typeName consistencyDef.name) someType
                , rules =
                    [ { definition = firstDef, target = someType, text = "", label = "r1" }
                    , { definition = secondDef, target = someType, text = "", label = "r2" }
                    ]
            }

        results =
            TypeRules.finish (\_ -> False) (modulesOf [ owner ]) prepared [ consistencyAnswer ]

        found =
            results |> List.filter (\result -> result.property.name == "r1") |> List.head
    in
    case found of
        Just result ->
            String.contains "contradictory rules: r1, r2 cannot all hold for one value" result.found
                && result.hint
                == "Make the rules jointly satisfiable before relying on them."

        Nothing ->
            False


problemHint : Bool
problemHint =
    let
        problemDef =
            booleanDefinition "M" "f/rule" 4

        owner =
            moduleWith "M" []

        prepared =
            let
                base =
                    emptyPrepared (modulesOf [ owner ])
            in
            { base
                | problems =
                    [ { definition = problemDef, reason = "bad rule", hint = "Fix the rule." } ]
            }

        results =
            TypeRules.finish (\_ -> False) (modulesOf [ owner ]) prepared []

        found =
            results |> List.filter (\result -> owns "f/rule" result) |> List.head
    in
    case found of
        Just result ->
            result.hint == "Fix the rule." && String.contains "bad rule" result.found

        Nothing ->
            False


quotedEnsures : Bool
quotedEnsures =
    let
        functionName =
            global "M" "f"

        propertyName =
            global "M" "f/ensures1"

        condition =
            { function = functionName
            , kind = Ensures
            , isFromName = False
            , number = 1
            , predicate = Core.Expr boolType 5 (Core.Constant (Core.Bool True))
            , text = "x > 0"
            , range = Range 0 3 1 8 3 6
            }

        owner =
            let
                base =
                    emptyModule "M"
            in
            { base | conditions = [ condition ] }

        propertyDef =
            { name = propertyName, quantified = [], body = Core.Expr boolType 6 (Core.Constant (Core.Bool True)) }

        result =
            Wording.answer owner propertyDef Model.Proved Nothing "ok"

        prepared =
            emptyPrepared (modulesOf [ owner ])

        results =
            TypeRules.finish (\_ -> False) (modulesOf [ owner ]) prepared [ result ]
    in
    case findAnswer propertyName results of
        Just found ->
            String.contains "; condition: `x > 0`" found.found
                && found.place.range
                == Range 0 3 1 8 3 6

        Nothing ->
            False
