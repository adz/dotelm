module Proof.RulesTests exposing (all)

import Checked exposing (GlobalName, ModuleId, Type(..), typeName)
import Core
    exposing
        ( Constant(..)
        , Definition
        , Expr(..)
        , Form(..)
        , Invariant
        , Module
        , Parameter
        )
import Dict
import Proof.Model as Model
import Proof.Rules as Rules
import Set
import Syntax exposing (Range(..))


all : List ( String, Bool )
all =
    [ ( "rules.hasRules requires an invariant", not (Rules.hasRules modulesEmpty) )
    , ( "rules.hasRules sees an invariant"
      , Rules.hasRules (modulesWith [ moduleWithInvariants "M" [ invariantFor "M" "rule" intType ] [] [] ])
      )
    , ( "rules.prepare labels shared short names by module"
      , labelsOf
            (Rules.prepare (\_ -> False)
                (modulesWith
                    [ moduleWithInvariants "A" [ invariantFor "A" "same" intType ] [] []
                    , moduleWithInvariants "B" [ invariantFor "B" "same" intType ] [] []
                    ]
                )
            )
            == [ "A.same", "B.same" ]
      )
    , ( "rules.prepare labels shared qualified names by package"
      , labelsOf
            (Rules.prepare (\_ -> False)
                (modulesWith
                    [ moduleWithPackage "p1" "A" [ invariantForPackage "p1" "A" "same" intType ] []
                    , moduleWithPackage "p2" "A" [ invariantForPackage "p2" "A" "same" intType ] []
                    ]
                )
            )
            == [ "p1::A.same", "p2::A.same" ]
      )
    , ( "rules.prepare leaves a unique short name alone"
      , labelsOf
            (Rules.prepare (\_ -> False)
                (modulesWith [ moduleWithInvariants "M" [ invariantFor "M" "unique" intType ] [] [] ])
            )
            == [ "unique" ]
      )
    , ( "rules.prepare emits an inhabitation check"
      , let
            prepared =
                Rules.prepare (\_ -> False)
                    (modulesWith [ moduleWithInvariants "M" [ invariantFor "M" "unique" intType ] [] [] ])

            inhabited =
                nameIn (homeOf "M") "$inhabited/unique"
        in
        Dict.size prepared.consistency
            == 1
            && ((Dict.get (typeName inhabited) prepared.consistency
                    |> Maybe.map typeKeyOfType
                )
                    == Just (typeKeyOfType intType)
               )
            && Set.member (typeName inhabited) prepared.forced
      )
    , ( "rules.prepare makes an obligation for an exposed result"
      , let
            prepared =
                Rules.prepare (\_ -> False)
                    (modulesWith
                        [ moduleWithInvariants "M"
                            [ invariantFor "M" "rule" intType ]
                            [ intToIntDefinition (homeOf "M") "keeps" ]
                            [ "keeps" ]
                        ]
                    )

            obligation =
                nameIn (homeOf "M") "keeps/rule"
        in
        List.member "keeps/rule" (definitionNames prepared.modules)
            && Dict.member (typeName obligation) prepared.obligations
            && ((Dict.get (typeName obligation) prepared.obligations
                    |> Maybe.map Tuple.second
                )
                    == Just False
               )
            && Set.member (typeName obligation) prepared.forced
      )
    , ( "rules.prepare ignores a private result"
      , let
            prepared =
                Rules.prepare (\_ -> False)
                    (modulesWith
                        [ moduleWithInvariants "M"
                            [ invariantFor "M" "rule" intType ]
                            [ intToIntDefinition (homeOf "M") "hidden" ]
                            []
                        ]
                    )
        in
        not (List.member "hidden/rule" (definitionNames prepared.modules))
            && Dict.isEmpty prepared.obligations
      )
    , ( "rules.prepare assumes nothing for a law about any number"
      , let
            prepared =
                Rules.prepare (\home -> home.name == [ "Checks" ])
                    (modulesWith [ lawModule "app" "Checks" ])
        in
        Dict.isEmpty prepared.assumptions && definitionNames prepared.modules == [ "law" ]
      )
    , ( "rules.prepare assumes for a law in checks what the type of its value says"
      , let
            prepared =
                Rules.prepare (\home -> home.name == [ "Checks" ])
                    (modulesWith
                        [ lawModule "app" "Checks"
                        , moduleWithInvariants "M" [ invariantFor "M" "rule" intType ] [] []
                        ]
                    )

            eligible =
                nameIn (homeOf "Checks") "$eligible/law"

            law =
                nameIn (homeOf "Checks") "law"
        in
        -- Asked for by the law itself, and it leads to the condition.
        (Dict.get (typeName law) prepared.assumptions |> Maybe.map (\(Expr _ _ form) -> form))
            == Just (Global eligible [])
            && List.member "$eligible/law" (definitionNames prepared.modules)
            && not (Set.member "$eligible/law" (exportsOf "Checks" prepared.modules))
      )
    , ( "rules.prepare leaves a law alone outside checks"
      , let
            prepared =
                Rules.prepare (\_ -> False)
                    (modulesWith [ lawModule "app" "Source" ])
        in
        Dict.isEmpty prepared.assumptions
            && definitionNames prepared.modules
            == [ "law" ]
      )
    , ( "rules.prepareWith forces a law outside checks"
      , let
            lawName =
                nameIn (homeOf "Source") "law"

            prepared =
                Rules.prepareWith (\_ -> False)
                    (Set.singleton (typeName lawName))
                    Dict.empty
                    (modulesWith
                        [ lawModule "app" "Source"
                        , moduleWithInvariants "M" [ invariantFor "M" "rule" intType ] [] []
                        ]
                    )
        in
        Dict.member (typeName lawName) prepared.assumptions
      )
    , ( "rules.prepareWith uses preconditions on a law"
      , let
            lawName =
                nameIn (homeOf "Checks") "law"

            conditionName =
                nameIn (homeOf "Checks") "condition"

            condition =
                Expr boolType 0 (Global conditionName [])

            prepared =
                Rules.prepareWith (\home -> home.name == [ "Checks" ])
                    Set.empty
                    (Dict.singleton (typeName lawName) condition)
                    (modulesWith [ lawModule "app" "Checks" ])

            assumption =
                Dict.get ( "app", [ "Checks" ] ) prepared.modules
                    |> Maybe.andThen (\owner -> findDefinition "$eligible/law" owner)
        in
        (assumption
            |> Maybe.map (.body >> mentionsGlobal conditionName)
        )
            == Just True
      )
    , ( "rules.prepare tracks a cross-call delegate"
      , let
            target =
                Checked.Named (nameIn (homeOf "Types") "T") []

            callerName =
                nameIn (homeOf "A") "f"

            calleeName =
                nameIn (homeOf "B") "callee"

            callerDefinition =
                { name = callerName
                , quantified = []
                , body = Expr target 0 (Global calleeName [])
                }

            calleeDefinition =
                { name = calleeName
                , quantified = []
                , body = Expr target 0 (Constant (Bool True))
                }

            moduleA =
                moduleWithInvariants "A"
                    [ invariantOfCustom (nameIn (homeOf "A") "ruleT") target ]
                    [ callerDefinition ]
                    [ "f" ]

            moduleB =
                moduleOf "app" "B" [] [ ( False, [ calleeDefinition ] ) ] [ "callee" ]

            prepared =
                Rules.prepare (\_ -> False) (modulesWith [ moduleA, moduleB ])

            obligation =
                nameIn (homeOf "A") "f/ruleT"
        in
        Set.member (typeName obligation) prepared.crossCalls
            && (Dict.get (typeName obligation) prepared.delegates
                    == Just (Set.singleton (typeName calleeName))
               )
      )
    , ( "rules.prepare marks a list result obligation bounded"
      , let
            listType =
                Checked.Named
                    { home = { package = "elm/core@1.0.5", name = [ "List" ] }, name = "List" }
                    [ intType ]

            functionName =
                nameIn (homeOf "M") "lists"

            functionDefinition =
                { name = functionName
                , quantified = []
                , body =
                    lambda 0
                        [ parameterOf 1 "value" intType ]
                        (Expr listType 0 (Constant (Bool True)))
                }

            prepared =
                Rules.prepare (\_ -> False)
                    (modulesWith
                        [ moduleOf "app"
                            "M"
                            [ invariantOfCustom (nameIn (homeOf "M") "listRule") listType ]
                            [ ( False, [ functionDefinition ] ) ]
                            [ "lists" ]
                        ]
                    )

            obligation =
                nameIn (homeOf "M") "lists/listRule"
        in
        (Dict.get (typeName obligation) prepared.obligations
            |> Maybe.map Tuple.second
        )
            == Just True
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


parameterOf : Int -> String -> Checked.Type -> Parameter
parameterOf local valueName kind =
    { local = local, name = valueName, kind = kind }


lambda : Int -> List Parameter -> Expr -> Expr
lambda site parameters body =
    Expr (Checked.arrows (List.map .kind parameters) (typeOf body)) site (Lambda parameters body)


constantBool : Int -> Expr
constantBool site =
    Expr boolType site (Constant (Bool True))


definitionOf : GlobalName -> Expr -> Definition
definitionOf name body =
    { name = name, quantified = [], body = body }


invariantFor : String -> String -> Checked.Type -> Invariant
invariantFor moduleName label target =
    invariantOfCustom (nameIn (homeOf moduleName) label) target


invariantForPackage : String -> String -> String -> Checked.Type -> Invariant
invariantForPackage package moduleName label target =
    invariantOfCustom
        (nameIn { package = package, name = [ moduleName ] } label)
        target


invariantOfCustom : GlobalName -> Checked.Type -> Invariant
invariantOfCustom name target =
    let
        parameter =
            parameterOf 0 "value" target
    in
    { definition = definitionOf name (lambda 0 [ parameter ] (constantBool 0))
    , target = target
    , text = ""
    }


moduleOf :
    String
    -> String
    -> List Invariant
    -> List ( Bool, List Definition )
    -> List String
    -> Module
moduleOf package moduleName invariants definitions exports =
    { home = { package = package, name = [ moduleName ] }
    , annotations = Dict.empty
    , signatures = Dict.empty
    , ruleTexts = Dict.empty
    , conditions = []
    , invariants = invariants
    , types = []
    , aliases = []
    , hidden = []
    , definitions = definitions
    , exports = Set.fromList exports
    , externals = Dict.empty
    , sites = [ Range 0 0 0 0 0 0 ]
    , derived = Dict.empty
    }


moduleWithInvariants : String -> List Invariant -> List Definition -> List String -> Module
moduleWithInvariants moduleName invariants definitions exports =
    { home = homeOf moduleName
    , annotations = Dict.empty
    , signatures = Dict.empty
    , ruleTexts = Dict.empty
    , conditions = []
    , invariants = invariants
    , types = []
    , aliases = []
    , hidden = []
    , definitions = [ ( False, definitions ) ]
    , exports = Set.fromList exports
    , externals = Dict.empty
    , sites = [ Range 0 0 0 0 0 0 ]
    , derived = Dict.empty
    }


moduleWithPackage : String -> String -> List Invariant -> List Definition -> Module
moduleWithPackage package moduleName invariants definitions =
    { home = { package = package, name = [ moduleName ] }
    , annotations = Dict.empty
    , signatures = Dict.empty
    , ruleTexts = Dict.empty
    , conditions = []
    , invariants = invariants
    , types = []
    , aliases = []
    , hidden = []
    , definitions = [ ( False, definitions ) ]
    , exports = Set.empty
    , externals = Dict.empty
    , sites = [ Range 0 0 0 0 0 0 ]
    , derived = Dict.empty
    }


lawModule : String -> String -> Module
lawModule package moduleName =
    let
        lawName =
            nameIn { package = package, name = [ moduleName ] } "law"

        definition =
            definitionOf lawName
                (lambda 0 [ parameterOf 0 "value" intType ] (constantBool 0))
    in
    moduleOf package moduleName [] [ ( False, [ definition ] ) ] [ "law" ]


intToIntDefinition : ModuleId -> String -> Definition
intToIntDefinition home valueName =
    let
        parameter =
            parameterOf 0 "value" intType
    in
    definitionOf (nameIn home valueName)
        (lambda 0 [ parameter ] (Expr intType 0 (Local parameter.local [])))


modulesEmpty : Model.Modules
modulesEmpty =
    modulesWith []


modulesWith : List Module -> Model.Modules
modulesWith listed =
    listed
        |> List.map (\owner -> ( ( owner.home.package, owner.home.name ), owner ))
        |> Dict.fromList


labelsOf : Rules.Prepared -> List String
labelsOf prepared =
    List.map .label prepared.rules


typeKeyOfType : Checked.Type -> String
typeKeyOfType =
    Model.typeKey


definitionNames : Model.Modules -> List String
definitionNames modules =
    modules
        |> Dict.values
        |> List.concatMap (.definitions >> List.concatMap Tuple.second)
        |> List.map (.name >> .name)


exportsOf : String -> Model.Modules -> Set.Set String
exportsOf moduleName modules =
    modules
        |> Dict.get ( "app", [ moduleName ] )
        |> Maybe.map .exports
        |> Maybe.withDefault Set.empty


findDefinition : String -> Module -> Maybe Definition
findDefinition valueName owner =
    owner.definitions
        |> List.concatMap Tuple.second
        |> List.filter (\definition -> definition.name.name == valueName)
        |> List.head


mentionsGlobal : GlobalName -> Expr -> Bool
mentionsGlobal wanted (Expr _ _ form) =
    case form of
        Global name _ ->
            name == wanted

        _ ->
            Core.children form |> List.any (mentionsGlobal wanted)
