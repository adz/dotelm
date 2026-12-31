module Proof.OpenedTests exposing (all)

{-| Checks of the opened-call prover on small core trees, with replies of a pretend solver.
-}

import Checked exposing (Constraint(..), GlobalName, Type(..), TypeName, VariableInfo, arrows, typeName)
import Core exposing (Condition, Constant(..), Definition, Expr(..), Form(..), Module, Parameter)
import Dict exposing (Dict)
import Proof.Asking exposing (Asking(..), Question(..))
import Proof.Model exposing (Modules)
import Proof.Opened exposing (Library, Opened(..), library, prove)
import Set exposing (Set)
import Syntax exposing (ConditionKind(..), Range(..))


moduleId : { package : String, name : List String }
moduleId =
    { package = "app", name = [ "M" ] }


global : String -> GlobalName
global text =
    { home = moduleId, name = text }


coreType : List String -> String -> Type
coreType home name =
    Named { home = { package = "elm/core@1.0.5", name = home }, name = name } []


intType : Type
intType =
    coreType [ "Basics" ] "Int"


boolType : Type
boolType =
    coreType [ "Basics" ] "Bool"


floatType : Type
floatType =
    coreType [ "Basics" ] "Float"


listType : Type
listType =
    Named { home = { package = "elm/core@1.0.5", name = [ "List" ] }, name = "List" } [ intType ]


variable : Int -> VariableInfo
variable number =
    { id = number, constraint = Unconstrained, recordOnly = False }


localParameter : Int -> Type -> Parameter
localParameter number kind =
    { local = number, name = "x", kind = kind }


localExpression : Type -> Expr
localExpression kind =
    Expr kind 0 (Local 0 [])


equalExpression : Type -> Expr -> Expr -> Expr
equalExpression kind left right =
    Expr boolType
        0
        (Apply
            (Expr (Function kind (Function kind boolType))
                0
                (External "Elm.Kernel.Utils.equal" [ kind ])
            )
            [ left, right ]
        )


ruleDefinition : String -> Type -> List Type -> List Parameter -> Expr -> Definition
ruleDefinition name resultType argumentTypes parameters body =
    { name = global name
    , quantified = List.indexedMap (\index _ -> variable index) argumentTypes
    , body = Expr (arrows argumentTypes resultType) 0 (Lambda parameters body)
    }


trueRule : Definition
trueRule =
    ruleDefinition "trueRule"
        boolType
        [ intType ]
        [ localParameter 0 intType ]
        (Expr boolType 0 (Constant (Core.Bool True)))


listRule : Definition
listRule =
    ruleDefinition "listRule"
        boolType
        [ listType ]
        [ localParameter 0 listType ]
        (Expr boolType 0 (Constant (Core.Bool False)))


equalityRule : Definition
equalityRule =
    ruleDefinition "equalityRule"
        boolType
        [ intType ]
        [ localParameter 0 intType ]
        (equalExpression intType (localExpression intType) (localExpression intType))


negativeLiteralRule : Definition
negativeLiteralRule =
    ruleDefinition "negativeLiteralRule"
        boolType
        [ intType ]
        [ localParameter 0 intType ]
        (equalExpression intType
            (localExpression intType)
            (Expr intType 0 (Constant (Core.Number "-5")))
        )


floatEqualityRule : Definition
floatEqualityRule =
    ruleDefinition "floatEqualityRule"
        boolType
        [ floatType ]
        [ localParameter 0 floatType ]
        (equalExpression floatType (localExpression floatType) (localExpression floatType))


addRule : Definition
addRule =
    ruleDefinition "addRule"
        intType
        [ intType ]
        [ localParameter 0 intType ]
        (Expr intType
            0
            (Apply
                (Expr (Function intType (Function intType intType))
                    0
                    (External "Elm.Kernel.Basics.add" [ intType ])
                )
                [ localExpression intType
                , Expr intType 0 (Constant (Core.Number "1"))
                ]
            )
        )


unusedDefinition : Definition
unusedDefinition =
    { name = global "unusedDefinition"
    , quantified = []
    , body = Expr intType 0 (Constant (Core.Number "0"))
    }


recursiveDefinition : Definition
recursiveDefinition =
    { name = global "recursiveDefinition"
    , quantified = [ variable 0 ]
    , body =
        Expr (Function intType intType)
            0
            (Lambda [ localParameter 0 intType ]
                (Expr intType
                    0
                    (Apply
                        (Expr (Function intType intType) 0 (Global (global "recursiveDefinition") [ intType ]))
                        [ localExpression intType ]
                    )
                )
            )
    }


moduleOf : List Definition -> List Condition -> Module
moduleOf definitions conditions =
    { home = moduleId
    , annotations = Dict.empty
    , signatures = Dict.empty
    , ruleTexts = Dict.empty
    , conditions = conditions
    , invariants = []
    , types = []
    , aliases = []
    , hidden = []
    , definitions = [ ( False, definitions ) ]
    , exports = Set.empty
    , externals = Dict.empty
    , sites = []
    , derived = Dict.empty
    }


modulesOf : List Definition -> List Condition -> Modules
modulesOf definitions conditions =
    Dict.singleton ( "app", [ "M" ] ) (moduleOf definitions conditions)


noForeign : { opaque : Set a, listed : Set a }
noForeign =
    { opaque = Set.empty, listed = Set.empty }


libraryOf : List Definition -> Set String -> Library
libraryOf definitions trusted =
    library trusted noForeign Dict.empty (modulesOf definitions []) (List.map .name definitions)


conditionOf : GlobalName -> ConditionKind -> Int -> Expr -> Condition
conditionOf function kind number predicate =
    { function = function
    , kind = kind
    , isFromName = False
    , number = number
    , predicate = predicate
    , text = ""
    , range = Range 0 0 0 0 0 0
    }


runAsking : (Question -> String) -> Asking value -> value
runAsking answer asking =
    case asking of
        Answered value ->
            value

        Waiting questions go ->
            runAsking answer (go (List.map answer questions))


replyAlways : String -> Question -> String
replyAlways text question =
    case question of
        Solve _ _ ->
            text

        Load _ ->
            "unsolved"

        Run _ _ _ _ _ ->
            "unsolved"

        Tests _ ->
            "unsolved"

        Tell _ ->
            ""

        Pause ->
            "unsolved"


replyWhenContains : String -> String -> Question -> String
replyWhenContains needle text question =
    case question of
        Solve _ script ->
            if String.contains needle script then
                text

            else
                "unknown"

        Load _ ->
            "unsolved"

        Run _ _ _ _ _ ->
            "unsolved"

        Tests _ ->
            "unsolved"

        Tell _ ->
            ""

        Pause ->
            "unsolved"


{-| Only a question about smaller lists asks which case the list is.
-}
replyUnknownThenInduction : Question -> String
replyUnknownThenInduction question =
    case question of
        Solve _ script ->
            if String.contains "((_ is " script then
                "sat\nunsat"

            else
                "unknown"

        Load _ ->
            "unsolved"

        Run _ _ _ _ _ ->
            "unsolved"

        Tests _ ->
            "unsolved"

        Tell _ ->
            ""

        Pause ->
            "unsolved"


proveWith : List Definition -> List Definition -> Set String -> (Question -> String) -> Dict TypeName Opened
proveWith definitions rules trusted answer =
    runAsking answer
        (prove 100 2 (libraryOf definitions trusted) (modulesOf definitions []) rules)


outcomeOf : String -> List Definition -> List Definition -> Set String -> (Question -> String) -> Maybe Opened
outcomeOf key definitions rules trusted answer =
    Dict.get (typeName (global key)) (proveWith definitions rules trusted answer)


scriptRuleOutcome : String -> Definition -> String -> Maybe Opened
scriptRuleOutcome needle definition text =
    outcomeOf definition.name.name
        [ definition ]
        [ definition ]
        (Set.fromList [ "Elm.Kernel.Utils.equal", "Elm.Kernel.Basics.add" ])
        (replyWhenContains needle text)


all : List ( String, Bool )
all =
    [ ( "a rule with no calls is proved in place"
      , outcomeOf "trueRule" [ trueRule ] [ trueRule ] Set.empty (replyAlways "unsat")
            == Just (ProvedIn 0 False)
      )
    , ( "a whole number input has its range asserted"
      , scriptRuleOutcome "(assert (and (<= (- 9223372036854775808)" trueRule "unsat"
            == Just (ProvedIn 0 False)
      )
    , ( "every step has a check afterwards"
      , scriptRuleOutcome "(check-sat)\n(check-sat)\n(check-sat)" trueRule "unsat"
            == Just (ProvedIn 0 False)
      )
    , ( "an equality of a value with itself is true"
      , scriptRuleOutcome "(assert false)" equalityRule "unsat"
            == Just (ProvedIn 0 False)
      )
    , ( "a negative literal is written the way the solver reads it"
      , scriptRuleOutcome "(- 5)" negativeLiteralRule "unsat"
            == Just (ProvedIn 0 False)
      )
    , ( "equality of Float is not modelled"
      , outcomeOf "floatEqualityRule"
            [ floatEqualityRule ]
            [ floatEqualityRule ]
            (Set.fromList [ "Elm.Kernel.Utils.equal" ])
            (replyAlways "unsat")
            == Just (Outside "equality of a type that can hold functions or Float")
      )
    , ( "a trusted primitive is worked out"
      , scriptRuleOutcome "(+ " addRule "unsat"
            == Just (ProvedIn 0 False)
      )
    , ( "an untrusted primitive is outside"
      , outcomeOf "addRule" [ addRule ] [ addRule ] Set.empty (replyAlways "unsat")
            == Just (Outside "foreign function Elm.Kernel.Basics.add")
      )
    , ( "a list rule left open is tried by induction"
      , outcomeOf "listRule" [ listRule ] [ listRule ] Set.empty replyUnknownThenInduction
            == Just (ProvedIn 1 True)
      )
    , ( "a reply with no unsat is undecided"
      , outcomeOf "trueRule" [ trueRule ] [ trueRule ] Set.empty (replyAlways "sat\nsat")
            == Just Undecided
      )
    , ( "an unsat after a sat counts the step"
      , outcomeOf "trueRule" [ trueRule ] [ trueRule ] Set.empty (replyAlways "sat\nunsat")
            == Just (ProvedIn 1 False)
      )
    , ( "a timeout is outside"
      , outcomeOf "trueRule" [ trueRule ] [ trueRule ] Set.empty (replyAlways "timeout")
            == Just (Outside "the solver took too long")
      )
    , ( "a failed solver is outside"
      , outcomeOf "trueRule" [ trueRule ] [ trueRule ] Set.empty (replyAlways "failed nope")
            == Just (Outside "the solver could not run")
      )
    , ( "a solver error line is outside"
      , outcomeOf "trueRule" [ trueRule ] [ trueRule ] Set.empty (replyAlways "(error \"bad\")")
            == Just (Outside "(error \"bad\")")
      )
    , ( "library keeps what a rule reaches and drops the rest"
      , let
            kept =
                library Set.empty
                    noForeign
                    Dict.empty
                    (modulesOf [ trueRule, unusedDefinition ] [])
                    [ trueRule.name ]
        in
        Dict.member (typeName trueRule.name) kept.definitions
            && not (Dict.member (typeName unusedDefinition.name) kept.definitions)
      )
    , ( "library marks a function that calls itself"
      , let
            kept =
                libraryOf [ recursiveDefinition ] Set.empty
        in
        Set.member (typeName recursiveDefinition.name) kept.recursive
      )
    , ( "library gathers requires for a function in order"
      , let
            requiresOne =
                Expr boolType 0 (Constant (Core.Bool True))

            requiresTwo =
                Expr boolType 0 (Constant (Core.Bool False))

            function =
                global "withConditions"

            conditions =
                [ conditionOf function Requires 1 requiresOne
                , conditionOf function Requires 2 requiresTwo
                ]

            kept =
                library Set.empty
                    noForeign
                    Dict.empty
                    (modulesOf [ { name = function, quantified = [], body = Expr boolType 0 (Constant (Core.Bool True)) } ] conditions)
                    [ function ]
        in
        (Dict.get (typeName function) kept.requires
            |> Maybe.map List.length
        )
            == Just 2
      )
    , ( "a promise is answered under its ensures name"
      , let
            function =
                global "promised"

            definition =
                ruleDefinition "promised"
                    boolType
                    [ intType ]
                    [ localParameter 0 intType ]
                    (Expr boolType 0 (Constant (Core.Bool True)))

            ensures =
                conditionOf function
                    Ensures
                    1
                    (Expr boolType
                        0
                        (Lambda
                            [ localParameter 0 intType
                            , localParameter 1 boolType
                            ]
                            (Expr boolType 0 (Constant (Core.Bool True)))
                        )
                    )

            libraryHere =
                library Set.empty
                    noForeign
                    Dict.empty
                    (modulesOf [ definition ] [ ensures ])
                    [ function ]

            answers =
                runAsking (replyAlways "unsat")
                    (prove 100 2 libraryHere (modulesOf [ definition ] [ ensures ]) [])

            promisedName =
                { function | name = "promised/ensures1" }
        in
        Dict.get (typeName promisedName) answers
            == Just (ProvedIn 0 False)
      )
    , ( "a promise left open stays in the answers"
      , let
            function =
                global "openPromise"

            definition =
                ruleDefinition "openPromise"
                    boolType
                    [ intType ]
                    [ localParameter 0 intType ]
                    (Expr boolType 0 (Constant (Core.Bool True)))

            ensures =
                conditionOf function
                    Ensures
                    1
                    (Expr boolType
                        0
                        (Lambda
                            [ localParameter 0 intType
                            , localParameter 1 boolType
                            ]
                            (Expr boolType 0 (Constant (Core.Bool True)))
                        )
                    )

            libraryHere =
                library Set.empty
                    noForeign
                    Dict.empty
                    (modulesOf [ definition ] [ ensures ])
                    [ function ]

            answers =
                runAsking (replyAlways "unknown")
                    (prove 100 2 libraryHere (modulesOf [ definition ] [ ensures ]) [])

            promisedName =
                { function | name = "openPromise/ensures1" }
        in
        Dict.get (typeName promisedName) answers
            == Just Undecided
      )
    ]
