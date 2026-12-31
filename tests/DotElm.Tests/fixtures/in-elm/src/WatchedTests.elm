module WatchedTests exposing (all)

import Checked exposing (GlobalName, ModuleId, Type(..))
import Core
    exposing
        ( Constant(..)
        , Definition
        , Expr(..)
        , Form(..)
        , Module
        , Parameter
        , Step(..)
        )
import Dict
import Set
import Syntax exposing (ConditionKind(..), Range(..))
import Watched


all : List ( String, Bool )
all =
    [ ( "requires and ensures become faults around a worker call", conditionsWrapped )
    , ( "a self call goes to the worker and marks its group recursive", recursionRewritten )
    , ( "an invariant is added and checked on parameters, results and record fields", invariantsChecked )
    , ( "a module without conditions keeps its definitions and gets the fault externals", plainKept )
    ]


sampleRange : Range
sampleRange =
    Range 0 1 1 0 1 1


moduleIdOf : String -> ModuleId
moduleIdOf name =
    { package = "app", name = [ name ] }


globalOf : String -> String -> GlobalName
globalOf moduleName ownName =
    { home = moduleIdOf moduleName, name = ownName }


intType : Type
intType =
    Named { home = { package = "elm/core@1.0.5", name = [ "Basics" ] }, name = "Int" } []


boolType : Type
boolType =
    Named { home = { package = "elm/core@1.0.5", name = [ "Basics" ] }, name = "Bool" } []


emptyModule : String -> Module
emptyModule name =
    { home = moduleIdOf name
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
    , sites = [ sampleRange ]
    , derived = Dict.empty
    }


sampleParameter : String -> Int -> Type -> Parameter
sampleParameter name local kind =
    { local = local, name = name, kind = kind }


functionOf : String -> String -> Definition
functionOf moduleName ownName =
    let
        parameter =
            sampleParameter "argument" 1 intType
    in
    { name = globalOf moduleName ownName
    , quantified = []
    , body =
        Expr (Function intType intType)
            0
            (Lambda [ parameter ] (Expr intType 0 (Local 1 [])))
    }


conditionFor : GlobalName -> ConditionKind -> Int -> String -> Core.Condition
conditionFor functionName kind number text =
    let
        parameter =
            sampleParameter "conditionArgument" (100 + number) intType
    in
    { function = functionName
    , kind = kind
    , number = number
    , isFromName = False
    , predicate =
        Expr (Function intType boolType)
            0
            (Lambda [ parameter ] (Expr boolType 0 (Constant (Bool True))))
    , text = text
    , range = sampleRange
    }


definitionsOf : Module -> List Definition
definitionsOf owner =
    owner.definitions |> List.concatMap Tuple.second


definitionNamed : String -> Module -> List Definition
definitionNamed ownName owner =
    definitionsOf owner |> List.filter (\definition -> definition.name.name == ownName)


hasText : String -> Expr -> Bool
hasText wanted (Expr _ _ form) =
    case form of
        Constant (Core.Text found) ->
            found == wanted

        _ ->
            Core.children form |> List.any (hasText wanted)


hasExternal : String -> Expr -> Bool
hasExternal wanted (Expr _ _ form) =
    case form of
        External view _ ->
            view == wanted

        _ ->
            Core.children form |> List.any (hasExternal wanted)


hasPartLabel : String -> Expr -> Bool
hasPartLabel wanted (Expr _ _ form) =
    case form of
        Part _ (Label label) ->
            label == wanted

        _ ->
            Core.children form |> List.any (hasPartLabel wanted)


hasGlobalNamed : String -> Expr -> Bool
hasGlobalNamed wanted (Expr _ _ form) =
    case form of
        Global fromName _ ->
            fromName.name == wanted

        _ ->
            Core.children form |> List.any (hasGlobalNamed wanted)


wrapperBody : Definition -> Maybe Expr
wrapperBody definition =
    case definition.body of
        Expr _ _ (Lambda _ body) ->
            Just body

        _ ->
            Nothing


groupFlagFor : String -> Module -> List Bool
groupFlagFor ownName owner =
    owner.definitions
        |> List.filter (\( _, members ) -> List.any (\definition -> definition.name.name == ownName) members)
        |> List.map Tuple.first


withDefinition : String -> Module -> (Definition -> Bool) -> Bool
withDefinition ownName owner check =
    case List.head (definitionNamed ownName owner) of
        Just definition ->
            check definition

        Nothing ->
            False


conditionsWrapped : Bool
conditionsWrapped =
    let
        moduleName =
            "M"

        functionName =
            globalOf moduleName "f"

        owner =
            emptyModule moduleName

        withConditions =
            { owner
                | definitions = [ ( False, [ functionOf moduleName "f" ] ) ]
                , conditions =
                    [ conditionFor functionName Requires 1 "argument >= 0"
                    , conditionFor functionName Ensures 1 "result >= 0"
                    ]
            }

        paths =
            Dict.fromList [ ( ( "app", [ moduleName ] ), "src/M.elm" ) ]

        ran =
            Watched.run paths [ withConditions ] |> List.head |> Maybe.withDefault withConditions
    in
    withDefinition "f$watched" ran (\_ -> True)
        && groupFlagFor "f$watched" ran
        == [ False ]
        && withDefinition "f"
            ran
            (\wrapper ->
                case wrapperBody wrapper of
                    Just body ->
                        hasText "requires" body
                            && hasText "ensures" body
                            && hasExternal "Elm.Kernel.Watched.fail" body
                            && hasExternal "Elm.Kernel.Watched.failWith" body
                            && hasText "src/M.elm M.f" body

                    Nothing ->
                        False
            )


recursionRewritten : Bool
recursionRewritten =
    let
        moduleName =
            "M"

        functionName =
            globalOf moduleName "f"

        parameter =
            sampleParameter "argument" 1 intType

        selfCall =
            Expr intType
                0
                (Apply
                    (Expr (Function intType intType) 0 (Global functionName []))
                    [ Expr intType 0 (Local 1 []) ]
                )

        owner =
            emptyModule moduleName

        recursiveDefinition =
            { name = functionName
            , quantified = []
            , body = Expr (Function intType intType) 0 (Lambda [ parameter ] selfCall)
            }

        withRecursion =
            { owner
                | definitions = [ ( True, [ recursiveDefinition ] ) ]
                , conditions = [ conditionFor functionName Requires 1 "argument >= 0" ]
            }

        ran =
            Watched.run Dict.empty [ withRecursion ] |> List.head |> Maybe.withDefault withRecursion
    in
    withDefinition "f$watched"
        ran
        (\worker ->
            hasGlobalNamed "f$watched" worker.body
                && not (hasGlobalNamed "f" worker.body)
        )
        && groupFlagFor "f$watched" ran
        == [ True ]
        && withDefinition "f"
            ran
            (\wrapper ->
                case wrapperBody wrapper of
                    Just body ->
                        hasExternal "Elm.Kernel.Watched.fail" body

                    Nothing ->
                        False
            )


invariantsChecked : Bool
invariantsChecked =
    let
        moduleName =
            "M"

        stateName =
            "State"

        stateType =
            Named (globalOf moduleName stateName) []

        invariantParameter =
            sampleParameter "state" 7 stateType

        invariantDefinition =
            { name = globalOf moduleName "$invariant/State.invariant1"
            , quantified = []
            , body =
                Expr (Function stateType boolType)
                    0
                    (Lambda [ invariantParameter ] (Expr boolType 0 (Constant (Bool True))))
            }

        invariant =
            { definition = invariantDefinition
            , target = stateType
            , text = "invariant (State value) -> value >= 0"
            }

        identityParameter =
            sampleParameter "state" 1 stateType

        gDefinition =
            { name = globalOf moduleName "g"
            , quantified = []
            , body =
                Expr (Function stateType stateType)
                    0
                    (Lambda [ identityParameter ] (Expr stateType 0 (Local 1 [])))
            }

        recordType =
            Checked.Record (Dict.fromList [ ( "box", stateType ) ]) Nothing

        recordParameter =
            sampleParameter "record" 1 recordType

        hDefinition =
            { name = globalOf moduleName "h"
            , quantified = []
            , body =
                Expr (Function recordType intType)
                    0
                    (Lambda [ recordParameter ] (Expr intType 0 (Constant (Number "0"))))
            }

        owner =
            emptyModule moduleName

        withInvariant =
            { owner
                | definitions = [ ( False, [ gDefinition, hDefinition ] ) ]
                , invariants = [ invariant ]
            }

        paths =
            Dict.fromList [ ( ( "app", [ moduleName ] ), "src/M.elm" ) ]

        ran =
            Watched.run paths [ withInvariant ] |> List.head |> Maybe.withDefault withInvariant
    in
    List.length (definitionNamed "$invariant/State.invariant1" ran)
        == 1
        && withDefinition "g"
            ran
            (\gFound ->
                case wrapperBody gFound of
                    Just body ->
                        hasText "invariant" body
                            && hasText "src/M.elm M.g" body
                            && hasText "invariant (State value) -> value >= 0" body

                    Nothing ->
                        False
            )
        && withDefinition "h"
            ran
            (\hFound ->
                case wrapperBody hFound of
                    Just body ->
                        hasPartLabel "box" body && hasText "invariant" body

                    Nothing ->
                        False
            )


plainKept : Bool
plainKept =
    let
        moduleName =
            "M"

        original =
            functionOf moduleName "f"

        owner =
            emptyModule moduleName

        withFunction =
            { owner | definitions = [ ( False, [ original ] ) ] }

        ran =
            Watched.run Dict.empty [ withFunction ] |> List.head |> Maybe.withDefault withFunction
    in
    withDefinition "f" ran (\kept -> kept.body == original.body)
        && List.isEmpty (definitionNamed "f$watched" ran)
        && Dict.member "Elm.Kernel.Watched.fail" ran.externals
        && Dict.member "Elm.Kernel.Watched.failWith" ran.externals
