module Proof.PromisesTests exposing (all)

import Checked exposing (GlobalName, ModuleId, typeName)
import Core exposing (Constant(..), Definition, Expr(..), Form(..), Module)
import Dict exposing (Dict)
import Proof.Asking as Asking exposing (Asking(..))
import Proof.Contracts as Contracts
import Proof.Model as Model
import Proof.Promises as Promises
import Proof.Reaching exposing (World)
import Proof.Wording as Wording
import Set exposing (Set)
import Syntax exposing (ConditionKind(..), Range(..))


all : List ( String, Bool )
all =
    [ ( "a refuted answer stays refuted", refutedStays )
    , ( "a proved answer becomes Q001", provedBecomesQ001 )
    , ( "the $entry answer is removed", entryRemoved )
    , ( "problem answers carry their hint", problemHint )
    , ( "an unsafe safety check blocks the caller's answer", safetyBlocks )
    , ( "a contradictory consistency check blocks the caller", consistencyBlocks )
    , ( "a refuted consistency check does not block", consistencyRefutedSkips )
    , ( "a refuted caller gets the blocker text appended", refutedGetsSuffix )
    , ( "a lemma that is not proved takes its proof back", withdrawsMissingLemma )
    , ( "a lemma that is proved keeps the proof", keepsProvedLemma )
    , ( "quoteCall appends the condition text and line", quoteCallAppends )
    , ( "quoteCall does nothing without a location", quoteCallAbsent )
    , ( "a problem about $entry is removed", entryProblemRemoved )
    , ( "problem answers come before other answers", errorsFirst )
    ]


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


owner : Module
owner =
    { home = moduleId "M"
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


modulesOf : List Module -> Model.Modules
modulesOf owners =
    owners
        |> List.map (\item -> ( ( item.home.package, item.home.name ), item ))
        |> Dict.fromList


world : World
world =
    { isCheck = \_ -> True
    , pathOf = .name >> String.join "."
    , trusted = Set.empty
    , runnable = Set.empty
    , reviewed = Set.empty
    , foreign = Set.empty
    , outside = Set.empty
    , listed = Set.empty
    , runsAll = False
    , make = \_ _ -> ""
    , explaining = Nothing
    }


emptyPrepared : Model.Modules -> Contracts.Prepared
emptyPrepared modules =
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


definition : String -> Int -> Definition
definition name site =
    { name = global "M" name
    , quantified = []
    , body = Expr boolType site (Constant (Bool True))
    }


answerFor : Definition -> Model.Answer
answerFor item =
    Wording.answer owner item Model.Proved Nothing "basis"


runFinish : Contracts.Prepared -> List Model.Answer -> List Model.Answer
runFinish prepared answers =
    case Promises.finish world (modulesOf [ owner ]) prepared answers of
        Answered result ->
            result

        Waiting _ _ ->
            []


findAnswer : GlobalName -> List Model.Answer -> Maybe Model.Answer
findAnswer wanted answers =
    answers
        |> List.filter (\result -> typeName result.property == typeName wanted)
        |> List.head


refutedStays : Bool
refutedStays =
    let
        prop =
            definition "p" 1

        original =
            Wording.answer owner prop Model.Refuted Nothing "bad"

        result =
            runFinish (emptyPrepared (modulesOf [ owner ])) [ original ]
                |> List.head
    in
    case result of
        Just found ->
            found.verdict
                == Model.Refuted
                && found.code
                == "Q002"
                && found.found
                == "fails: bad"

        Nothing ->
            False


provedBecomesQ001 : Bool
provedBecomesQ001 =
    let
        prop =
            definition "p" 1

        result =
            runFinish (emptyPrepared (modulesOf [ owner ])) [ answerFor prop ]
                |> List.head
    in
    case result of
        Just found ->
            found.verdict
                == Model.Proved
                && found.code
                == "Q001"
                && found.found
                == "proved: basis"
                && found.hint
                == "Keep this property when changing its dependencies."

        Nothing ->
            False


entryRemoved : Bool
entryRemoved =
    let
        prop =
            definition "p/$entry" 1

        normal =
            definition "q" 2

        results =
            runFinish (emptyPrepared (modulesOf [ owner ]))
                [ answerFor prop, answerFor normal ]
    in
    List.length results == 1 && ((results |> List.head |> Maybe.map (.property >> .name)) == Just "q")


problemHint : Bool
problemHint =
    let
        problemDef =
            definition "p" 1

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
            runFinish prepared []

        found =
            findAnswer problemDef.name results
    in
    case found of
        Just item ->
            item.verdict
                == Model.Unknown
                && item.hint
                == "Fix the rule."
                && String.contains "bad rule" item.found

        Nothing ->
            False


safetyBlocks : Bool
safetyBlocks =
    let
        target =
            definition "f" 1

        safetyDef =
            definition "$requiresSafe/f" 2

        callDef =
            definition "call" 3

        prepared =
            let
                base =
                    emptyPrepared (modulesOf [ owner ])
            in
            { base
                | safety = Dict.singleton (typeName safetyDef.name) (typeName target.name)
                , depends = Dict.singleton (typeName callDef.name) (Set.singleton (typeName target.name))
            }

        results =
            runFinish prepared
                [ Wording.answer owner safetyDef Model.Unknown Nothing "oops"
                , answerFor callDef
                ]

        found =
            findAnswer callDef.name results
    in
    case found of
        Just item ->
            item.verdict
                == Model.Unknown
                && String.contains
                    "M.f: requires condition may fault or is not proved safe: unknown: oops"
                    item.found
                && item.hint
                == "Make requires jointly satisfiable and safe for every type-valid argument "
                ++ "before relying on the contract."

        Nothing ->
            False


consistencyBlocks : Bool
consistencyBlocks =
    let
        target =
            definition "f" 1

        consistencyDef =
            definition "$requiresInhabited/f" 2

        callDef =
            definition "call" 3

        prepared =
            let
                base =
                    emptyPrepared (modulesOf [ owner ])
            in
            { base
                | consistency = Dict.singleton (typeName consistencyDef.name) (typeName target.name)
                , depends = Dict.singleton (typeName callDef.name) (Set.singleton (typeName target.name))
            }

        results =
            runFinish prepared
                [ answerFor consistencyDef, answerFor callDef ]

        found =
            findAnswer callDef.name results
    in
    case found of
        Just item ->
            item.verdict
                == Model.Unknown
                && String.contains "M.f: requires are not jointly satisfiable" item.found

        Nothing ->
            False


consistencyRefutedSkips : Bool
consistencyRefutedSkips =
    let
        target =
            definition "f" 1

        consistencyDef =
            definition "$requiresInhabited/f" 2

        callDef =
            definition "call" 3

        prepared =
            let
                base =
                    emptyPrepared (modulesOf [ owner ])
            in
            { base
                | consistency = Dict.singleton (typeName consistencyDef.name) (typeName target.name)
                , depends = Dict.singleton (typeName callDef.name) (Set.singleton (typeName target.name))
            }

        results =
            runFinish prepared
                [ Wording.answer owner consistencyDef Model.Refuted Nothing "no witness"
                , answerFor callDef
                ]

        found =
            findAnswer callDef.name results
    in
    case found of
        Just item ->
            item.verdict == Model.Proved && item.code == "Q001"

        Nothing ->
            False


refutedGetsSuffix : Bool
refutedGetsSuffix =
    let
        target =
            definition "f" 1

        safetyDef =
            definition "$requiresSafe/f" 2

        callDef =
            definition "call" 3

        prepared =
            let
                base =
                    emptyPrepared (modulesOf [ owner ])
            in
            { base
                | safety = Dict.singleton (typeName safetyDef.name) (typeName target.name)
                , depends = Dict.singleton (typeName callDef.name) (Set.singleton (typeName target.name))
            }

        results =
            runFinish prepared
                [ Wording.answer owner safetyDef Model.Unknown Nothing "oops"
                , Wording.answer owner callDef Model.Refuted Nothing "bad"
                ]

        found =
            findAnswer callDef.name results
    in
    case found of
        Just item ->
            item.verdict
                == Model.Refuted
                && String.endsWith "; requires condition may fault or is not proved safe: unknown: oops" item.found

        Nothing ->
            False


withdrawsMissingLemma : Bool
withdrawsMissingLemma =
    let
        prop =
            definition "p" 1

        missing =
            global "M" "missing"

        base =
            answerFor prop

        stated =
            { base | lemmas = [ missing ] }

        results =
            runFinish (emptyPrepared (modulesOf [ owner ])) [ stated ]

        found =
            findAnswer prop.name results
    in
    case found of
        Just item ->
            item.verdict
                == Model.Unknown
                && String.contains "the proof used M.missing, which is not proved" item.found
                && item.hint
                == "Fix the check the proof relies on."

        Nothing ->
            False


keepsProvedLemma : Bool
keepsProvedLemma =
    let
        lemmaDef =
            definition "lemma" 2

        prop =
            definition "p" 1

        base =
            answerFor prop

        stated =
            { base | lemmas = [ lemmaDef.name ] }

        results =
            runFinish (emptyPrepared (modulesOf [ owner ]))
                [ answerFor lemmaDef, stated ]

        found =
            findAnswer prop.name results
    in
    case found of
        Just item ->
            item.verdict == Model.Proved && item.code == "Q001"

        Nothing ->
            False


quoteCallAppends : Bool
quoteCallAppends =
    let
        prop =
            definition "p" 1

        condition =
            { function = global "M" "f"
            , kind = Requires
            , isFromName = False
            , number = 1
            , predicate = Expr boolType 1 (Constant (Bool True))
            , text = "x > 0"
            , range = Range 0 12 1 20 12 6
            }

        prepared =
            let
                base =
                    emptyPrepared (modulesOf [ owner ])
            in
            { base
                | locations = Dict.singleton (typeName prop.name) [ condition ]
            }

        results =
            runFinish prepared
                [ Wording.answer owner prop Model.Refuted Nothing "bad" ]

        found =
            findAnswer prop.name results
    in
    case found of
        Just item ->
            String.endsWith "; condition `x > 0` at M:12" item.found

        Nothing ->
            False


quoteCallAbsent : Bool
quoteCallAbsent =
    let
        prop =
            definition "p" 1

        results =
            runFinish (emptyPrepared (modulesOf [ owner ]))
                [ Wording.answer owner prop Model.Refuted Nothing "bad" ]

        found =
            findAnswer prop.name results
    in
    case found of
        Just item ->
            not (String.contains "; condition" item.found)

        Nothing ->
            False


entryProblemRemoved : Bool
entryProblemRemoved =
    let
        problemDef =
            definition "p/$entry" 1

        prepared =
            let
                base =
                    emptyPrepared (modulesOf [ owner ])
            in
            { base
                | problems =
                    [ { definition = problemDef, reason = "bad", hint = "fix" } ]
            }

        results =
            runFinish prepared []
    in
    List.isEmpty results


errorsFirst : Bool
errorsFirst =
    let
        firstProblem =
            definition "z" 1

        secondProblem =
            definition "a" 2

        prop =
            definition "m" 3

        prepared =
            let
                base =
                    emptyPrepared (modulesOf [ owner ])
            in
            { base
                | problems =
                    [ { definition = firstProblem, reason = "one", hint = "fix" }
                    , { definition = secondProblem, reason = "two", hint = "fix" }
                    ]
            }

        results =
            runFinish prepared [ answerFor prop ]
    in
    (results |> List.map (.property >> .name))
        == [ "z", "a", "m" ]
