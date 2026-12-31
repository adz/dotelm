module Proof.EmptinessTests exposing (all)

import Checked exposing (GlobalName, ModuleId, typeName)
import Core exposing (Constant(..), Definition, Expr(..), Form(..), Module, Parameter)
import Dict exposing (Dict)
import Proof.Emptiness as Emptiness
import Proof.Model as Model
import Proof.Wording as Wording
import Set exposing (Set)
import Syntax exposing (ConditionKind(..), Range(..))


all : List ( String, Bool )
all =
    [ ( "answer with another code is unchanged", otherCodeUnchanged )
    , ( "a check that uses only a constant is vacuous", constantCheck )
    , ( "a check that reaches src code is kept", reachesSource )
    , ( "a check that reaches another check is vacuous", reachesOnlyChecks )
    , ( "a check that reaches a check that reaches src is kept", reachesThroughCheck )
    , ( "a property with a slash is not marked by the check rule", slashProperty )
    , ( "a property not defined in the modules is not marked", unknownProperty )
    , ( "a module that is not a check is not marked", notCheckModule )
    , ( "ensures that never mentions result is vacuous", ensuresNoResult )
    , ( "ensures that mentions result is kept", ensuresUsesResult )
    , ( "ensures with no parameters is kept", ensuresNoParameters )
    , ( "ensures with a non-lambda predicate is kept", ensuresNotLambda )
    , ( "ensures marks only when the last parameter is unused", ensuresLastUnused )
    , ( "a requires condition is not treated as ensures", requiresNotEnsures )
    , ( "the mark mentions the old reason in parentheses", markDetail )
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


definition : String -> String -> Expr -> Definition
definition moduleName name body =
    { name = global moduleName name, quantified = [], body = body }


booleanDefinition : String -> String -> Int -> Definition
booleanDefinition moduleName name site =
    definition moduleName name (Expr boolType site (Constant (Bool True)))


moduleWithDefinitions : String -> List Definition -> List Core.Condition -> Module
moduleWithDefinitions name definitions conditions =
    let
        owner =
            emptyModule name
    in
    { owner
        | definitions = [ ( False, definitions ) ]
        , conditions = conditions
    }


modulesOf : List Module -> Model.Modules
modulesOf owners =
    owners
        |> List.map (\owner -> ( ( owner.home.package, owner.home.name ), owner ))
        |> Dict.fromList


answerFor : String -> Module -> Definition -> Model.Answer
answerFor moduleName owner item =
    Wording.answer owner item Model.Proved Nothing "basis"


isCheckOnly : List String -> ModuleId -> Bool
isCheckOnly names home =
    List.member (String.join "." home.name) names


stripPrefix : String -> String -> String
stripPrefix prefix text =
    if String.startsWith prefix text then
        String.dropLeft (String.length prefix) text

    else
        text


otherCodeUnchanged : Bool
otherCodeUnchanged =
    let
        owner =
            emptyModule "M"

        prop =
            booleanDefinition "M" "p" 1

        original =
            Wording.answer owner prop Model.Refuted Nothing "bad"

        result =
            Emptiness.check (\_ -> True) (modulesOf [ owner ]) [ original ] |> List.head
    in
    case result of
        Just found ->
            found.code == original.code && found.found == original.found

        Nothing ->
            False


constantCheck : Bool
constantCheck =
    let
        prop =
            booleanDefinition "M" "p" 1

        owner =
            moduleWithDefinitions "M" [ prop ] []

        result =
            Emptiness.check (isCheckOnly [ "M" ])
                (modulesOf [ owner ])
                [ answerFor "M" owner prop ]
                |> List.head
    in
    case result of
        Just found ->
            found.code
                == "Q007"
                && found.found
                == "proved, but it uses no function from src/, so it holds whatever the code does (basis)"
                && found.hint
                == "Make the check call the code it is about, or remove it."

        Nothing ->
            False


reachesSource : Bool
reachesSource =
    let
        helperDefinition =
            booleanDefinition "Src" "helper" 2

        sourceOwner =
            moduleWithDefinitions "Src" [ helperDefinition ] []

        prop =
            definition "M" "prop" (Expr boolType 1 (Global (global "Src" "helper") []))

        checkOwner =
            moduleWithDefinitions "M" [ prop ] []

        result =
            Emptiness.check (isCheckOnly [ "M" ])
                (modulesOf [ sourceOwner, checkOwner ])
                [ answerFor "M" checkOwner prop ]
                |> List.head
    in
    case result of
        Just found ->
            found.code == "Q001"

        Nothing ->
            False


reachesOnlyChecks : Bool
reachesOnlyChecks =
    let
        helperDefinition =
            booleanDefinition "Other" "helper" 2

        otherOwner =
            moduleWithDefinitions "Other" [ helperDefinition ] []

        prop =
            definition "M" "prop" (Expr boolType 1 (Global (global "Other" "helper") []))

        checkOwner =
            moduleWithDefinitions "M" [ prop ] []

        result =
            Emptiness.check (isCheckOnly [ "M", "Other" ])
                (modulesOf [ otherOwner, checkOwner ])
                [ answerFor "M" checkOwner prop ]
                |> List.head
    in
    case result of
        Just found ->
            found.code == "Q007"

        Nothing ->
            False


reachesThroughCheck : Bool
reachesThroughCheck =
    let
        deep =
            booleanDefinition "Src" "deep" 3

        sourceOwner =
            moduleWithDefinitions "Src" [ deep ] []

        middle =
            definition "Other" "middle" (Expr boolType 2 (Global (global "Src" "deep") []))

        otherOwner =
            moduleWithDefinitions "Other" [ middle ] []

        prop =
            definition "M" "prop" (Expr boolType 1 (Global (global "Other" "middle") []))

        checkOwner =
            moduleWithDefinitions "M" [ prop ] []

        result =
            Emptiness.check (isCheckOnly [ "M", "Other" ])
                (modulesOf [ sourceOwner, otherOwner, checkOwner ])
                [ answerFor "M" checkOwner prop ]
                |> List.head
    in
    case result of
        Just found ->
            found.code == "Q001"

        Nothing ->
            False


slashProperty : Bool
slashProperty =
    let
        prop =
            booleanDefinition "M" "p/rule" 1

        owner =
            moduleWithDefinitions "M" [ prop ] []

        result =
            Emptiness.check (isCheckOnly [ "M" ])
                (modulesOf [ owner ])
                [ answerFor "M" owner prop ]
                |> List.head
    in
    case result of
        Just found ->
            found.code == "Q001"

        Nothing ->
            False


unknownProperty : Bool
unknownProperty =
    let
        prop =
            booleanDefinition "M" "p" 1

        owner =
            moduleWithDefinitions "M" [] []

        result =
            Emptiness.check (isCheckOnly [ "M" ])
                (modulesOf [ owner ])
                [ answerFor "M" owner prop ]
                |> List.head
    in
    case result of
        Just found ->
            found.code == "Q001"

        Nothing ->
            False


notCheckModule : Bool
notCheckModule =
    let
        prop =
            booleanDefinition "M" "p" 1

        owner =
            moduleWithDefinitions "M" [ prop ] []

        result =
            Emptiness.check (isCheckOnly [])
                (modulesOf [ owner ])
                [ answerFor "M" owner prop ]
                |> List.head
    in
    case result of
        Just found ->
            found.code == "Q001"

        Nothing ->
            False


parameter : Int -> Parameter
parameter local =
    { local = local, name = "argument", kind = boolType }


ensuresCondition : String -> Int -> Expr -> Core.Condition
ensuresCondition functionName number body =
    { function = global "M" functionName
    , kind = Ensures
    , isFromName = False
    , number = number
    , predicate = body
    , text = "condition"
    , range = Range 0 1 1 2 1 2
    }


ensuresProperty : String -> Module -> Definition -> Model.Answer
ensuresProperty functionName owner item =
    Wording.answer owner item Model.Proved Nothing "basis"


ensuresModule : String -> List Core.Condition -> ( Module, Definition )
ensuresModule conditionName conditions =
    let
        property =
            booleanDefinition "M" (conditionName ++ "/ensures1") 1

        owner =
            moduleWithDefinitions "M" [ property ] conditions
    in
    ( owner, property )


ensuresNoResult : Bool
ensuresNoResult =
    let
        condition =
            ensuresCondition "f" 1 (Expr boolType 2 (Lambda [ parameter 1 ] (Expr boolType 3 (Constant (Bool True)))))

        ( owner, property ) =
            ensuresModule "f" [ condition ]

        result =
            Emptiness.check (isCheckOnly [])
                (modulesOf [ owner ])
                [ answerFor "M" owner property ]
                |> List.head
    in
    case result of
        Just found ->
            found.code
                == "Q007"
                && String.contains "it never mentions result" found.found
                && found.hint
                == "State what the function returns using result, or move the condition to requires."

        Nothing ->
            False


ensuresUsesResult : Bool
ensuresUsesResult =
    let
        body =
            Expr boolType 3 (Local 2 [])

        condition =
            ensuresCondition "f" 1 (Expr boolType 2 (Lambda [ parameter 1, parameter 2 ] body))

        ( owner, property ) =
            ensuresModule "f" [ condition ]

        result =
            Emptiness.check (isCheckOnly [])
                (modulesOf [ owner ])
                [ answerFor "M" owner property ]
                |> List.head
    in
    case result of
        Just found ->
            found.code == "Q001"

        Nothing ->
            False


ensuresNoParameters : Bool
ensuresNoParameters =
    let
        condition =
            ensuresCondition "f" 1 (Expr boolType 2 (Lambda [] (Expr boolType 3 (Constant (Bool True)))))

        ( owner, property ) =
            ensuresModule "f" [ condition ]

        result =
            Emptiness.check (isCheckOnly [])
                (modulesOf [ owner ])
                [ answerFor "M" owner property ]
                |> List.head
    in
    case result of
        Just found ->
            found.code == "Q001"

        Nothing ->
            False


ensuresNotLambda : Bool
ensuresNotLambda =
    let
        condition =
            ensuresCondition "f" 1 (Expr boolType 2 (Local 1 []))

        ( owner, property ) =
            ensuresModule "f" [ condition ]

        result =
            Emptiness.check (isCheckOnly [])
                (modulesOf [ owner ])
                [ answerFor "M" owner property ]
                |> List.head
    in
    case result of
        Just found ->
            found.code == "Q001"

        Nothing ->
            False


ensuresLastUnused : Bool
ensuresLastUnused =
    let
        body =
            Expr boolType 3 (Local 1 [])

        condition =
            ensuresCondition "f" 1 (Expr boolType 2 (Lambda [ parameter 1, parameter 2 ] body))

        ( owner, property ) =
            ensuresModule "f" [ condition ]

        result =
            Emptiness.check (isCheckOnly [])
                (modulesOf [ owner ])
                [ answerFor "M" owner property ]
                |> List.head
    in
    case result of
        Just found ->
            found.code == "Q007"

        Nothing ->
            False


requiresNotEnsures : Bool
requiresNotEnsures =
    let
        condition =
            { function = global "M" "f"
            , kind = Requires
            , isFromName = False
            , number = 1
            , predicate = Expr boolType 2 (Lambda [ parameter 1 ] (Expr boolType 3 (Constant (Bool True))))
            , text = "condition"
            , range = Range 0 1 1 2 1 2
            }

        ( owner, property ) =
            ensuresModule "f" [ condition ]

        result =
            Emptiness.check (isCheckOnly [])
                (modulesOf [ owner ])
                [ answerFor "M" owner property ]
                |> List.head
    in
    case result of
        Just found ->
            found.code == "Q001"

        Nothing ->
            False


markDetail : Bool
markDetail =
    let
        prop =
            booleanDefinition "M" "p" 1

        owner =
            moduleWithDefinitions "M" [ prop ] []

        base =
            answerFor "M" owner prop

        original =
            { base | found = "proved: first: second", code = "Q001" }

        result =
            Emptiness.check (isCheckOnly [ "M" ]) (modulesOf [ owner ]) [ original ]
                |> List.head
    in
    case result of
        Just found ->
            String.endsWith " (first: second)" found.found

        Nothing ->
            False
