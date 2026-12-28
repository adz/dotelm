module Proof.Induction exposing
    ( Induction(..)
    , facts
    , lemma
    , prove
    , proveByCases
    , proveByItems
    , proveRecursive
    , suggestLemmas
    , walks
    )

{-| Proofs by induction, by cases, and the lemmas and facts about recursive functions that they use.
-}

import Checked exposing (GlobalName, Type(..), TypeName, typeName)
import Core
    exposing
        ( Binding(..)
        , Constant(..)
        , Definition
        , Expr(..)
        , Form(..)
        , Group(..)
        , Parameter
        , TypeDefinition
        )
import Dict exposing (Dict)
import Proof.Asking as Asking exposing (Asking)
import Proof.CaseSolving exposing (Step(..), solveCases, solveStep)
import Proof.Duties as Duties exposing (CallInfo)
import Proof.Facts as Facts
import Proof.Inducting exposing (conjoinRight, induct)
import Proof.Items as Items
import Proof.LemmaReadings as LemmaReadings
import Proof.Lemmas as Lemmas
import Proof.Model as Model
import Proof.Plans as Plans
import Proof.Rewriting exposing (Replacement)
import Proof.Solver exposing (Effort)
import Set exposing (Set)


type Induction
    = Proved String
    | Breaks String


facts : Dict TypeName Definition -> Set TypeName
facts =
    Facts.facts


walks : Dict TypeName Definition -> Dict TypeName Model.Walk
walks =
    Facts.walks


lemma :
    Dict TypeName Definition
    -> Set TypeName
    -> Maybe Expr
    -> Definition
    -> Maybe ( TypeName, Model.Lemma )
lemma =
    LemmaReadings.lemma


suggestLemmas : Dict TypeName Definition -> Definition -> Maybe String
suggestLemmas =
    LemmaReadings.suggestLemmas



-- ENTRY POINTS


proveReplacement : Maybe Expr -> Replacement
proveReplacement eligibility numeric index parameter item arguments fresh =
    let
        site =
            Lemmas.siteOf item

        count =
            List.length arguments

        ids =
            List.map (\offset -> fresh + offset) (List.range 1 count)

        nextFresh =
            fresh + count

        bindings =
            List.map2 (\local argument -> Binding local "smaller" [] argument) ids arguments

        values =
            List.map2
                (\local argument -> Expr (Lemmas.kindOf argument) site (Local local []))
                ids
                arguments

        allowedResult =
            case eligibility of
                Nothing ->
                    Ok (Lemmas.truth site)

                Just guard ->
                    Lemmas.apply site guard values

        compareResult =
            allowedResult
                |> Result.andThen
                    (\allowed ->
                        if not numeric then
                            Ok allowed

                        else
                            numericReplacementCheck site index parameter values allowed
                    )
    in
    compareResult
        |> Result.map
            (\check ->
                ( Let (Group False bindings) check, nextFresh )
            )


numericReplacementCheck :
    Int
    -> Int
    -> Parameter
    -> List Expr
    -> Expr
    -> Result String Expr
numericReplacementCheck site index parameter values allowed =
    let
        compareKind =
            Function Lemmas.intType (Function Lemmas.intType Lemmas.boolType)

        compare view left right =
            Lemmas.apply site (Expr compareKind site (External view [])) [ left, right ]

        zero =
            Expr Lemmas.intType site (Constant (Number "0"))

        before =
            Expr parameter.kind site (Local parameter.local [])
    in
    case Lemmas.itemAt values index of
        Nothing ->
            Err "a recursive call is missing the inducted argument"

        Just valueAt ->
            compare "Elm.Kernel.Utils.ge" valueAt zero
                |> Result.andThen
                    (\atLeastZero ->
                        compare "Elm.Kernel.Utils.lt" valueAt before
                            |> Result.map
                                (\belowBefore ->
                                    Lemmas.conjunction site
                                        atLeastZero
                                        (Lemmas.conjunction site belowBefore allowed)
                                )
                    )


prove : Effort -> Model.Context -> Maybe Expr -> Definition -> Asking (Maybe String)
prove effort context eligibility root =
    case Lemmas.formOf root.body of
        Lambda _ body ->
            if not (Lemmas.isBoolType (Lemmas.kindOf body)) then
                Asking.answered Nothing

            else if Duties.reenters context.definitions root.name root.name (Set.singleton (typeName root.name)) then
                Asking.answered Nothing

            else
                let
                    replaceCall =
                        proveReplacement eligibility
                in
                induct context
                    root
                    root.name
                    replaceCall
                    (\numeric index rewritten plans ->
                        let
                            program =
                                Dict.insert (typeName rewritten.name) rewritten context.definitions
                        in
                        solveCases effort context Dict.empty program Dict.empty rewritten plans
                            |> Asking.map (\step -> ( step == HoldsStep, False ))
                    )
                    |> Asking.map Tuple.first

        _ ->
            Asking.answered Nothing


proveRecursive :
    Effort
    -> Model.Context
    -> Maybe Expr
    -> Definition
    -> Asking (Maybe Induction)
proveRecursive effort context eligibility obligation =
    let
        definitions =
            context.definitions

        originalParameters =
            Duties.peel obligation
                |> Maybe.map (\original -> original.parameters)
                |> Maybe.withDefault []
    in
    case
        Duties.peel obligation
            |> Maybe.andThen (\original -> Duties.called definitions obligation original)
    of
        Nothing ->
            Asking.answered Nothing

        Just info ->
            recursiveAttempt effort context definitions originalParameters eligibility obligation info


type alias RecursiveStep =
    { effort : Effort
    , context : Model.Context
    , definitions : Dict TypeName Definition
    , originalParameters : List Parameter
    , obligation : Definition
    , info : CallInfo
    , site : Int
    , eligibility : Maybe Expr
    , requires : Expr
    , smaller : GlobalName
    }


recursiveAttempt :
    Effort
    -> Model.Context
    -> Dict TypeName Definition
    -> List Parameter
    -> Maybe Expr
    -> Definition
    -> CallInfo
    -> Asking (Maybe Induction)
recursiveAttempt effort context definitions originalParameters eligibility obligation info =
    let
        site =
            Lemmas.siteOf obligation.body

        keptEligibility =
            case eligibility of
                Nothing ->
                    Nothing

                Just guard ->
                    if Lemmas.alwaysHolds definitions Set.empty guard then
                        Nothing

                    else
                        Just guard

        requires =
            case List.filter (\guard -> not (Lemmas.alwaysHolds definitions Set.empty guard)) info.parts.guards of
                [] ->
                    Lemmas.truth site

                kept ->
                    conjoinRight site kept

        smaller =
            { home = info.target.home, name = info.target.name ++ "$smaller" }

        step =
            { effort = effort
            , context = context
            , definitions = definitions
            , originalParameters = originalParameters
            , obligation = obligation
            , info = info
            , site = site
            , eligibility = keptEligibility
            , requires = requires
            , smaller = smaller
            }
    in
    induct context info.callee info.target (recursiveReplacement info smaller) (recursiveSolve step)
        |> Asking.map (recursiveResult info)


recursiveReplacement : CallInfo -> GlobalName -> Replacement
recursiveReplacement info smaller _ _ _ item arguments fresh =
    let
        head =
            Expr (Lemmas.kindOf info.head)
                (Lemmas.siteOf item)
                (Global smaller info.instantiation)
    in
    Ok ( Apply head arguments, fresh )


recursiveSolve :
    RecursiveStep
    -> Bool
    -> Int
    -> Definition
    -> List Model.Plan
    -> Asking ( Bool, Bool )
recursiveSolve step numeric index rewritten plans =
    case
        Duties.hypothesis step.site
            step.info.parts
            step.originalParameters
            step.eligibility
            step.requires
            numeric
            index
    of
        Err _ ->
            Asking.answered ( False, False )

        Ok contractPair ->
            let
                program =
                    Dict.insert (typeName rewritten.name) rewritten step.definitions

                contracts =
                    Dict.singleton (typeName step.smaller) [ contractPair ]

                rebuiltObligation =
                    Duties.rebuilt step.obligation step.info.parts step.requires

                outcome =
                    solveStep step.effort step.context program contracts rebuiltObligation plans
            in
            Asking.map stepOutcome outcome


stepOutcome : Step -> ( Bool, Bool )
stepOutcome step =
    case step of
        HoldsStep ->
            ( True, False )

        BreaksStep ->
            ( False, True )

        UndecidedStep ->
            ( False, False )


recursiveResult : CallInfo -> ( Maybe String, Bool ) -> Maybe Induction
recursiveResult info ( basisMaybe, broke ) =
    let
        name =
            String.join "." (info.target.home.name ++ [ info.target.name ])
    in
    case basisMaybe of
        Just basis ->
            Just
                (Proved
                    ("induction over the recursive calls of "
                        ++ name
                        ++ ", assuming its promise for smaller arguments; "
                        ++ basis
                    )
                )

        Nothing ->
            if broke then
                Just
                    (Breaks
                        ("induction over the recursive calls of "
                            ++ name
                            ++ " does not go through: a case can break the promise "
                            ++ "even when the smaller calls keep it, for example by overflowing or through a fact "
                            ++ "about the result that no promise states; add a bound (such as a maximum depth in the "
                            ++ "type's "
                            ++ "rule) or a stronger promise"
                        )
                    )

            else
                Nothing


mentionsType : GlobalName -> Type -> Bool
mentionsType name kind =
    case kind of
        Named other given ->
            other == name || List.any (mentionsType name) given

        Function argument result ->
            mentionsType name argument || mentionsType name result

        Checked.Tuple items ->
            List.any (mentionsType name) items

        Checked.Record fields _ ->
            Dict.values fields |> List.any (mentionsType name)

        Variable _ ->
            False

        Checked.Unit ->
            False

        Poison _ ->
            False


recursiveInputType : Model.Context -> Type -> Bool
recursiveInputType context kind =
    case kind of
        Named name _ ->
            if Lemmas.isListName name then
                True

            else
                case Dict.get (typeName name) context.types of
                    Just definition ->
                        List.any (\( _, fields ) -> List.any (mentionsType name) fields) definition.cases

                    Nothing ->
                        False

        _ ->
            False


settleProgram : Model.Context -> Definition -> Dict TypeName Definition
settleProgram context root =
    let
        reachedNames =
            Lemmas.reachable context.definitions (typeName root.name)

        settleOne name program =
            case Dict.get name program of
                Just definition ->
                    Dict.insert name { definition | body = Lemmas.settle context.definitions definition.body } program

                Nothing ->
                    program
    in
    Set.foldl settleOne context.definitions reachedNames


proveByCases : Effort -> Model.Context -> Definition -> Asking (Maybe String)
proveByCases effort context root =
    case Lemmas.formOf root.body of
        Lambda parameters body ->
            if not (Lemmas.isBoolType (Lemmas.kindOf body)) then
                Asking.answered Nothing

            else
                let
                    program =
                        settleProgram context root

                    basis =
                        "whose deeper parts it never inspects; checked 64-bit arithmetic"
                in
                tryCaseParameters effort
                    context
                    root
                    program
                    basis
                    parameters
                    (List.indexedMap Tuple.pair parameters |> List.take 8)

        _ ->
            Asking.answered Nothing


{-| Proves a rule about whole lists and trees by the rules about one item or part that it comes down to.
-}
proveByItems : Effort -> Model.Context -> Definition -> Asking (Maybe String)
proveByItems effort context root =
    let
        holdsFor one plan =
            casesHold effort
                context
                one
                (Dict.insert (typeName one.name) one context.definitions)
                Dict.empty
                (Result.map List.singleton plan)

        holds one =
            case Lemmas.formOf one.body of
                Lambda parameters _ ->
                    let
                        plan =
                            Plans.wholePlan 1 context.types parameters

                        -- For a function that looks into a part of a part.
                        deeper =
                            Plans.wholePlan 2 context.types parameters
                    in
                    holdsFor one plan
                        |> Asking.andThen
                            (\isProved ->
                                if isProved || plan == deeper then
                                    Asking.answered isProved

                                else
                                    holdsFor one deeper
                            )

                _ ->
                    Asking.answered False
    in
    Items.goals context.definitions context.types root
        |> List.map (List.map holds >> Asking.all >> Asking.map (List.all identity))
        |> Asking.all
        |> Asking.map
            (\ways ->
                if List.any identity ways then
                    Just "one item of each list and one part of each tree, whichever it is; checked 64-bit arithmetic"

                else
                    Nothing
            )


{-| For a rule that looks into a part of a part, as `case left of` does inside `case tree of`.
-}
tryTwoLevels :
    Effort
    -> Model.Context
    -> Definition
    -> Dict TypeName Definition
    -> String
    -> List Parameter
    -> Asking (Maybe String)
tryTwoLevels effort context root program basis parameters =
    let
        deeper =
            Plans.wholePlan 2 context.types parameters
    in
    if deeper == Plans.wholePlan 1 context.types parameters then
        Asking.answered Nothing

    else
        casesHold effort context root program Dict.empty (Result.map List.singleton deeper)
            |> Asking.map
                (\ok ->
                    if ok then
                        Just ("two levels of its arguments, " ++ basis)

                    else
                        Nothing
                )


tryCaseParameters :
    Effort
    -> Model.Context
    -> Definition
    -> Dict TypeName Definition
    -> String
    -> List Parameter
    -> List ( Int, Parameter )
    -> Asking (Maybe String)
tryCaseParameters effort context root program basis parameters candidates =
    case candidates of
        [] ->
            casesHold effort
                context
                root
                program
                context.types
                (Plans.openedPlan context.types parameters |> Result.map List.singleton)
                |> Asking.andThen
                    (\ok ->
                        if ok then
                            Asking.answered (Just ("cases of its arguments and the lists in them, " ++ basis))

                        else
                            tryTwoLevels effort context root program basis parameters
                    )

        ( index, parameter ) :: rest ->
            if recursiveInputType context parameter.kind then
                casesHold effort
                    context
                    root
                    program
                    Dict.empty
                    (Plans.casePlans context.types parameters index False)
                    |> Asking.andThen
                        (\ok ->
                            if ok then
                                Asking.answered
                                    (Just
                                        ("cases of argument " ++ parameter.name ++ ", " ++ basis)
                                    )

                            else
                                tryCaseParameters effort context root program basis parameters rest
                        )

            else
                tryCaseParameters effort context root program basis parameters rest


casesHold :
    Effort
    -> Model.Context
    -> Definition
    -> Dict TypeName Definition
    -> Dict TypeName TypeDefinition
    -> Result String (List Model.Plan)
    -> Asking Bool
casesHold effort context root program types plansResult =
    case plansResult of
        Err _ ->
            Asking.answered False

        Ok plans ->
            case Dict.get (typeName root.name) program of
                Nothing ->
                    Asking.answered False

                Just obligation ->
                    solveCases effort context types program Dict.empty obligation plans
                        |> Asking.map (\step -> step == HoldsStep)
