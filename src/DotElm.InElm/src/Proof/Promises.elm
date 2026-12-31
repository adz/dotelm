module Proof.Promises exposing (finish)

{-| Conditions and what they promise: requires have to be satisfiable and safe, and an answer may rely on a promise only
while the promises before it are proved. Calls through other functions wait for those functions' promises.
-}

import Checked exposing (GlobalName, ModuleId, Type(..), TypeName, typeName)
import Core exposing (Definition, Expr(..), Module, TypeDefinition)
import Dict exposing (Dict)
import Proof.Asking as Asking exposing (Asking)
import Proof.Contracts as Contracts
import Proof.Induction as Induction
import Proof.Inputs as Inputs
import Proof.Model as Model exposing (Answer, Modules, Reason(..), Verdict(..))
import Proof.Reaching exposing (World)
import Proof.Rules as Rules
import Proof.Solver as Solver exposing (Effort)
import Proof.Wording as Wording
import Set exposing (Set)
import Syntax exposing (Range(..))
import Types


type alias Blocker =
    { text : String, reason : Maybe Model.Reason }


type alias Use =
    { dependencies : Set TypeName
    , ownPostcondition : Maybe TypeName
    , blocker : Maybe Blocker
    }


type alias Proofs =
    { definitions : Dict TypeName Definition
    , types : Dict TypeName TypeDefinition
    , opaque : Set TypeName
    , trusted : Set String
    , reviewed : Set String
    , summaries : Dict TypeName (List ( Expr, Expr ))
    , assumptions : Dict TypeName Expr
    }


type alias Propagation =
    { prepared : Contracts.Prepared
    , blocked : Dict TypeName Blocker
    , answers : List Model.Answer
    , definitions : Dict TypeName Definition
    , answersByName : Dict TypeName Model.Answer
    , postconditions : Dict TypeName TypeName
    , postconditionsOf : Dict TypeName (List TypeName)
    , answersOf : Dict TypeName (List Model.Answer)
    , reached : TypeName -> Set TypeName
    }


thorough : Effort
thorough =
    { milliseconds = 2000, asksTwice = True }


moduleKey : ModuleId -> ( String, List String )
moduleKey home =
    ( home.package, home.name )


shortName : TypeName -> String
shortName ( _, name ) =
    name


typeNameModule : TypeName -> ( String, List String )
typeNameModule ( home, _ ) =
    home


qualifiedTypeName : TypeName -> String
qualifiedTypeName ( ( _, moduleName ), name ) =
    String.join "." (moduleName ++ [ name ])


qualifiedGlobalName : GlobalName -> String
qualifiedGlobalName { home, name } =
    String.join "." (home.name ++ [ name ])


firstSegment : String -> String
firstSegment text =
    text |> String.split "/" |> List.head |> Maybe.withDefault text


lastSegment : String -> String
lastSegment text =
    text |> String.split "/" |> List.reverse |> List.head |> Maybe.withDefault text


ownerName : TypeName -> TypeName
ownerName ( home, name ) =
    ( home, firstSegment name )


verdictWord : Model.Verdict -> String
verdictWord verdict =
    case verdict of
        Model.Proved ->
            "proved"

        Model.Refuted ->
            "refuted"

        Model.Refused ->
            "refused"

        Model.Unknown ->
            "unknown"


bodyType : Definition -> Type
bodyType definition =
    case definition.body of
        Expr kind _ _ ->
            kind


definitionsIn : Modules -> Dict TypeName Definition
definitionsIn modules =
    Dict.values modules
        |> List.concatMap
            (\owner ->
                owner.definitions
                    |> List.concatMap Tuple.second
            )
        |> List.map (\definition -> ( typeName definition.name, definition ))
        |> Dict.fromList


groupByFirst : (item -> comparable) -> List item -> List ( comparable, List item )
groupByFirst key items =
    let
        add item groups =
            let
                wanted =
                    key item
            in
            case groups of
                [] ->
                    [ ( wanted, [ item ] ) ]

                ( found, listed ) :: rest ->
                    if found == wanted then
                        ( found, listed ++ [ item ] ) :: rest

                    else
                        ( found, listed ) :: add item rest
    in
    List.foldl add [] items


blocker : String -> Blocker
blocker text =
    { text = text, reason = Nothing }


fromAnswer : String -> Model.Answer -> Blocker
fromAnswer text answer =
    { text = text, reason = answer.reason }


blockers : Contracts.Prepared -> List Model.Answer -> Dict TypeName Blocker
blockers prepared answers =
    let
        statuses =
            answers
                |> List.map (\result -> ( typeName result.property, result ))
                |> Dict.fromList

        consistency =
            prepared.consistency
                |> Dict.toList
                |> List.filterMap
                    (\( property, target ) ->
                        case Dict.get property statuses of
                            Just status ->
                                if status.verdict == Model.Refuted then
                                    Nothing

                                else if status.verdict == Model.Proved then
                                    Just ( target, blocker "requires are not jointly satisfiable" )

                                else
                                    Just
                                        ( target
                                        , fromAnswer
                                            ("requires satisfiability is not established: " ++ status.found)
                                            status
                                        )

                            Nothing ->
                                Just ( target, blocker "requires satisfiability was not checked" )
                    )

        safety =
            prepared.safety
                |> Dict.toList
                |> List.filterMap
                    (\( property, target ) ->
                        case Dict.get property statuses of
                            Just status ->
                                if status.verdict == Model.Proved then
                                    Nothing

                                else
                                    Just
                                        ( target
                                        , fromAnswer
                                            ("requires condition may fault or is not proved safe: " ++ status.found)
                                            status
                                        )

                            Nothing ->
                                Just ( target, blocker "requires safety was not checked" )
                    )
    in
    Dict.fromList (consistency ++ safety)


normalizeRequires : Contracts.Prepared -> Dict TypeName Blocker -> Model.Answer -> Maybe Model.Answer
normalizeRequires prepared blocked result =
    let
        property =
            typeName result.property
    in
    if Dict.member property prepared.consistency || Dict.member property prepared.safety then
        Nothing

    else
        let
            maybeBlocked =
                Dict.get property prepared.depends
                    |> Maybe.withDefault Set.empty
                    |> Set.toList
                    |> List.filterMap
                        (\name -> Dict.get name blocked |> Maybe.map (\reason -> ( name, reason )))
                    |> List.head
        in
        case maybeBlocked of
            Nothing ->
                Just result

            Just ( target, reason ) ->
                if result.verdict == Model.Refuted then
                    Just { result | found = result.found ++ "; " ++ reason.text }

                else
                    Just
                        { result
                            | verdict = Model.Unknown
                            , counterexample = Nothing
                            , reason = reason.reason
                            , code = "Q003"
                            , found = "unknown: " ++ qualifiedTypeName target ++ ": " ++ reason.text
                            , hint =
                                "Make requires jointly satisfiable and safe for every type-valid argument "
                                    ++ "before relying on the contract."
                        }


dependencyClosure : Dict TypeName Definition -> TypeName -> Set TypeName
dependencyClosure definitions name =
    let
        walk seen pending =
            case Set.toList pending |> List.head of
                Nothing ->
                    seen

                Just current ->
                    let
                        remaining =
                            Set.remove current pending
                    in
                    if Set.member current seen then
                        walk seen remaining

                    else
                        let
                            next =
                                Dict.get current definitions
                                    |> Maybe.map (\definition -> Contracts.references definition.body)
                                    |> Maybe.withDefault Set.empty

                            seenNow =
                                Set.insert current seen
                        in
                        walk seenNow (Set.union remaining (Set.diff next seenNow))
    in
    walk Set.empty (Set.singleton name)


makePropagation : Contracts.Prepared -> List Model.Answer -> Propagation
makePropagation prepared checkedAnswers =
    let
        blocked =
            blockers prepared checkedAnswers

        answers =
            checkedAnswers |> List.filterMap (normalizeRequires prepared blocked)

        definitions =
            definitionsIn prepared.modules

        answersByName =
            answers
                |> List.map (\result -> ( typeName result.property, result ))
                |> Dict.fromList

        postconditions =
            prepared.contracts
                |> List.map
                    (\contract ->
                        ( typeName contract.declaration.name, typeName contract.function.name )
                    )
                |> Dict.fromList

        postconditionsOf =
            postconditions
                |> Dict.toList
                |> groupByFirst Tuple.second
                |> List.map (\( name, listed ) -> ( name, List.map Tuple.first listed ))
                |> Dict.fromList

        answersOf =
            answers
                |> groupByFirst (\result -> ownerName (typeName result.property))
                |> Dict.fromList
    in
    { prepared = prepared
    , blocked = blocked
    , answers = answers
    , definitions = definitions
    , answersByName = answersByName
    , postconditions = postconditions
    , postconditionsOf = postconditionsOf
    , answersOf = answersOf
    , reached = dependencyClosure definitions
    }


about : Propagation -> TypeName -> String -> List Model.Answer
about propagation name kind =
    propagation.answersOf
        |> Dict.get (ownerName name)
        |> Maybe.withDefault []
        |> List.filter
            (\result ->
                String.startsWith (shortName name ++ kind) (shortName (typeName result.property))
            )


callChecks : Propagation -> TypeName -> List Model.Answer
callChecks propagation name =
    about propagation name "/requires"


ownContractFailure : Propagation -> TypeName -> List TypeName -> Maybe Blocker
ownContractFailure propagation target posts =
    let
        inspect property =
            case Dict.get property propagation.answersByName of
                Just result ->
                    if result.verdict == Model.Proved then
                        Nothing

                    else
                        let
                            verdict =
                                verdictWord result.verdict

                            label =
                                lastSegment (shortName property)
                        in
                        if label == "$entry" then
                            Just
                                (blocker
                                    ("the body of "
                                        ++ qualifiedTypeName target
                                        ++ " is "
                                        ++ verdict
                                        ++ ": fix that first"
                                    )
                                )

                        else
                            Just
                                (blocker
                                    (qualifiedTypeName target
                                        ++ " contract "
                                        ++ label
                                        ++ " is "
                                        ++ verdict
                                        ++ ": fix that first"
                                    )
                                )

                Nothing ->
                    Just
                        (blocker
                            (qualifiedTypeName target
                                ++ " contract "
                                ++ shortName property
                                ++ " was not checked"
                            )
                        )
    in
    posts |> List.filterMap inspect |> List.head


callFailure : Propagation -> TypeName -> Set TypeName -> Maybe Blocker
callFailure propagation target dependencies =
    dependencies
        |> Set.toList
        |> List.concatMap (callChecks propagation)
        |> List.filter (\result -> result.verdict /= Model.Proved)
        |> List.head
        |> Maybe.map
            (\result ->
                let
                    dependency =
                        "depends on "
                            ++ qualifiedTypeName target
                            ++ " meeting "
                            ++ result.property.name
                in
                fromAnswer (dependency ++ ", which is not proved: " ++ result.found) result
            )


ruleFailure : Propagation -> TypeName -> Maybe Blocker
ruleFailure propagation target =
    about propagation target "/"
        |> List.filter
            (\result ->
                not (String.contains "/requires" result.property.name)
                    && result.verdict
                    /= Model.Proved
            )
        |> List.head
        |> Maybe.map
            (\result ->
                let
                    dependency =
                        "depends on "
                            ++ qualifiedTypeName target
                            ++ " keeping "
                            ++ result.property.name
                in
                fromAnswer (dependency ++ ", which is not proved: " ++ result.found) result
            )


dependenciesOf : Propagation -> TypeName -> ( List TypeName, Set TypeName )
dependenciesOf propagation target =
    let
        posts =
            Dict.get target propagation.postconditionsOf |> Maybe.withDefault []

        dependencies =
            (target :: posts)
                |> List.map propagation.reached
                |> List.foldl Set.union Set.empty
    in
    ( posts, dependencies )


blockedOrOwn : Propagation -> TypeName -> List TypeName -> Maybe Blocker
blockedOrOwn propagation target posts =
    case ( Dict.get target propagation.blocked, ownContractFailure propagation target posts ) of
        ( Just reason, _ ) ->
            Just { reason | text = qualifiedTypeName target ++ ": " ++ reason.text }

        ( _, Just reason ) ->
            Just reason

        _ ->
            Nothing


searchPrerequisite :
    Propagation
    -> Set TypeName
    -> TypeName
    -> Set TypeName
    -> Dict TypeName (Maybe Blocker)
    -> ( Maybe Blocker, Dict TypeName (Maybe Blocker) )
searchPrerequisite propagation activeNext target dependencies state =
    case blockedOrOwn propagation target (Dict.get target propagation.postconditionsOf |> Maybe.withDefault []) of
        Just reason ->
            ( Just reason, state )

        Nothing ->
            case callFailure propagation target dependencies of
                Just reason ->
                    ( Just reason, state )

                Nothing ->
                    case ruleFailure propagation target of
                        Just reason ->
                            ( Just reason, state )

                        Nothing ->
                            let
                                pending =
                                    dependencies
                                        |> Set.remove target
                                        |> Set.filter (\name -> Dict.member name propagation.prepared.premises)
                                        |> Set.toList
                            in
                            tryPick propagation activeNext pending state


prerequisite :
    Propagation
    -> Set TypeName
    -> TypeName
    -> Dict TypeName (Maybe Blocker)
    -> ( Maybe Blocker, Dict TypeName (Maybe Blocker) )
prerequisite propagation active target state =
    case Dict.get target state of
        Just found ->
            ( found, state )

        Nothing ->
            if Set.member target active then
                ( Just (blocker ("cyclic contracts for " ++ qualifiedTypeName target ++ " have no established proof"))
                , state
                )

            else
                let
                    activeNext =
                        Set.insert target active

                    ( _, dependencies ) =
                        dependenciesOf propagation target

                    ( result, stateAfter ) =
                        searchPrerequisite propagation activeNext target dependencies state
                in
                ( result, Dict.insert target result stateAfter )


tryPick :
    Propagation
    -> Set TypeName
    -> List TypeName
    -> Dict TypeName (Maybe Blocker)
    -> ( Maybe Blocker, Dict TypeName (Maybe Blocker) )
tryPick propagation active targets state =
    case targets of
        [] ->
            ( Nothing, state )

        target :: rest ->
            let
                ( found, nextState ) =
                    prerequisite propagation active target state
            in
            case found of
                Just _ ->
                    ( found, nextState )

                Nothing ->
                    tryPick propagation active rest nextState


neededPremises : Propagation -> TypeName -> Maybe TypeName -> Set TypeName -> Set TypeName
neededPremises propagation original ownPost dependencies =
    dependencies
        |> Set.filter (\name -> Dict.member name propagation.prepared.premises)
        |> Set.filter
            (\name ->
                Just name
                    /= ownPost
                    && name
                    /= original
                    && (Dict.get name propagation.postconditions /= Just original)
            )


useBlockerWithDependencies : Propagation -> TypeName -> Set TypeName -> List TypeName -> Maybe Blocker
useBlockerWithDependencies propagation original dependencies needed =
    case tryPick propagation Set.empty needed Dict.empty of
        ( Just reason, _ ) ->
            Just reason

        ( Nothing, _ ) ->
            dependencies
                |> Set.toList
                |> List.concatMap (callChecks propagation)
                |> List.filter (\found -> found.verdict /= Model.Proved)
                |> List.head
                |> Maybe.map
                    (\found ->
                        fromAnswer
                            ("first meet "
                                ++ qualifiedTypeName (typeName found.property)
                                ++ ": "
                                ++ found.found
                            )
                            found
                    )


use : Propagation -> Model.Answer -> Use
use propagation result =
    let
        key =
            typeName result.property

        original =
            ownerName key

        seed =
            if Dict.member key propagation.definitions then
                key

            else
                original

        dependencies =
            propagation.reached seed

        ownPost =
            Dict.get key propagation.postconditions

        needed =
            neededPremises propagation original ownPost dependencies
                |> Set.toList

        entry =
            if Dict.member original propagation.prepared.premises then
                Dict.get original propagation.blocked

            else
                Nothing

        maybeBlocker =
            case entry of
                Just reason ->
                    Just { reason | text = qualifiedTypeName original ++ ": " ++ reason.text }

                Nothing ->
                    useBlockerWithDependencies propagation original dependencies needed
    in
    { dependencies = dependencies
    , ownPostcondition = ownPost
    , blocker = maybeBlocker
    }


basisUsing : Proofs -> Dict TypeName (List ( Expr, Expr )) -> TypeName -> Definition -> Asking (Maybe String)
basisUsing proofs known property definition =
    let
        context =
            let
                base =
                    Model.contextOf proofs.definitions
            in
            { base
                | types = proofs.types
                , trusted = proofs.trusted
                , reviewed = proofs.reviewed
                , opaque = proofs.opaque
                , contracts = known
            }

        premise =
            Dict.get property proofs.assumptions

        provedForAll =
            case Inputs.make proofs.types (Types.split (bodyType definition) |> Tuple.first) of
                Ok plan ->
                    if plan.isBounded then
                        Asking.answered False

                    else
                        Solver.solve thorough context definition plan
                            |> Asking.map (\outcome -> outcome == Model.Valid)

                Err _ ->
                    Asking.answered False
    in
    provedForAll
        |> Asking.andThen
            (\isProved ->
                if isProved then
                    Asking.answered (Just "signed 64-bit inputs and checked overflow")

                else
                    Induction.proveRecursive thorough context premise definition
                        |> Asking.andThen
                            (\recursive ->
                                case recursive of
                                    Just (Induction.Proved basis) ->
                                        Asking.answered (Just basis)

                                    _ ->
                                        Induction.prove thorough context premise definition
                                            |> Asking.andThen
                                                (\proved ->
                                                    case proved of
                                                        Just basis ->
                                                            Asking.answered (Just basis)

                                                        Nothing ->
                                                            Induction.proveByCases thorough context definition
                                                )
                            )
            )


proveUsingSummaries :
    Proofs
    -> Dict TypeName (List ( Expr, Expr ))
    -> Model.Answer
    -> Asking Model.Answer
proveUsingSummaries proofs known result =
    let
        property =
            typeName result.property
    in
    case Dict.get property proofs.definitions of
        Nothing ->
            Asking.answered result

        Just definition ->
            basisUsing proofs known property definition
                |> Asking.map
                    (\maybeBasis ->
                        case maybeBasis of
                            Nothing ->
                                result

                            Just basis ->
                                { result
                                    | verdict = Model.Proved
                                    , bound = Nothing
                                    , counterexample = Nothing
                                    , reason = Nothing
                                    , code = "Q001"
                                    , found =
                                        "proved: "
                                            ++ basis
                                            ++ "; caller uses proved contracts without expanding their bodies"
                                }
                    )


withdrawLemmaProofs : List Model.Answer -> List Model.Answer
withdrawLemmaProofs answers =
    let
        verdicts =
            answers
                |> List.map (\result -> ( typeName result.property, result.verdict ))
                |> Dict.fromList

        failedLemma result =
            result.lemmas
                |> List.filter
                    (\name -> Dict.get (typeName name) verdicts /= Just Model.Proved)
                |> List.head
    in
    answers
        |> List.map
            (\result ->
                case failedLemma result of
                    Just name ->
                        if result.verdict == Model.Proved then
                            { result
                                | verdict = Model.Unknown
                                , code = "Q003"
                                , found =
                                    "unknown: the proof used "
                                        ++ qualifiedGlobalName name
                                        ++ ", which is not proved"
                                , hint = "Fix the check the proof relies on."
                            }

                        else
                            result

                    Nothing ->
                        result
            )


propagate : Proofs -> Propagation -> Model.Answer -> Asking Model.Answer
propagate proofs propagation result =
    if result.verdict == Model.Refuted then
        Asking.answered result

    else
        let
            contractUse =
                use propagation result
        in
        case contractUse.blocker of
            Just reason ->
                Asking.answered
                    { result
                        | verdict = Model.Unknown
                        , counterexample = Nothing
                        , reason = reason.reason
                        , code = "Q003"
                        , found = "unknown: " ++ reason.text
                        , hint = "Fix the prerequisite contract or call before relying on its promises."
                    }

            Nothing ->
                if
                    result.verdict
                        /= Model.Proved
                        && not (Dict.isEmpty proofs.summaries)
                then
                    let
                        known =
                            proofs.summaries
                                |> Dict.filter
                                    (\name _ -> Just name /= contractUse.ownPostcondition)

                        keys =
                            Dict.keys known |> Set.fromList
                    in
                    if Set.isEmpty (Set.intersect keys contractUse.dependencies) then
                        Asking.answered result

                    else
                        proveUsingSummaries proofs known result

                else
                    Asking.answered result


quoteCall : (ModuleId -> String) -> Contracts.Prepared -> Model.Answer -> Model.Answer
quoteCall pathOf prepared result =
    let
        one { text, function, range } =
            let
                (Range _ line _ _ _ _) =
                    range
            in
            "`" ++ text ++ "` at " ++ pathOf function.home ++ ":" ++ String.fromInt line
    in
    case Dict.get (typeName result.property) prepared.locations of
        Nothing ->
            result

        Just conditions ->
            { result
                | found = result.found ++ "; condition " ++ (conditions |> List.map one |> String.join "; ")
                , hint =
                    if result.verdict == Model.Proved then
                        result.hint

                    else
                        Dict.get (typeName result.property) prepared.hints |> Maybe.withDefault result.hint
            }


settle : Contracts.Prepared -> Proofs -> List Model.Answer -> Asking (List Model.Answer)
settle prepared proofs answers =
    let
        propagation =
            makePropagation prepared answers

        roundProofs =
            { proofs | summaries = countSummaries propagation }

        before =
            answers
                |> List.map (\result -> ( typeName result.property, result.verdict ))
                |> Dict.fromList

        isNew result =
            result.verdict
                == Model.Proved
                && (case Dict.get (typeName result.property) before of
                        Just earlier ->
                            earlier /= Model.Proved

                        Nothing ->
                            False
                   )
    in
    Asking.all (propagation.answers |> List.map (propagate roundProofs propagation))
        |> Asking.andThen
            (\settled ->
                let
                    found =
                        settled
                            |> List.filter isNew
                            |> List.map (\result -> ( typeName result.property, result ))
                            |> Dict.fromList
                in
                if Dict.isEmpty found then
                    Asking.answered settled

                else
                    let
                        next =
                            answers
                                |> List.map
                                    (\result ->
                                        case Dict.get (typeName result.property) found of
                                            Just replacement ->
                                                replacement

                                            Nothing ->
                                                result
                                    )
                    in
                    settle prepared proofs next
            )


countSummaries : Propagation -> Dict TypeName (List ( Expr, Expr ))
countSummaries propagation =
    let
        one name contracts =
            case tryPick propagation Set.empty [ name ] Dict.empty of
                ( Nothing, _ ) ->
                    Just ( name, contracts |> List.map (\contract -> ( contract.requires, contract.ensures )) )

                _ ->
                    Nothing
    in
    propagation.prepared.contracts
        |> groupByFirst (\contract -> typeName contract.function.name)
        |> List.filterMap (\( name, contracts ) -> one name contracts)
        |> Dict.fromList


isPrimitiveName : GlobalName -> Bool
isPrimitiveName { home, name } =
    String.startsWith "elm/core@" home.package
        && List.member ( home.name, name )
            [ ( [ "Basics" ], "Int" )
            , ( [ "Basics" ], "Float" )
            , ( [ "Basics" ], "Bool" )
            , ( [ "Char" ], "Char" )
            , ( [ "String" ], "String" )
            , ( [ "Basics" ], "Never" )
            ]


opaqueTypes : Set TypeName -> Modules -> Set TypeName
opaqueTypes foreignTypes modules =
    Dict.values modules
        |> List.concatMap
            (\owner ->
                owner.types
                    |> List.filterMap
                        (\definition ->
                            if
                                not (isPrimitiveName definition.name)
                                    && not (List.isEmpty definition.cases)
                                    && List.all
                                        (\( constructor, _ ) ->
                                            not (Set.member constructor.name owner.exports)
                                        )
                                        definition.cases
                            then
                                Just (typeName definition.name)

                            else
                                Nothing
                        )
            )
        |> Set.fromList
        |> Set.union foreignTypes


inputTypes : Set TypeName -> Modules -> Dict TypeName TypeDefinition
inputTypes opaque modules =
    Dict.values modules
        |> List.concatMap .types
        |> List.filter (\definition -> not (Set.member (typeName definition.name) opaque))
        |> List.map (\definition -> ( typeName definition.name, definition ))
        |> Dict.fromList


problemAnswers : Modules -> List Model.Problem -> List Model.Answer
problemAnswers modules problems =
    problems
        |> List.filterMap
            (\problem ->
                case Dict.get (moduleKey problem.definition.name.home) modules of
                    Just owner ->
                        let
                            result =
                                Wording.answer owner problem.definition Model.Unknown Nothing problem.reason
                        in
                        Just { result | hint = problem.hint }

                    Nothing ->
                        Nothing
            )


finish :
    World
    -> Modules
    -> Contracts.Prepared
    -> List Model.Answer
    -> Asking (List Model.Answer)
finish world modules prepared before =
    let
        rules =
            Rules.prepareWith world.isCheck prepared.forced prepared.premises prepared.modules

        opaque =
            opaqueTypes world.foreign prepared.modules

        proofs =
            { definitions = definitionsIn rules.modules
            , types = inputTypes opaque prepared.modules
            , opaque = opaque
            , trusted = world.trusted
            , reviewed = world.reviewed
            , summaries = Dict.empty
            , assumptions = rules.assumptions
            }

        errors =
            problemAnswers modules prepared.problems
    in
    settle prepared proofs before
        |> Asking.map withdrawLemmaProofs
        |> Asking.map
            (\settled ->
                (errors ++ settled)
                    |> List.filter
                        (\result ->
                            not (String.endsWith "/$entry" result.property.name)
                        )
                    |> List.map Wording.finish
                    |> Wording.quoted modules
                    |> List.map (quoteCall world.pathOf prepared)
            )
