module Proof.TypeRules exposing (finish, inputs)

{-| What the type rules say about the rest of the program: consistent rules constrain a type's values, and a result
contract holds when every value comes from arguments or calls that already keep it.
-}

import Checked exposing (GlobalName, ModuleId, Type(..), TypeName, VariableInfo, typeName)
import Core exposing (Definition, Module, TypeDefinition)
import Dict exposing (Dict)
import Proof.Model as Model
import Proof.Rules as Rules
import Proof.Wording as Wording
import Set exposing (Set)
import Types


type alias RuleContext =
    { prepared : Rules.Prepared
    , definitions : Dict TypeName Definition
    , types : Dict TypeName TypeDefinition
    , consistency : Dict String Model.Answer
    , contradictory : Set String
    , uncertain : Set String
    }


type alias Blocker =
    { provider : TypeName, rule : String, verdict : Model.Verdict }


moduleKey : ModuleId -> ( String, List String )
moduleKey home =
    ( home.package, home.name )


qualifiedTypeName : TypeName -> String
qualifiedTypeName ( ( _, moduleName ), name ) =
    String.join "." (moduleName ++ [ name ])


shortName : TypeName -> String
shortName ( _, name ) =
    name


typeNameModule : TypeName -> ( String, List String )
typeNameModule ( home, _ ) =
    home


firstSegment : String -> String
firstSegment text =
    text |> String.split "/" |> List.head |> Maybe.withDefault text


lastSegment : String -> String
lastSegment text =
    text |> String.split "/" |> List.reverse |> List.head |> Maybe.withDefault text


ownerName : TypeName -> TypeName
ownerName ( home, name ) =
    ( home, firstSegment name )


instantiate : List VariableInfo -> List Type -> Type -> Type
instantiate parameters arguments kind =
    if List.isEmpty parameters then
        kind

    else
        let
            found =
                List.map2 (\parameter argument -> ( parameter.id, argument )) parameters arguments
        in
        Types.substitute
            (\number ->
                case List.filter (\( id, _ ) -> id == number) found of
                    ( _, argument ) :: _ ->
                        argument

                    [] ->
                        Checked.Variable number
            )
            kind


bodyType : Definition -> Type
bodyType definition =
    case definition.body of
        Core.Expr kind _ _ ->
            kind


bodySite : Definition -> Int
bodySite definition =
    case definition.body of
        Core.Expr _ site _ ->
            site


definitionsIn : Model.Modules -> Dict TypeName Definition
definitionsIn modules =
    Dict.values modules
        |> List.concatMap
            (\owner ->
                owner.definitions
                    |> List.concatMap Tuple.second
            )
        |> List.map (\definition -> ( typeName definition.name, definition ))
        |> Dict.fromList


typesIn : Model.Modules -> Dict TypeName TypeDefinition
typesIn modules =
    Dict.values modules
        |> List.concatMap .types
        |> List.map (\definition -> ( typeName definition.name, definition ))
        |> Dict.fromList


{-| The Boolean rules that every input of each type assumes.
-}
inputs : List Model.Rule -> Dict String (List Core.Expr)
inputs rules =
    let
        add rule groups =
            let
                key =
                    Model.typeKey rule.target

                entry =
                    case rule.definition.body of
                        Core.Expr kind site _ ->
                            Core.Expr kind site (Core.Global rule.definition.name [])
            in
            case groups of
                [] ->
                    [ ( key, [ entry ] ) ]

                ( found, items ) :: rest ->
                    if found == key then
                        ( found, items ++ [ entry ] ) :: rest

                    else
                        ( found, items ) :: add rule rest
    in
    List.foldl add [] rules |> Dict.fromList


ruleContext : Model.Modules -> Rules.Prepared -> List Model.Answer -> RuleContext
ruleContext modules prepared report =
    let
        consistency =
            report
                |> List.filterMap
                    (\result ->
                        case Dict.get (typeName result.property) prepared.consistency of
                            Just target ->
                                let
                                    status =
                                        if
                                            result.verdict
                                                == Model.Refuted
                                                && not (String.contains "returned False in compiled code" result.found)
                                        then
                                            { result | verdict = Model.Unknown }

                                        else
                                            result
                                in
                                Just ( Model.typeKey target, status )

                            Nothing ->
                                Nothing
                    )
                |> Dict.fromList

        withVerdict wanted =
            consistency
                |> Dict.toList
                |> List.filter (\( _, result ) -> result.verdict == wanted)
                |> List.map Tuple.first
                |> Set.fromList
    in
    { prepared = prepared
    , definitions = definitionsIn prepared.modules
    , types = typesIn modules
    , consistency = consistency
    , contradictory = withVerdict Model.Proved
    , uncertain = withVerdict Model.Unknown
    }


involves : RuleContext -> Set String -> Set String -> Type -> Bool
involves context targets active kind =
    let
        key =
            Model.typeKey kind
    in
    if Set.member key targets then
        True

    else if Set.member key active then
        False

    else
        let
            nextActive =
                Set.insert key active
        in
        case kind of
            Function argument result ->
                involves context targets nextActive argument
                    || involves context targets nextActive result

            Tuple items ->
                List.any (involves context targets nextActive) items

            Record fields _ ->
                Dict.values fields |> List.any (involves context targets nextActive)

            Named name given ->
                case Dict.get (typeName name) context.types of
                    Just definition ->
                        definition.cases
                            |> List.any
                                (\( _, fields ) ->
                                    fields
                                        |> List.any
                                            (instantiate definition.parameters given
                                                >> involves context targets nextActive
                                            )
                                )

                    Nothing ->
                        List.any (involves context targets nextActive) given

            _ ->
                False


unknown : String -> String -> Model.Answer -> Model.Answer
unknown reason hintText result =
    { result
        | verdict = Model.Unknown
        , counterexample = Nothing
        , code = "Q003"
        , found = "unknown: " ++ reason
        , hint = hintText
    }


normalizeObligation : RuleContext -> Type -> Bool -> Model.Answer -> Model.Answer
normalizeObligation context target bounded result =
    case Dict.get (Model.typeKey target) context.consistency of
        Just status ->
            if status.verdict /= Model.Refuted then
                let
                    reason =
                        if status.verdict == Model.Proved then
                            "the type has no values: its rules are contradictory"

                        else
                            "rule consistency is unknown: " ++ status.found
                in
                unknown (reason ++ "; " ++ result.found)
                    "Make the rules jointly satisfiable before relying on them."
                    result

            else if bounded && result.verdict == Model.Proved then
                { result
                    | verdict = Model.Unknown
                    , code = "Q003"
                    , found =
                        "unknown: contract coverage contains bounded lists, recursion or function-valued escapes; "
                            ++ "no complete result contract is established"
                    , hint = "Use a closed nonrecursive data result, or check a bounded step property."
                }

            else
                result

        Nothing ->
            if bounded && result.verdict == Model.Proved then
                { result
                    | verdict = Model.Unknown
                    , code = "Q003"
                    , found =
                        "unknown: contract coverage contains bounded lists, recursion or function-valued escapes; "
                            ++ "no complete result contract is established"
                    , hint = "Use a closed nonrecursive data result, or check a bounded step property."
                }

            else
                result


hasArgument : RuleContext -> Set String -> Definition -> Bool
hasArgument context targets definition =
    not (Set.isEmpty targets)
        && (Types.split (bodyType definition)
                |> Tuple.first
                |> List.any (involves context targets Set.empty)
           )


normalizeArguments : RuleContext -> Model.Answer -> Model.Answer
normalizeArguments context result =
    case Dict.get (typeName result.property) context.definitions of
        Just definition ->
            if hasArgument context context.contradictory definition then
                unknown "an argument type has no values (its rules are contradictory)"
                    "Make the rules jointly satisfiable before relying on them."
                    { result | reason = Nothing }

            else if hasArgument context context.uncertain definition then
                unknown
                    ("argument type rule consistency has no safe compiled witness; " ++ result.found)
                    "Make the type rules jointly satisfiable without faulting before relying on their assumptions."
                    result

            else
                result

        Nothing ->
            result


normalize : RuleContext -> Model.Answer -> Maybe Model.Answer
normalize context result =
    if Dict.member (typeName result.property) context.prepared.consistency then
        Nothing

    else
        case Dict.get (typeName result.property) context.prepared.obligations of
            Just ( target, bounded ) ->
                Just (normalizeObligation context target bounded result)

            Nothing ->
                Just (normalizeArguments context result)


isFunction : Type -> Bool
isFunction kind =
    case kind of
        Function _ _ ->
            True

        _ ->
            False


safeExpression : Set TypeName -> Set TypeName -> Set Int -> Core.Expr -> Bool
safeExpression guarded providers locals (Core.Expr kind _ form) =
    let
        allSafe items =
            List.all (safeExpression guarded providers locals) items

        isProvider name =
            Set.member (typeName name) providers
    in
    case form of
        Core.Local local _ ->
            Set.member local locals && not (isFunction kind)

        Core.Constant _ ->
            True

        Core.Global name _ ->
            isProvider name && not (isFunction kind)

        Core.Constructor constructor _ ->
            constructor.arity == 0 && not (Set.member (typeName constructor.owner) guarded)

        Core.Apply (Core.Expr _ _ headForm) arguments ->
            case headForm of
                Core.Global name _ ->
                    isProvider name && not (isFunction kind) && allSafe arguments

                Core.Constructor constructor _ ->
                    constructor.arity
                        == List.length arguments
                        && not (Set.member (typeName constructor.owner) guarded)
                        && allSafe arguments

                _ ->
                    False

        Core.Tuple items ->
            allSafe items

        Core.ListOf items ->
            allSafe items

        Core.Record fields ->
            fields |> List.map Tuple.second |> allSafe

        Core.If condition whenTrue whenFalse ->
            allSafe [ condition, whenTrue, whenFalse ]

        _ ->
            False


isForwarding : RuleContext -> Set TypeName -> TypeName -> Set TypeName -> Bool
isForwarding context guarded property providers =
    let
        original =
            ownerName property
    in
    case Dict.get original context.definitions of
        Just definition ->
            if not (List.isEmpty definition.quantified) then
                False

            else
                case definition.body of
                    Core.Expr _ _ (Core.Lambda parameters body) ->
                        let
                            locals =
                                parameters |> List.map .local |> Set.fromList
                        in
                        safeExpression guarded providers locals body

                    _ ->
                        safeExpression guarded providers Set.empty definition.body

        Nothing ->
            False


holds : Dict TypeName TypeDefinition -> Type -> Set String -> Type -> Bool
holds types target active kind =
    let
        key =
            Model.typeKey kind
    in
    Model.typeKey kind
        == Model.typeKey target
        || (not (Set.member key active)
                && (let
                        nextActive =
                            Set.insert key active
                    in
                    case kind of
                        Function _ result ->
                            holds types target nextActive result

                        Tuple items ->
                            List.any (holds types target nextActive) items

                        Record fields _ ->
                            Dict.values fields |> List.any (holds types target nextActive)

                        Named name given ->
                            case Dict.get (typeName name) types of
                                Just definition ->
                                    definition.cases
                                        |> List.any
                                            (\( _, fields ) ->
                                                fields
                                                    |> List.any
                                                        (instantiate definition.parameters given
                                                            >> holds types target nextActive
                                                        )
                                            )

                                Nothing ->
                                    List.any (holds types target nextActive) given

                        _ ->
                            False
                   )
           )


hasObligationFor : RuleContext -> Type -> TypeName -> Bool
hasObligationFor context target name =
    context.prepared.obligations
        |> Dict.toList
        |> List.any
            (\( key, ( kind, _ ) ) ->
                typeNameModule key
                    == typeNameModule name
                    && String.startsWith (shortName name ++ "/") (shortName key)
                    && Model.typeKey kind
                    == Model.typeKey target
            )


opaqueHead : Core.Expr -> Bool
opaqueHead (Core.Expr _ _ headForm) =
    case headForm of
        Core.Global _ _ ->
            False

        Core.External _ _ ->
            False

        Core.Constructor _ _ ->
            False

        Core.Lambda _ _ ->
            False

        _ ->
            True


scanTarget :
    RuleContext
    -> GlobalName
    -> Type
    -> TypeName
    -> Set TypeName
    -> Set TypeName
    -> Core.Expr
    -> Maybe (Set TypeName)
scanTarget context guarded target original active providers (Core.Expr kind _ form) =
    let
        children () =
            Core.children form
                |> List.foldl
                    (\child found ->
                        case found of
                            Nothing ->
                                Nothing

                            Just known ->
                                scanTarget context guarded target original active known child
                    )
                    (Just providers)

        isTargetType value =
            Model.typeKey value == Model.typeKey target

        holdsTarget =
            holds context.types target Set.empty

        unless condition value fallback =
            if condition then
                fallback ()

            else
                value
    in
    case form of
        Core.Constructor constructor _ ->
            unless (constructor.owner == guarded) (children ()) (\_ -> Nothing)

        Core.Record _ ->
            unless (isTargetType kind) (children ()) (\_ -> Nothing)

        Core.Update _ _ ->
            unless (isTargetType kind) (children ()) (\_ -> Nothing)

        Core.Apply head _ ->
            unless (opaqueHead head && holdsTarget kind) (children ()) (\_ -> Nothing)

        Core.Local _ _ ->
            unless (isFunction kind && holdsTarget kind) (children ()) (\_ -> Nothing)

        Core.Part _ _ ->
            unless (isFunction kind && holdsTarget kind) (children ()) (\_ -> Nothing)

        Core.Global name _ ->
            scanGlobal context guarded target original active providers name

        _ ->
            children ()


scanGlobal :
    RuleContext
    -> GlobalName
    -> Type
    -> TypeName
    -> Set TypeName
    -> Set TypeName
    -> GlobalName
    -> Maybe (Set TypeName)
scanGlobal context guarded target original active providers name =
    if
        typeName name
            /= original
            && hasObligationFor context target (typeName name)
    then
        Just (Set.insert (typeName name) providers)

    else if typeName name == original then
        Nothing

    else
        case Dict.get (typeName name) context.definitions of
            Just definition ->
                if Set.member (typeName name) active then
                    Just providers

                else
                    scanTarget context
                        guarded
                        target
                        original
                        (Set.insert (typeName name) active)
                        providers
                        definition.body

            Nothing ->
                Just providers


builtOnlyBy : RuleContext -> TypeName -> Maybe (Set TypeName)
builtOnlyBy context property =
    case Dict.get property context.prepared.obligations of
        Just ( Named guarded given, _ ) ->
            let
                target =
                    Named guarded given

                original =
                    ownerName property
            in
            Dict.get original context.definitions
                |> Maybe.andThen
                    (\definition ->
                        scanTarget context
                            guarded
                            target
                            original
                            (Set.singleton original)
                            Set.empty
                            definition.body
                    )

        _ ->
            Nothing


diagnoseUnknown : RuleContext -> Model.Answer -> String -> Model.Answer
diagnoseUnknown context result reason =
    let
        base =
            { result | verdict = Model.Unknown, counterexample = Nothing }

        said =
            reason ++ "; " ++ result.found
    in
    case
        ( Dict.get (moduleKey result.property.home) context.prepared.modules
        , Dict.get (typeName result.property) context.definitions
        )
    of
        ( Just owner, Just definition ) ->
            Wording.diagnostic owner (bodySite definition) result.property.name Model.Unknown said base

        _ ->
            { base
                | code = "Q003"
                , found = "unknown: " ++ said
                , hint = "Simplify the property, add bounds, or check the unsupported dependency separately."
            }


candidateFor : RuleContext -> TypeName -> Model.Answer -> String -> Maybe Model.Answer
candidateFor context property actual reason =
    let
        home =
            typeNameModule property
    in
    case ( Dict.get home context.prepared.modules, Dict.get property context.definitions ) of
        ( Just owner, Just definition ) ->
            let
                made =
                    Wording.answer owner definition Model.Proved Nothing reason
            in
            Just { made | samples = actual.samples, met = actual.met }

        _ ->
            Nothing


applyCandidate : RuleContext -> Model.Answer -> Maybe Model.Answer -> Model.Answer
applyCandidate context actual maybeCandidate =
    case maybeCandidate of
        Just candidate ->
            let
                chosen =
                    normalize context candidate |> Maybe.withDefault actual
            in
            if chosen.verdict == Model.Proved then
                chosen

            else
                actual

        Nothing ->
            actual


forwarding : RuleContext -> Model.Answer -> TypeName -> Set TypeName -> Model.Answer
forwarding context actual property providers =
    let
        names =
            providers |> Set.toList |> List.map qualifiedTypeName |> String.join ", "

        reason =
            "the forwarding expression keeps the type rules by the proved contracts of " ++ names
    in
    applyCandidate context actual (candidateFor context property actual reason)


madeBy : RuleContext -> Model.Answer -> TypeName -> Set TypeName -> Model.Answer
madeBy context actual property providers =
    let
        source =
            if Set.isEmpty providers then
                "its inputs"

            else
                "its inputs and "
                    ++ (providers |> Set.toList |> List.map qualifiedTypeName |> String.join ", ")

        reason =
            "every value it returns of this type comes from " ++ source ++ ", which keep the type rules"
    in
    applyCandidate context actual (candidateFor context property actual reason)


blocked : RuleContext -> Model.Answer -> Maybe Blocker -> Model.Answer
blocked context actual maybeBlocker =
    case maybeBlocker of
        Just blocker ->
            if actual.verdict /= Model.Refuted then
                let
                    reason =
                        if blocker.verdict == Model.Refuted then
                            "relies on "
                                ++ qualifiedTypeName blocker.provider
                                ++ ", which fails rule "
                                ++ blocker.rule
                                ++ ": fix that first"

                        else
                            "holds if "
                                ++ qualifiedTypeName blocker.provider
                                ++ " keeps rule "
                                ++ blocker.rule
                                ++ ", which is unknown"
                in
                diagnoseUnknown context actual reason

            else
                actual

        Nothing ->
            actual


provenanceFor :
    RuleContext
    -> Set TypeName
    -> Dict TypeName Model.Answer
    -> Set TypeName
    -> TypeName
    -> Model.Answer
    -> Dict TypeName ( Model.Answer, Maybe Blocker )
    -> ( Maybe (Set TypeName), Dict TypeName ( Model.Answer, Maybe Blocker ) )
provenanceFor context guarded current active property actual state =
    if actual.verdict == Model.Unknown && not (Set.member property active) then
        case builtOnlyBy context property of
            Just providers ->
                let
                    ( blockers, nextState ) =
                        prerequisites context
                            guarded
                            current
                            (Set.insert property active)
                            property
                            providers
                            state
                in
                if List.isEmpty blockers then
                    ( Just providers, nextState )

                else
                    ( Nothing, nextState )

            Nothing ->
                ( Nothing, state )

    else
        ( Nothing, state )


crossCallsResult :
    RuleContext
    -> Set TypeName
    -> Dict TypeName Model.Answer
    -> Set TypeName
    -> TypeName
    -> Model.Answer
    -> Dict TypeName ( Model.Answer, Maybe Blocker )
    -> ( ( Model.Answer, Maybe Blocker ), Dict TypeName ( Model.Answer, Maybe Blocker ) )
crossCallsResult context guarded current active property actual state =
    let
        providers =
            Dict.get property context.prepared.delegates
                |> Maybe.withDefault Set.empty

        ( blockers, afterPrerequisites ) =
            prerequisites context
                guarded
                current
                (Set.insert property active)
                property
                providers
                state

        maybeBlocker =
            blockers
                |> List.sortBy
                    (\blocker ->
                        if blocker.verdict == Model.Refuted then
                            0

                        else
                            1
                    )
                |> List.head
    in
    case maybeBlocker of
        Nothing ->
            if
                actual.verdict
                    == Model.Unknown
                    && isForwarding context guarded property providers
            then
                ( ( forwarding context actual property providers, Nothing )
                , afterPrerequisites
                )

            else
                ( ( blocked context actual maybeBlocker, maybeBlocker )
                , afterPrerequisites
                )

        Just _ ->
            ( ( blocked context actual maybeBlocker, maybeBlocker )
            , afterPrerequisites
            )


resolve :
    RuleContext
    -> Set TypeName
    -> Dict TypeName Model.Answer
    -> Set TypeName
    -> TypeName
    -> Dict TypeName ( Model.Answer, Maybe Blocker )
    -> ( Maybe ( Model.Answer, Maybe Blocker ), Dict TypeName ( Model.Answer, Maybe Blocker ) )
resolve context guarded current active property state =
    case Dict.get property state of
        Just found ->
            ( Just found, state )

        Nothing ->
            case Dict.get property current of
                Nothing ->
                    ( Nothing, state )

                Just actual ->
                    let
                        activeNow =
                            Set.member property active

                        ( provenance, stateAfterProvenance ) =
                            provenanceFor context guarded current active property actual state

                        ( result, stateAfter ) =
                            if activeNow then
                                ( ( diagnoseUnknown context actual "cyclic result contracts have no established proof"
                                  , Nothing
                                  )
                                , stateAfterProvenance
                                )

                            else
                                case provenance of
                                    Just providers ->
                                        ( ( madeBy context actual property providers, Nothing )
                                        , stateAfterProvenance
                                        )

                                    Nothing ->
                                        if not (Set.member property context.prepared.crossCalls) then
                                            ( ( actual, Nothing ), stateAfterProvenance )

                                        else
                                            crossCallsResult context
                                                guarded
                                                current
                                                active
                                                property
                                                actual
                                                stateAfterProvenance
                    in
                    ( Just result, Dict.insert property result stateAfter )


obligationsOf : Dict TypeName Model.Answer -> TypeName -> List TypeName
obligationsOf current provider =
    Dict.keys current
        |> List.filter
            (\name ->
                typeNameModule name
                    == typeNameModule provider
                    && String.startsWith (shortName provider ++ "/") (shortName name)
            )


resolveObligations :
    RuleContext
    -> Set TypeName
    -> Dict TypeName Model.Answer
    -> Set TypeName
    -> TypeName
    -> List TypeName
    -> Dict TypeName ( Model.Answer, Maybe Blocker )
    -> List Blocker
    -> ( Dict TypeName ( Model.Answer, Maybe Blocker ), List Blocker )
resolveObligations context guarded current active provider obligations state blockers =
    case obligations of
        [] ->
            ( state, blockers )

        obligation :: more ->
            let
                ( status, nextState ) =
                    resolve context guarded current active obligation state
            in
            case status of
                Nothing ->
                    resolveObligations context guarded current active provider more nextState blockers

                Just ( found, cause ) ->
                    if found.verdict /= Model.Proved then
                        let
                            blocker =
                                case cause of
                                    Just reason ->
                                        reason

                                    Nothing ->
                                        { provider = provider
                                        , rule = lastSegment (shortName obligation)
                                        , verdict = found.verdict
                                        }
                        in
                        resolveObligations context
                            guarded
                            current
                            active
                            provider
                            more
                            nextState
                            (blocker :: blockers)

                    else
                        resolveObligations context guarded current active provider more nextState blockers


prerequisites :
    RuleContext
    -> Set TypeName
    -> Dict TypeName Model.Answer
    -> Set TypeName
    -> TypeName
    -> Set TypeName
    -> Dict TypeName ( Model.Answer, Maybe Blocker )
    -> ( List Blocker, Dict TypeName ( Model.Answer, Maybe Blocker ) )
prerequisites context guarded current active property providers state =
    let
        recProviders remaining stateHere blockers =
            case remaining of
                [] ->
                    ( List.reverse blockers, stateHere )

                provider :: rest ->
                    case obligationsOf current provider of
                        [] ->
                            let
                                blocker =
                                    { provider = provider
                                    , rule = lastSegment (shortName property)
                                    , verdict = Model.Unknown
                                    }
                            in
                            recProviders rest stateHere (blocker :: blockers)

                        obligations ->
                            let
                                ( nextState, nextBlockers ) =
                                    resolveObligations context
                                        guarded
                                        current
                                        active
                                        provider
                                        obligations
                                        stateHere
                                        blockers
                            in
                            recProviders rest nextState nextBlockers
    in
    recProviders (Set.toList providers) state []


resolutionFor : RuleContext -> Dict TypeName Model.Answer -> List Model.Answer
resolutionFor context current =
    let
        guarded =
            context.prepared.rules
                |> List.filterMap
                    (\rule ->
                        case rule.target of
                            Named name _ ->
                                Just (typeName name)

                            _ ->
                                Nothing
                    )
                |> Set.fromList

        loop keys state answers =
            case keys of
                [] ->
                    List.reverse answers

                key :: rest ->
                    let
                        ( result, nextState ) =
                            resolve context guarded current Set.empty key state
                    in
                    case result of
                        Just ( answer, _ ) ->
                            loop rest nextState (answer :: answers)

                        Nothing ->
                            loop rest nextState answers
    in
    loop (Dict.keys current) Dict.empty []


contradictions : Model.Modules -> RuleContext -> List Model.Answer
contradictions modules context =
    context.contradictory
        |> Set.toList
        |> List.filterMap
            (\target ->
                let
                    matching =
                        context.prepared.rules
                            |> List.filter (\rule -> Model.typeKey rule.target == target)
                in
                case matching of
                    [] ->
                        Nothing

                    first :: rest ->
                        let
                            names =
                                (first :: rest)
                                    |> List.map (\rule -> rule.definition.name.name)
                                    |> String.join ", "
                        in
                        case Dict.get (moduleKey first.definition.name.home) modules of
                            Just owner ->
                                let
                                    result =
                                        Wording.answer owner
                                            first.definition
                                            Model.Unknown
                                            Nothing
                                            ("contradictory rules: "
                                                ++ names
                                                ++ " cannot all hold for one value"
                                            )
                                in
                                Just
                                    { result
                                        | hint = "Make the rules jointly satisfiable before relying on them."
                                    }

                            Nothing ->
                                Nothing
            )


problemAnswers : Model.Modules -> List Model.Problem -> List Model.Answer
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
    (ModuleId -> Bool)
    -> Model.Modules
    -> Rules.Prepared
    -> List Model.Answer
    -> List Model.Answer
finish _ modules prepared report =
    let
        context =
            ruleContext modules prepared report

        current =
            report
                |> List.filterMap (normalize context)
                |> List.map (\result -> ( typeName result.property, result ))
                |> Dict.fromList

        answers =
            resolutionFor context current

        errors =
            problemAnswers modules prepared.problems
    in
    (contradictions modules context ++ errors ++ answers)
        |> List.map Wording.finish
        |> Wording.quoted modules
