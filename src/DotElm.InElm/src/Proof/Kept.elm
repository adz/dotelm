module Proof.Kept exposing (add)

{-| A payload promise is about normal results, not about whether running the value can fault or finish.
-}

import Checked exposing (Rule(..), Signature, Type(..), TypeName, VariableInfo, typeName)
import Core exposing (Binding(..), Branch(..), Definition, Expr(..), Form(..), Group(..), Parameter)
import Dict exposing (Dict)
import Inlining
import Proof.Asking as Asking exposing (Asking)
import Proof.CallbackInputs as CallbackInputs
import Proof.Handed as Handed
import Proof.Inputs as Inputs
import Proof.Model as Model exposing (Answer, Modules, Outcome(..), Verdict(..))
import Proof.Reaching as Reaching exposing (World)
import Proof.RulePlaces
    exposing
        ( Mark
        , Step(..)
        , below
        , constructorFields
        , flatten
        , kindOf
        , marksAt
        , marksOf
        , payload
        , pieces
        , pull
        , sameMark
        , splitAt
        , spread
        , timesReceived
        )
import Proof.Solver as Solver
import Proof.Wording as Wording
import RecordRules
import Set exposing (Set)
import Syntax exposing (ConditionKind(..))
import Types


{-| `active` are the definitions that are written out here, with what is being shown of each. Where one is used in
itself, that may be taken as shown: what it gives there was finished before.
-}
type alias Frame =
    { parameters : List Parameter
    , bindings : Dict Int Expr
    , surround : Expr -> Expr
    , active : Dict TypeName (List Mark)
    , received : List ( Parameter, List Mark )
    , promises : Promises
    , known : Handed.Known
    , next : Int
    , remaining : Int
    }


{-| The rules of what the function gives that are proved, by the names that `RecordRules` gives them.
-}
type alias Promises =
    Dict TypeName ( Signature, Set String )


type Goal
    = Check { parameters : List Parameter, site : Int, check : Expr, mark : Mark }
    | Asked ( TypeName, Int )


type alias Problem =
    ( Int, String )


type Finding
    = CouldNotCheck Int String
    | FromOutside Int
    | CouldNotFollow Int String
    | HandedOn ( TypeName, Int )
    | SmallInputs Int
    | PossibleFailure Int Mark String


type alias Reply =
    { answer : Answer, asked : List ( TypeName, Int ), escape : Maybe ( TypeName, Int ) }


type alias RuleWords =
    { key : String, subject : String, condition : String, outcome : String, isInside : Bool }


{-| `opened` tells whether a rule can be proved by opening calls, which works for data of any size.
-}
add : World -> Modules -> (Definition -> Asking Bool) -> List Answer -> Asking (List Answer)
add world modules opened ordinary =
    if Dict.values modules |> List.all (.signatures >> Dict.isEmpty) then
        Asking.answered ordinary

    else
        let
            inputs =
                Reaching.inputsOf world modules Dict.empty

            texts =
                Dict.values modules |> List.foldl (.ruleTexts >> Dict.union) Dict.empty

            proved =
                ordinary
                    |> List.filter (\found -> found.verdict == Proved && found.bound == Nothing)
                    |> List.map (.property >> typeName)
                    |> Set.fromList

            promises =
                Dict.values modules |> List.map (promisesOf proved) |> List.foldl Dict.union Dict.empty

            base =
                Model.contextOf inputs.definitions

            context =
                { base
                    | types = inputs.types
                    , opaque = inputs.opaque
                    , trusted = world.trusted
                    , reviewed = world.reviewed
                    , explaining = world.explaining
                }

            arguments =
                argumentRequests context texts known promises

            known =
                Handed.knownOf modules
        in
        modules
            |> Dict.values
            |> List.concatMap
                (\owner ->
                    owner.definitions
                        |> List.concatMap Tuple.second
                        |> List.filterMap (checkDefinition opened context texts promises known arguments owner)
                )
            |> Asking.all
            |> Asking.map (List.concat >> List.append ordinary >> List.sortBy (.property >> typeName))


checkDefinition :
    (Definition -> Asking Bool)
    -> Model.Context
    -> Dict TypeName String
    -> Promises
    -> Handed.Known
    -> ArgumentRequests
    -> Core.Module
    -> Definition
    -> Maybe (Asking (List Answer))
checkDefinition opened context texts promises known arguments owner definition =
    let
        signature =
            Dict.get (typeName definition.name) owner.signatures |> Maybe.withDefault { takes = [], gives = [] }

        frame =
            startFrame context texts promises known signature definition

        report =
            answer opened context texts owner definition

        { owed, lost } =
            Handed.inDefinition known definition

        calls =
            if Dict.isEmpty arguments && List.isEmpty owed then
                []

            else
                callsIn { context = context, texts = texts, report = report, requests = arguments, owed = owed }
                    signature.takes
                    frame
                    definition.body
    in
    case dutiesFor context texts report signature definition frame ++ calls ++ List.map (loose report) lost of
        [] ->
            Nothing

        duties ->
            Just (Asking.all duties |> Asking.map together)


{-| A value such as `lineCodec : Codec Line` is used where nobody can ask what is written with it.
-}
loose : Reporter -> Handed.Use -> Asking Reply
loose report ( ( _, name ), site ) =
    report
        { key = "what " ++ name ++ " is given at " ++ String.fromInt site
        , subject = "value that " ++ name ++ " is given"
        , condition = "its rule"
        , outcome = ""
        , isInside = True
        }
        (Err (CouldNotFollow site name))


promisesOf : Set TypeName -> Core.Module -> Promises
promisesOf proved owner =
    let
        forSignature name signature =
            let
                conditions =
                    List.filter (\condition -> typeName condition.function == name) owner.conditions

                settled condition =
                    let
                        named =
                            condition.function

                        key =
                            typeName { named | name = named.name ++ "/ensures" ++ String.fromInt condition.number }
                    in
                    Set.member key proved

                -- Two places can have one name, as in a `Result Line Line`.
                ( kept, open ) =
                    conditions
                        |> List.filter (\condition -> condition.kind == Ensures && condition.isFromName)
                        |> List.partition settled
                        |> Tuple.mapBoth names names

                names =
                    List.map .text >> Set.fromList
            in
            ( signature
            , if List.any (\condition -> condition.kind == Requires && not condition.isFromName) conditions then
                Set.empty

              else
                Set.diff kept open
            )
    in
    Dict.map forSignature owner.signatures


together : List Reply -> List Answer
together replies =
    let
        hasRefusal =
            List.any (.answer >> .verdict >> (==) Refused) replies

        -- Following a result can check an application that the source only passes on as a function.
        checked =
            List.concatMap .asked replies |> Set.fromList

        -- One mistake can break a rule on several ways to it, and is told once.
        isTold found =
            List.any
                (\other -> found.verdict == Refused && other.place == found.place && other.found == found.found)

        once found kept =
            if isTold found kept then
                kept

            else
                found :: kept
    in
    replies
        |> List.filter (\reply -> not hasRefusal || reply.answer.verdict /= Proved)
        |> List.filter (\reply -> Maybe.map (\key -> not (Set.member key checked)) reply.escape /= Just False)
        |> List.map .answer
        |> List.foldl once []
        |> List.reverse


startFrame :
    Model.Context
    -> Dict TypeName String
    -> Promises
    -> Handed.Known
    -> Signature
    -> Definition
    -> Frame
startFrame context texts promises known signature definition =
    let
        shown =
            if List.isEmpty signature.takes then
                requestsOf context texts "result" (kindOf definition.body) signature.gives
                    |> List.map Tuple.first
                    |> List.filter follows
                    |> List.map .mark

            else
                []
    in
    { parameters = []
    , bindings = Dict.empty
    , surround = identity
    , received = []
    , promises = promises
    , known = known
    , active = Dict.singleton (typeName definition.name) shown
    , next = Inlining.highest definition.body 0 + 1
    , remaining = 64
    }


dutiesFor : Model.Context -> Dict TypeName String -> Reporter -> Signature -> Definition -> Frame -> List (Asking Reply)
dutiesFor context texts report signature definition frame =
    let
        (Expr kind site _) =
            definition.body

        ( arguments, result ) =
            splitAt (List.length signature.takes) kind

        complete mark =
            { mark | path = List.repeat (List.length arguments) Returned ++ mark.path }

        requests =
            requestsOf context texts "result" result signature.gives
                |> List.filter (Tuple.first >> .mark >> isAskedOfUsers >> not)

        -- Whoever uses the value is asked for what it is given.
        isAskedOfUsers mark =
            isGivenOn mark && Handed.isNamed frame.known (typeName definition.name)

        siblings =
            requests |> List.filter (Tuple.first >> follows) |> List.map (Tuple.first >> .mark >> complete)

        check ( found, phrasing ) =
            let
                wanted =
                    complete found.mark

                marks =
                    List.map (\other -> { other | wanted = sameMark wanted other }) siblings
                        ++ List.map (\mark -> { mark | wanted = False }) (marksOf signature.takes)
            in
            if follows found then
                push context frame marks definition.body
                    |> Result.mapError (\( place, detail ) -> CouldNotCheck place detail)
                    |> report phrasing

            else
                report phrasing (Err (blocked site found))
    in
    List.map check requests


type alias ArgumentRequests =
    Dict TypeName (List ( Int, ( Missing, RuleWords ) ))


argumentRequests : Model.Context -> Dict TypeName String -> Handed.Known -> Promises -> ArgumentRequests
argumentRequests context texts known promises =
    let
        forDefinition name ( signature, _ ) =
            case Dict.get name context.definitions of
                Just definition ->
                    let
                        request index ( kind, rules ) =
                            requestsOf context
                                texts
                                ("argument " ++ String.fromInt (index + 1) ++ " of " ++ definition.name.name)
                                kind
                                rules
                                |> List.filter (Tuple.first >> .mark >> isAskedByTaker index >> not)
                                |> List.map (Tuple.pair index)

                        -- The function asks itself for what it gives to a function that it is given.
                        isAskedByTaker index mark =
                            isGivenOn mark && Handed.keeps known name index

                        kinds =
                            splitAt (List.length signature.takes) (kindOf definition.body) |> Tuple.first
                    in
                    List.map2 Tuple.pair kinds signature.takes |> List.indexedMap request |> List.concat

                Nothing ->
                    []
    in
    Dict.map forDefinition promises |> Dict.filter (\_ requests -> not (List.isEmpty requests))


type alias Reporter =
    RuleWords -> Result Finding (List Goal) -> Asking Reply


{-| `requests` are asked at each call of a function. `owed` is asked at one call only, for a function that is handed on
there.
-}
type alias Calls =
    { context : Model.Context
    , texts : Dict TypeName String
    , report : Reporter
    , requests : ArgumentRequests
    , owed : List Handed.Owed
    }


callsIn : Calls -> List (List Rule) -> Frame -> Expr -> List (Asking Reply)
callsIn calls =
    overCalls
        (\frame (Expr _ place form) arguments ->
            let
                owed =
                    calls.owed
                        |> List.filter (.call >> (==) place)
                        |> List.filterMap (askOwed calls frame arguments)
            in
            case form of
                Global name _ ->
                    (Dict.get (typeName name) calls.requests
                        |> Maybe.withDefault []
                        |> List.map (askArgument calls.context calls.report frame arguments ( typeName name, place ))
                    )
                        ++ owed

                _ ->
                    owed
        )


{-| What `ask` finds at each use of a name, with what it is given there and all that holds at that place.
-}
overCalls : (Frame -> Expr -> List Expr -> List found) -> List (List Rule) -> Frame -> Expr -> List found
overCalls ask taking frame ((Expr _ site form) as value) =
    let
        walk =
            overCalls ask

        under guard =
            walk taking { frame | surround = frame.surround << guard }

        used name arguments =
            ask frame name arguments ++ List.concatMap (walk [] frame) arguments
    in
    case form of
        Lambda parameters body ->
            let
                received =
                    List.map2 (\parameter -> List.concatMap (marksAt []) >> Tuple.pair parameter) parameters taking
            in
            walk (List.drop (List.length parameters) taking)
                { frame | parameters = frame.parameters ++ parameters, received = received ++ frame.received }
                body

        If test yes no ->
            walk [] frame test
                ++ under (\check -> boolean site (If test check (truth site))) yes
                ++ under (\check -> boolean site (If test (truth site) check)) no

        Match subject tree branches ->
            let
                branch index (Branch _ body) =
                    under (\check -> boolean site (Match subject tree (checkedBranches site index check branches))) body
            in
            walk [] frame subject ++ List.concat (List.indexedMap branch branches)

        Let ((Group _ bindings) as group) body ->
            let
                inside =
                    withinLet site group frame
            in
            List.concatMap (\(Binding _ _ _ bound) -> walk [] inside bound) bindings ++ walk taking inside body

        _ ->
            case flatten value [] of
                ( (Expr _ _ (Global _ _)) as name, arguments ) ->
                    used name arguments

                ( (Expr _ _ (Local _ _)) as name, arguments ) ->
                    used name arguments

                _ ->
                    List.concatMap (walk [] frame) (Core.children form)


askArgument :
    Model.Context
    -> Reporter
    -> Frame
    -> List Expr
    -> ( TypeName, Int )
    -> ( Int, ( Missing, RuleWords ) )
    -> Asking Reply
askArgument context report frame arguments use ( index, ( found, phrasing ) ) =
    report phrasing <|
        case List.head (List.drop index arguments) of
            Nothing ->
                Err (HandedOn use)

            Just argument ->
                if follows found then
                    push context frame [ found.mark ] argument
                        |> Result.mapError (\( step, detail ) -> CouldNotCheck step detail)

                else
                    Err (blocked (siteOf argument) found)


{-| Whether what a handed function will be given keeps its rule. That it only gets this is true when the functions that
it goes through treat all types alike.
-}
askOwed : Calls -> Frame -> List Expr -> Handed.Owed -> Maybe (Asking Reply)
askOwed { context, texts, report } frame arguments { use, call, argument, mark, through } =
    let
        ( ( _, handed ), _ ) =
            use

        bodies =
            through |> List.filterMap (\name -> Dict.get name context.definitions |> Maybe.map .body)

        ask given =
            let
                label =
                    RecordRules.meant ("what " ++ handed ++ " is given") mark.rule

                key =
                    label.name mark.number ++ " of " ++ label.place
            in
            audit context call bodies Set.empty 512
                |> Result.andThen (\_ -> push context frame [ mark ] given)
                |> Result.mapError (\( place, detail ) -> CouldNotCheck place detail)
                |> report (words context texts (kindOf given) key mark)
    in
    List.drop argument arguments |> List.head |> Maybe.map ask


requestsOf : Model.Context -> Dict TypeName String -> String -> Type -> List Rule -> List ( Missing, RuleWords )
requestsOf context texts position subject rules =
    let
        request rule =
            let
                label =
                    RecordRules.meant position rule

                one number =
                    missing context { known = Set.empty, checkingCases = False } False subject rule number
                        |> Maybe.map (\found -> { found | isOfFlags = isOfFlags subject found.mark.path })
                        |> Maybe.map
                            (\found ->
                                let
                                    key =
                                        label.name number ++ " of " ++ label.place ++ route found.mark.path
                                in
                                ( found, words context texts subject key found.mark )
                            )
            in
            List.range 1 label.count |> List.filterMap one
    in
    List.concatMap request rules


isGivenOn : Mark -> Bool
isGivenOn mark =
    modBy 2 (timesReceived mark) == 1


follows : Missing -> Bool
follows found =
    not found.isInCase && not found.isOfFlags && not (List.member Received found.mark.path)


blocked : Int -> Missing -> Finding
blocked site found =
    if found.isOfFlags then
        FromOutside site

    else if List.member Received found.mark.path then
        CouldNotCheck site "the proof cannot follow this rule through an argument of a function value"

    else
        CouldNotCheck site "the proof cannot follow this rule through a case of the type"


{-| `isOfFlags` is for what a program is given when it starts.
-}
type alias Missing =
    { mark : Mark, isInCase : Bool, isOfFlags : Bool }


type alias Visited =
    { known : Set ( String, TypeName ), checkingCases : Bool }


missing : Model.Context -> Visited -> Bool -> Type -> Rule -> Int -> Maybe Missing
missing context seen isOpaque kind rule number =
    let
        mark =
            payload [] rule number

        cannotLook =
            isOpaque || RecordRules.keeps 0 number rule (Expr kind 0 (Local 0 [])) 1 == Nothing
    in
    case mark.rule of
        Holds _ _ ->
            if cannotLook then
                Just { mark = mark, isInCase = False, isOfFlags = False }

            else
                Nothing

        Inside name ->
            let
                -- Reaching the same type again through an opaque value may hide new parts.
                key =
                    ( if cannotLook then
                        "opaque"

                      else
                        "visible"
                    , typeName name
                    )

                next =
                    { seen | known = Set.insert key seen.known }
            in
            if Set.member key seen.known then
                Nothing

            else
                case ( atSteps mark.path kind, Dict.get (typeName name) context.types ) of
                    ( Just (Named _ arguments), Just info ) ->
                        if
                            cannotLook
                                && not seen.checkingCases
                                && List.isEmpty arguments
                                && missingInCases context
                                    { known = Set.singleton ( "visible", typeName name ), checkingCases = True }
                                    False
                                    arguments
                                    info
                                == Nothing
                        then
                            Just { mark = mark, isInCase = False, isOfFlags = False }

                        else
                            missingInCases context next cannotLook arguments info
                                |> Maybe.map (\found -> { found | isInCase = True })

                    _ ->
                        if cannotLook then
                            Just { mark = mark, isInCase = True, isOfFlags = False }

                        else
                            Nothing

        _ ->
            Nothing


missingInCases : Model.Context -> Visited -> Bool -> List Type -> Core.TypeDefinition -> Maybe Missing
missingInCases context seen isOpaque arguments info =
    let
        inCase ( _, fields ) rules =
            let
                find rule =
                    case rule of
                        InItem index inner ->
                            fields
                                |> List.drop index
                                |> List.head
                                |> Maybe.map (Types.instantiate info.parameters arguments)
                                |> Maybe.andThen (\part -> missing context seen isOpaque part inner 1)

                        _ ->
                            Nothing
            in
            List.filterMap find rules |> List.head
    in
    List.map2 inCase info.cases info.partRules |> List.filterMap identity |> List.head


atSteps : List Step -> Type -> Maybe Type
atSteps steps kind =
    case steps of
        [] ->
            Just kind

        first :: rest ->
            pieces kind
                |> List.filter (Tuple.first >> (==) first)
                |> List.head
                |> Maybe.andThen (Tuple.second >> atSteps rest)


{-| Whether the way goes through the first argument of `Program`.
-}
isOfFlags : Type -> List Step -> Bool
isOfFlags kind path =
    case ( path, kind ) of
        ( (Argument 0) :: _, Named { home, name } _ ) ->
            (name == "Program" && home.name == [ "Platform" ]) || isOfFlagsWithin kind path

        _ ->
            isOfFlagsWithin kind path


isOfFlagsWithin : Type -> List Step -> Bool
isOfFlagsWithin kind path =
    case path of
        [] ->
            False

        first :: rest ->
            atSteps [ first ] kind |> Maybe.map (\part -> isOfFlags part rest) |> Maybe.withDefault False


route : List Step -> String
route steps =
    steps
        |> List.filterMap
            (\step ->
                case step of
                    Argument index ->
                        Just ("type argument " ++ String.fromInt (index + 1))

                    _ ->
                        Nothing
            )
        |> List.map ((++) ", ")
        |> String.concat


words : Model.Context -> Dict TypeName String -> Type -> String -> Mark -> RuleWords
words context texts kind key mark =
    case mark.rule of
        Holds name _ ->
            { key = key
            , subject = name.name
            , condition = writtenRule texts name mark.number
            , outcome = outcomeAt context kind mark.path
            , isInside = False
            }

        Inside name ->
            { key = key, subject = name.name, condition = "the rules of what it holds", outcome = "", isInside = True }

        _ ->
            { key = key, subject = "this type", condition = "its rule", outcome = "", isInside = False }


writtenRule : Dict TypeName String -> Checked.GlobalName -> Int -> String
writtenRule texts name number =
    let
        label =
            name.name ++ ".invariant" ++ String.fromInt number

        text =
            Dict.get (typeName { name | name = "$rule/" ++ label }) texts |> Maybe.withDefault label
    in
    "`" ++ text ++ "`"


outcomeAt : Model.Context -> Type -> List Step -> String
outcomeAt context kind path =
    let
        role =
            case ( kind, List.head path ) of
                ( Named name _, Just (Argument index) ) ->
                    Dict.get (typeName name) context.types
                        |> Maybe.andThen (.parameterNames >> List.drop index >> List.head)

                _ ->
                    Nothing
    in
    case ( role, path ) of
        ( Just "err", _ ) ->
            " as its error"

        ( Just "error", _ ) ->
            " as its error"

        ( Just "ok", _ ) ->
            " as its result"

        ( Just "result", _ ) ->
            " as its result"

        ( _, first :: rest ) ->
            atSteps [ first ] kind |> Maybe.map (\part -> outcomeAt context part rest) |> Maybe.withDefault ""

        _ ->
            ""


answer :
    (Definition -> Asking Bool)
    -> Model.Context
    -> Dict TypeName String
    -> Core.Module
    -> Definition
    -> RuleWords
    -> Result Finding (List Goal)
    -> Asking Reply
answer opened context texts owner definition rule duties =
    let
        name =
            definition.name

        start =
            { definition | name = { name | name = name.name ++ "/" ++ rule.key } }

        keeps =
            if rule.isInside then
                "each " ++ rule.subject ++ " keeps " ++ rule.condition

            else
                rule.condition ++ " holds for each " ++ rule.subject ++ rule.outcome

        say =
            sayRule owner start keeps

        failed finding =
            { answer = refusal texts rule name.name say finding, asked = [], escape = Nothing }

        passed checked =
            { answer =
                say Proved
                    "Q001"
                    (siteOf definition.body)
                    (name.name ++ " shows that " ++ keeps)
                    "Keep this rule when changing how the value is made."
            , asked = checked
            , escape = Nothing
            }
    in
    case duties of
        Err ((HandedOn use) as finding) ->
            let
                reply =
                    failed finding
            in
            Asking.answered { reply | escape = Just use }

        Err finding ->
            Asking.answered (failed finding)

        Ok goals ->
            let
                collect goal ( questions, uses ) =
                    case goal of
                        Check check ->
                            ( solve opened context start check :: questions, uses )

                        Asked use ->
                            ( questions, use :: uses )

                ( pending, checked ) =
                    List.foldr collect ( [], [] ) goals

                finish =
                    List.filterMap identity >> List.head >> Maybe.map failed >> Maybe.withDefault (passed checked)
            in
            Asking.all pending |> Asking.map finish


sayRule : Core.Module -> Definition -> String -> Verdict -> String -> Int -> String -> String -> Answer
sayRule owner definition expected verdict code site detail hint =
    let
        said =
            Wording.answer owner definition verdict Nothing detail
    in
    { said
        | code = code
        , expected = expected
        , found = detail
        , hint = hint
        , place = Model.placeOf owner site
    }


refusal :
    Dict TypeName String
    -> RuleWords
    -> String
    -> (Verdict -> String -> Int -> String -> String -> Answer)
    -> Finding
    -> Answer
refusal texts rule name say finding =
    let
        proves =
            if rule.isInside then
                " gives only " ++ rule.subject ++ " values that keep " ++ rule.condition

            else
                " gives only values that keep " ++ rule.condition ++ " for " ++ rule.subject ++ rule.outcome

        unchecked site detail =
            say Refused "Q006" site ("nothing shows that " ++ name ++ proves ++ ": " ++ detail ++ ".")
    in
    case finding of
        CouldNotCheck site detail ->
            unchecked site
                detail
                "Make the value in a separate step, test the rule there, and handle the case where it fails."

        CouldNotFollow site value ->
            say Refused
                "Q006"
                site
                ("nothing checks what " ++ value ++ " is given, because the proof cannot follow it from here.")
                "Use it directly, or name the type with the rule in the signature of what takes or gives it."

        FromOutside site ->
            unchecked site "the flags of a program come from outside" Wording.flagsHint

        SmallInputs site ->
            unchecked site
                "the check can only cover small inputs here"
                "If this is a lambda, give the function a name and a signature so it can be proved on its own."

        HandedOn ( ( _, callee ), site ) ->
            say Unknown
                "Q006"
                site
                (callee ++ " is passed on here; its argument rule " ++ rule.condition ++ " was not checked")
                "Call the function directly with a value that keeps the rule."

        PossibleFailure site mark witness ->
            let
                broken =
                    if rule.isInside then
                        name
                            ++ " can make a "
                            ++ rule.subject
                            ++ " that breaks a rule of what it holds"
                            ++ (case mark.rule of
                                    Holds target _ ->
                                        ": " ++ writtenRule texts target mark.number

                                    _ ->
                                        ""
                               )

                    else
                        name
                            ++ " can break the rule "
                            ++ rule.condition
                            ++ " at this step when making a "
                            ++ rule.subject
                            ++ rule.outcome
            in
            say Refused
                "Q002"
                site
                (broken ++ witness ++ ".")
                ("Test the value before using it as a " ++ rule.subject ++ ", and give a different result otherwise.")


solve :
    (Definition -> Asking Bool)
    -> Model.Context
    -> Definition
    -> { parameters : List Parameter, site : Int, check : Expr, mark : Mark }
    -> Asking (Maybe Finding)
solve opened context definition { parameters, site, check, mark } =
    let
        used =
            locals check

        named =
            List.filter (\parameter -> Set.member parameter.local used) parameters

        question =
            { definition | quantified = [], body = lambda site named check }

        unknown detail =
            Just (CouldNotCheck site detail)

        openedOr finding =
            opened question
                |> Asking.map
                    (\isProved ->
                        if isProved then
                            Nothing

                        else
                            finding
                    )
    in
    case Inputs.make context.types (List.map .kind named) of
        Ok plan ->
            if plan.isBounded then
                openedOr (Just (SmallInputs site))

            else
                Solver.solve { milliseconds = 2000, asksTwice = True } context question plan
                    |> Asking.map
                        (\outcome ->
                            case outcome of
                                Valid ->
                                    Nothing

                                Counterexample values _ ->
                                    let
                                        given parameter shape =
                                            if parameter.name == "_" then
                                                Nothing

                                            else
                                                let
                                                    givenValue =
                                                        Inputs.show { plan | arguments = [ shape ] } values
                                                in
                                                Just (parameter.name ++ " = " ++ givenValue)

                                        witness =
                                            case List.map2 given named plan.arguments |> List.filterMap identity of
                                                [] ->
                                                    ""

                                                shown ->
                                                    ", for example with " ++ String.join ", " shown
                                    in
                                    Just (PossibleFailure site mark witness)

                                Doubtful _ _ _ reason ->
                                    unknown (Wording.reasonText reason)

                                Incomplete _ _ reason ->
                                    case reason of
                                        Model.FunctionModelUnconfirmed ->
                                            unknown "the rule cannot be followed through this function"

                                        _ ->
                                            unknown (Wording.reasonText reason)
                        )

        Err reason ->
            openedOr (unknown reason)


locals : Expr -> Set Int
locals (Expr _ _ form) =
    case form of
        Local local _ ->
            Set.singleton local

        _ ->
            Core.children form |> List.foldl (locals >> Set.union) Set.empty


push : Model.Context -> Frame -> List Mark -> Expr -> Result Problem (List Goal)
push context frame marks ((Expr kind site form) as value) =
    let
        next =
            { frame | remaining = frame.remaining - 1 }

        under wrap =
            push context { next | surround = next.surround << wrap } marks
    in
    if not (List.any .wanted marks) then
        Ok []

    else if frame.remaining <= 0 then
        Err ( site, "the proof had to follow too many steps" )

    else
        case form of
            If test yes no ->
                combine
                    [ under (\check -> boolean site (If test check (truth site))) yes
                    , under (\check -> boolean site (If test (truth site) check)) no
                    ]

            Match subject tree branches ->
                let
                    branch selected (Branch _ body) =
                        under
                            (\check -> boolean site (Match subject tree (checkedBranches site selected check branches)))
                            body
                in
                List.indexedMap branch branches |> combine

            Let ((Group False _) as group) body ->
                push context (withinLet site group next) marks body

            _ ->
                case kind of
                    Function input _ ->
                        function context next input marks value

                    _ ->
                        output context next marks value


withinLet : Int -> Group -> Frame -> Frame
withinLet site ((Group recursive bindings) as group) frame =
    let
        bind (Binding local _ variables bound) =
            if not recursive && List.isEmpty variables then
                Just ( local, bound )

            else
                Nothing
    in
    { frame
        | bindings = Dict.union (Dict.fromList (List.filterMap bind bindings)) frame.bindings
        , surround = frame.surround << usedBindings site group
    }


usedBindings : Int -> Group -> Expr -> Expr
usedBindings site ((Group recursive bindings) as group) check =
    let
        include ((Binding local _ _ bound) as binding) ( dependencies, kept ) =
            if Set.member local dependencies then
                ( Set.union dependencies (locals bound), binding :: kept )

            else
                ( dependencies, kept )

        needed =
            locals check
    in
    -- Only successful payloads are checked, so evaluating an unused binding is not part of the question.
    if recursive && List.any (\(Binding local _ _ _) -> Set.member local needed) bindings then
        boolean site (Let group check)

    else
        case List.foldr include ( needed, [] ) bindings |> Tuple.second of
            [] ->
                check

            kept ->
                boolean site (Let (Group False kept) check)


checkedBranches : Int -> Int -> Expr -> List Branch -> List Branch
checkedBranches site selected check branches =
    branches
        |> List.indexedMap
            (\index (Branch parameters _) ->
                Branch parameters
                    (if index == selected then
                        check

                     else
                        truth site
                    )
            )


function : Model.Context -> Frame -> Type -> List Mark -> Expr -> Result Problem (List Goal)
function context frame input marks value =
    let
        site =
            siteOf value

        ( Expr _ _ head, applied ) =
            flatten value []

        name =
            case head of
                Lambda parameters _ ->
                    parameters |> List.drop (List.length applied) |> List.head |> Maybe.map .name

                _ ->
                    Nothing

        parameter =
            { local = frame.next, name = Maybe.withDefault "argument" name, kind = input }

        argument =
            Expr input site (Local parameter.local [])

        outputMarks =
            below Returned marks

        -- What the function gives to a function that it is given is for this one to keep.
        ( owed, given ) =
            below Received marks |> List.partition (\mark -> mark.wanted && timesReceived mark > 0)

        result =
            push context
                { frame
                    | parameters = frame.parameters ++ [ parameter ]
                    , received = ( parameter, given ) :: frame.received
                    , next = frame.next + 1
                }
                outputMarks
                (apply site value [ argument ])
    in
    if List.length outputMarks + List.length (below Received marks) /= List.length marks then
        Err ( site, "the rule cannot be followed through this function" )

    else if List.isEmpty owed then
        result

    else
        combine [ handingOn context { frame | remaining = frame.remaining - 1 } marks owed value, result ]


{-| `owed` are the rules of what a function gives to its first argument, as `line` is in `\next -> next line`. Each
call of that argument is asked for them.
-}
handingOn : Model.Context -> Frame -> List Mark -> List Mark -> Expr -> Result Problem (List Goal)
handingOn context frame marks owed value =
    let
        ( Expr _ site head, applied ) =
            flatten value []

        lost =
            Err ( site, "the proof cannot follow what this function gives to the function that it is given" )

        receivedBy index parameter =
            ( parameter
            , List.range 1 index
                |> List.foldl (\_ -> below Returned) marks
                |> below Received
                |> List.filter (\mark -> not (List.member mark owed))
            )

        atArgument index mark =
            case mark.path of
                Returned :: rest ->
                    atArgument (index + 1) { mark | path = rest }

                Received :: rest ->
                    Just ( index, { mark | path = rest } )

                _ ->
                    Nothing

        givenTo name place inside arguments ( index, mark ) =
            case List.drop index arguments of
                argument :: _ ->
                    push context inside [ mark ] argument

                [] ->
                    Err ( place, "the proof cannot follow " ++ name ++ " when it is passed on" )
    in
    case head of
        Lambda parameters body ->
            let
                bound =
                    List.map2 (\parameter -> Binding parameter.local parameter.name []) parameters applied

                left =
                    List.drop (List.length applied) parameters

                inside =
                    withinLet site (Group False bound) frame

                asked =
                    List.filterMap (atArgument 0) owed

                ask first within (Expr _ place form) arguments =
                    case form of
                        Local local _ ->
                            if local == first.local then
                                List.map (givenTo first.name place within arguments) asked

                            else
                                []

                        _ ->
                            []
            in
            case left of
                first :: _ ->
                    if List.length asked == List.length owed && List.length applied < List.length parameters then
                        overCalls (ask first)
                            []
                            { inside | received = List.indexedMap receivedBy left ++ inside.received }
                            (lambda site left body)
                            |> combine

                    else
                        lost

                [] ->
                    lost

        Global name types ->
            case Dict.get (typeName name) context.definitions of
                Just definition ->
                    owed
                        |> List.map (\mark -> { mark | path = Received :: mark.path })
                        |> (\all -> global context frame all site applied types definition)

                Nothing ->
                    lost

        _ ->
            lost


output : Model.Context -> Frame -> List Mark -> Expr -> Result Problem (List Goal)
output context frame marks ((Expr _ _ form) as value) =
    let
        leaf relevant =
            List.filter .wanted relevant |> List.map (predicate context frame value) |> combine

        parts relevant step values =
            values |> List.map (\( key, part ) -> push context frame (below (step key) relevant) part) |> combine

        descend relevant =
            if not (List.any .wanted relevant) then
                Ok []

            else
                case form of
                    ListOf items ->
                        List.map (push context frame (below (Argument 0) relevant)) items |> combine

                    Core.Tuple items ->
                        parts relevant Item (List.indexedMap Tuple.pair items)

                    Core.Record fields ->
                        parts relevant Field fields

                    _ ->
                        called context frame relevant value (leaf relevant)

        canBeAsked mark =
            keeping context value mark frame.next /= Nothing

        inPlace pending =
            let
                -- The predicate checks the finished value, not the inputs used to make it.
                ( immediate, nested ) =
                    List.partition (\mark -> List.isEmpty mark.path && not (openCase value mark)) pending
            in
            combine [ leaf immediate, descend nested ]

        -- What can't be asked of the part itself is asked of the value that it is taken from.
        ofTarget target step pending =
            let
                ( here, hidden ) =
                    List.partition canBeAsked pending
            in
            combine
                [ leaf here
                , push context frame (List.map (\mark -> { mark | path = step :: mark.path }) hidden) target
                ]

        follow pending =
            case form of
                Local local [] ->
                    Dict.get local frame.bindings
                        |> Maybe.map (push context frame pending)
                        |> Maybe.withDefault (leaf pending)

                Part target (Core.Label label) ->
                    ofTarget target (Field label) pending

                Part target (Core.Item index) ->
                    ofTarget target (Item index) pending

                Core.Update target fields ->
                    let
                        ( here, hidden ) =
                            List.partition canBeAsked pending

                        isLeft { path } =
                            not (List.any (\( label, _ ) -> List.head path == Just (Field label)) fields)
                    in
                    combine
                        [ inPlace here
                        , parts hidden Field fields
                        , push context frame (List.filter isLeft hidden) target
                        ]

                _ ->
                    inPlace pending
    in
    promising context frame marks value follow


type alias Follow =
    List Mark -> Result Problem (List Goal)


promising : Model.Context -> Frame -> List Mark -> Expr -> Follow -> Result Problem (List Goal)
promising context frame marks value follow =
    let
        ( Expr _ site form, arguments ) =
            flatten value []

        using name ( signature, proved ) =
            let
                isProved mark rule =
                    let
                        label =
                            RecordRules.meant "result" rule
                    in
                    sameMark mark (payload [] rule mark.number)
                        && Set.member (label.name mark.number ++ " of " ++ label.place) proved

                covers mark =
                    List.any (isProved mark) signature.gives
                        && keeping context value mark frame.next
                        /= Nothing

                asked argument rules =
                    push context frame (List.concatMap (marksAt []) rules) argument
            in
            if List.length arguments == List.length signature.takes then
                let
                    -- A rule proved of the result is not a fact about a value used to make it.
                    pending =
                        List.filter (not << covers) marks
                in
                combine (List.map2 asked arguments signature.takes)
                    |> Result.andThen
                        (\goals -> follow pending |> Result.map ((++) (Asked ( name, site ) :: goals)))

            else
                follow marks
    in
    case form of
        Global name _ ->
            case Dict.get (typeName name) frame.promises of
                Just promise ->
                    using (typeName name) promise

                Nothing ->
                    follow marks

        _ ->
            follow marks


called : Model.Context -> Frame -> List Mark -> Expr -> Result Problem (List Goal) -> Result Problem (List Goal)
called context frame marks value otherwise =
    let
        ( Expr _ site form, arguments ) =
            flatten value []
    in
    case form of
        Global name types ->
            case Dict.get (typeName name) context.definitions of
                Just definition ->
                    global context frame marks (siteOf value) arguments types definition

                Nothing ->
                    Err ( site, "no definition of " ++ name.name )

        Constructor constructor _ ->
            case Dict.get (typeName constructor.owner) context.types of
                Just kind ->
                    constructorFields kind constructor.index marks
                        |> Maybe.map
                            (\parts ->
                                if List.length parts == List.length arguments then
                                    List.map2 (push context frame) parts arguments |> combine

                                else
                                    otherwise
                            )
                        |> Maybe.withDefault otherwise

                Nothing ->
                    otherwise

        Lambda parameters body ->
            let
                bind parameter argument =
                    Binding parameter.local parameter.name [] argument

                bindings =
                    List.map2 bind parameters arguments

                rest =
                    lambda site (List.drop (List.length arguments) parameters) body

                result =
                    apply site rest (List.drop (List.length parameters) arguments)
            in
            push context frame marks (Expr (kindOf value) site (Let (Group False bindings) result))

        External view _ ->
            Err ( site, "nothing checked what " ++ view ++ " gives" )

        _ ->
            otherwise


openCase : Expr -> Mark -> Bool
openCase value mark =
    case mark.rule of
        Inside name ->
            case flatten value [] of
                ( Expr _ _ (Constructor constructor _), arguments ) ->
                    constructor.owner == name && List.length arguments == constructor.arity

                ( Expr _ _ (Lambda _ _), _ :: _ ) ->
                    True

                _ ->
                    False

        _ ->
            False


global :
    Model.Context
    -> Frame
    -> List Mark
    -> Int
    -> List Expr
    -> List Type
    -> Definition
    -> Result Problem (List Goal)
global context frame marks site arguments types definition =
    let
        ( taken, left ) =
            splitAt (List.length arguments) (kindOf definition.body)

        assignments =
            List.filterMap (pull definition.quantified left) marks

        requirements kind =
            List.concatMap (spread kind) assignments

        more kind argument =
            CallbackInputs.needed context frame.known argument (requirements kind)
                |> List.filterMap (pull definition.quantified kind)
                |> List.filter isAskedHere

        -- What comes from elsewhere is not asked of an argument.
        isAskedHere assignment =
            spread left assignment |> List.all (\mark -> modBy 2 (timesReceived mark) == 0)

        all =
            assignments ++ List.concat (List.map2 more taken arguments)

        key =
            typeName definition.name
    in
    if List.length assignments == List.length marks && List.length taken == List.length arguments then
        audit context site [ definition.body ] Set.empty 512
            |> Result.andThen
                (\_ ->
                    taken
                        |> List.map (\part -> List.concatMap (spread part) all)
                        |> List.map2 (\argument relevant -> push context frame relevant argument) arguments
                        |> combine
                )

    else
        case Dict.get key frame.active of
            Just shown ->
                if marks |> List.all (\mark -> List.any (sameMark mark) shown) then
                    Ok []

                else
                    Err ( site, "the proof cannot follow the recursive call to " ++ definition.name.name )

            Nothing ->
                let
                    ( body, next ) =
                        Inlining.writtenOut site definition types frame.next

                    -- With other arguments it could give something else.
                    shown =
                        if List.isEmpty arguments then
                            List.filter (timesReceived >> (==) 0) marks

                        else
                            []
                in
                apply site body arguments
                    |> push context { frame | next = next, active = Dict.insert key shown frame.active } marks


audit : Model.Context -> Int -> List Expr -> Set TypeName -> Int -> Result Problem ()
audit context site pending seen remaining =
    case pending of
        [] ->
            Ok ()

        (Expr _ _ form) :: rest ->
            if remaining <= 0 then
                Err ( site, "the review of called definitions reached its size limit" )

            else
                let
                    next items known =
                        audit context site items known (remaining - 1)
                in
                case form of
                    External view _ ->
                        if Set.member view context.reviewed then
                            next rest seen

                        else
                            Err ( site, view ++ " is written outside Elm and has not been reviewed" )

                    Global name _ ->
                        if Set.member (typeName name) seen then
                            next rest seen

                        else
                            case Dict.get (typeName name) context.definitions of
                                Just definition ->
                                    next (definition.body :: rest) (Set.insert (typeName name) seen)

                                Nothing ->
                                    Err ( site, "no definition of " ++ name.name )

                    _ ->
                        next (Core.children form ++ rest) seen


predicate : Model.Context -> Frame -> Expr -> Mark -> Result Problem (List Goal)
predicate context frame ((Expr _ site form) as value) mark =
    let
        alreadyGiven =
            case form of
                Local local [] ->
                    List.any
                        (\( parameter, marks ) -> parameter.local == local && List.any (sameMark mark) marks)
                        frame.received

                _ ->
                    False

        ask ( check, next ) =
            let
                surrounded =
                    frame.surround check

                needed =
                    locals surrounded

                fact ( parameter, marks ) before =
                    if Set.member parameter.local needed then
                        marks |> List.foldl (assume (Expr parameter.kind site (Local parameter.local []))) before

                    else
                        before

                assume given rule ( body, supply ) =
                    case keeping context given rule supply of
                        Just ( test, after ) ->
                            ( boolean site (If test body (truth site)), after )

                        Nothing ->
                            ( body, supply )

                guarded =
                    List.foldl fact ( surrounded, next ) frame.received |> Tuple.first
            in
            Ok [ Check { parameters = frame.parameters, site = site, check = guarded, mark = mark } ]
    in
    if alreadyGiven then
        Ok []

    else
        keeping context value mark frame.next
            |> Maybe.map ask
            |> Maybe.withDefault (Err ( site, "nothing checks how this value was made" ))


keeping : Model.Context -> Expr -> Mark -> Int -> Maybe ( Expr, Int )
keeping context value mark next =
    let
        rule =
            List.foldr
                (\step inner ->
                    inner
                        |> Maybe.andThen
                            (\found ->
                                case step of
                                    Argument index ->
                                        Just (InArgument index found)

                                    Field field ->
                                        Just (InField field found)

                                    Item index ->
                                        Just (InItem index found)

                                    _ ->
                                        Nothing
                            )
                )
                (Just mark.rule)
                mark.path

        check found =
            let
                seen =
                    { known = Set.empty, checkingCases = True }
            in
            if missing context seen False (kindOf value) found mark.number == Nothing then
                RecordRules.keeps (siteOf value) mark.number found value next

            else
                Nothing
    in
    rule |> Maybe.andThen check


combine : List (Result problem (List item)) -> Result problem (List item)
combine =
    List.foldr (Result.map2 (++)) (Ok [])


apply : Int -> Expr -> List Expr -> Expr
apply site value arguments =
    if List.isEmpty arguments then
        value

    else
        Expr (splitAt (List.length arguments) (kindOf value) |> Tuple.second) site (Apply value arguments)


lambda : Int -> List Parameter -> Expr -> Expr
lambda site parameters body =
    if List.isEmpty parameters then
        body

    else
        Expr (Checked.arrows (List.map .kind parameters) (kindOf body)) site (Lambda parameters body)


siteOf : Expr -> Int
siteOf (Expr _ site _) =
    site


boolean : Int -> Form -> Expr
boolean =
    Expr Inputs.boolType


truth : Int -> Expr
truth site =
    boolean site (Constant (Core.Bool True))
