module Proof.Answers exposing (Report, prove)

{-| Every rule of a program, and whether it holds.

A rule is asked of the solver and run on samples at the same time. One that stays open is tried by opening calls, by
induction, and at last with what other checks say.

-}

import Checked exposing (GlobalName, ModuleId, Type(..), TypeName, typeName)
import Core exposing (Definition, Expr(..), Form(..), Module)
import Dict exposing (Dict)
import Proof.Asking as Asking exposing (Asking)
import Proof.Contracts as Contracts
import Proof.Emptiness as Emptiness
import Proof.Induction as Induction
import Proof.Inputs as Inputs
import Proof.Kept as Kept
import Proof.Model as Model exposing (..)
import Proof.Opened as Opened
import Proof.Primitives as Primitives
import Proof.Promises as Promises
import Proof.Reaching as Reaching exposing (Inputs, World)
import Proof.Rules as Rules
import Proof.Sampling as Sampling exposing (Found, Ready)
import Proof.Solver as Solver exposing (Effort)
import Proof.TypeRules as TypeRules
import Proof.Wording as Wording
import Set exposing (Set)
import Types


type alias Report =
    List Answer


{-| What one run of the prover is about. `forced` are rules though nothing else says so. `required` has what each
function requires, by its name. `examples` are wanted to fail: that
shows that something meets a condition. `opened` proves rules by opening calls; its flag says that no other way is left.
-}
type alias Task =
    { world : World
    , inputs : Inputs
    , forced : Set TypeName
    , premises : Dict TypeName Expr
    , required : Dict TypeName Expr
    , opened : Bool -> List Wanted -> Asking (Dict TypeName String)
    }


type alias Wanted =
    { name : GlobalName, isBounded : Bool, reached : Set TypeName }


type alias Pending =
    { owner : Module, definition : Definition, plan : Plan, reached : Set TypeName }


{-| Why a rule is not run. `view` is the function that it can't run, and `rule` is there when it can
be proved all the same.
-}
type alias Stopped =
    { answer : Answer, view : Maybe String, rule : Maybe Pending }


prove : World -> Modules -> Asking Report
prove world modules =
    answered world modules |> Asking.map (List.map (Wording.ofLibrary modules))


answered : World -> Modules -> Asking Report
answered world modules =
    if Contracts.hasContracts modules then
        let
            promises =
                Contracts.prepare modules

            opening =
                openedIn world promises.modules
        in
        withContracts world modules promises opening
            |> Asking.andThen (Kept.add world modules opening.holds)

    else
        let
            opening =
                openedIn world modules
        in
        withTypeRules world opening.wanted Set.empty Dict.empty modules
            |> Asking.map (Emptiness.check world.isCheck modules)
            |> Asking.andThen (Kept.add world modules opening.holds)


withContracts : World -> Modules -> Contracts.Prepared -> Opening -> Asking Report
withContracts world modules promises opening =
    withTypeRules world opening.wanted promises.forced promises.premises promises.modules
        |> Asking.andThen
            (\before ->
                Promises.finish world modules promises before
                    |> Asking.andThen (restored world opening.wanted modules before)
            )
        |> Asking.map (Emptiness.check world.isCheck modules)


withTypeRules :
    World
    -> (Bool -> List Wanted -> Asking (Dict TypeName String))
    -> Set TypeName
    -> Dict TypeName Expr
    -> Modules
    -> Asking Report
withTypeRules world opened forced premises modules =
    if Rules.hasRules modules || not (Set.isEmpty forced && Dict.isEmpty premises) then
        let
            rules =
                Rules.prepareWith world.isCheck forced premises modules
        in
        answersOf
            { world = world
            , inputs = Reaching.inputsOf world rules.modules (TypeRules.inputs rules.rules)
            , forced = Set.union forced rules.forced
            , premises = rules.assumptions
            , required = premises
            , opened = opened
            }
            |> Asking.map (TypeRules.finish world.isCheck modules rules)

    else
        answersOf
            { world = world
            , inputs = Reaching.inputsOf world modules Dict.empty
            , forced = forced
            , premises = premises
            , required = premises
            , opened = opened
            }


{-| The answers in the order of the names of their rules.
-}
answersOf : Task -> Asking Report
answersOf task =
    let
        -- Of the whole program, so found once and not again for each rule.
        makers =
            Reaching.offered task.inputs

        ( stopped, pending ) =
            selected task |> List.map (prepared task makers) |> separated
    in
    proofsFirst task pending
        |> Asking.andThen
            (\proofs ->
                let
                    open =
                        pending
                            |> List.filter (\{ definition } -> not (Dict.member (Model.keyOf definition) proofs))
                in
                open
                    |> List.map (solved task)
                    |> Asking.all
                    |> Asking.map (List.map2 Tuple.pair open)
                    |> Asking.andThen (withSamples task)
                    |> Asking.map (List.append (provedBy proofs pending))
            )
        |> Asking.andThen (withLemmas task)
        |> Asking.andThen
            (\answers -> stopped |> List.map (withoutRunning task) |> Asking.all |> Asking.map (List.append answers))
        |> Asking.map (List.sortBy (.property >> typeName) >> List.map Wording.finish)


{-| Exposed functions to Bool in checks and tests, and those that are forced.
-}
selected : Task -> List ( Module, Definition )
selected { world, inputs, forced } =
    let
        isRule owner definition =
            let
                (Expr kind _ _) =
                    definition.body

                isForced =
                    Set.member (typeName definition.name) forced
            in
            (isForced || world.isCheck owner.home)
                && Set.member definition.name.name owner.exports
                && Tuple.second (Types.split kind)
                == Inputs.boolType
    in
    Dict.values inputs.modules
        |> List.concatMap
            (\owner ->
                owner.definitions
                    |> List.concatMap Tuple.second
                    |> List.filter (isRule owner)
                    |> List.map (Tuple.pair owner)
            )


separated : List (Result problem value) -> ( List problem, List value )
separated results =
    let
        one result ( problems, values ) =
            case result of
                Err problem ->
                    ( problem :: problems, values )

                Ok value ->
                    ( problems, value :: values )
    in
    List.foldr one ( [], [] ) results


{-| How large the values of a type that contains itself get.
-}
largestSample : Int
largestSample =
    3


{-| A rule with the inputs to try, or why it can't be tried.
-}
prepared : Task -> Dict TypeName Definition -> ( Module, Definition ) -> Result Stopped Pending
prepared task makers ( owner, definition ) =
    let
        (Expr kind site _) =
            definition.body

        refused reason =
            Err { answer = Wording.incompleteAnswer owner definition reason, view = Nothing, rule = Nothing }

        arguments =
            Tuple.first (Types.split kind)
    in
    if not (List.isEmpty definition.quantified) then
        refused
            (Unsupported
                ("checking every possible argument type of this polymorphic function is not supported; "
                    ++ "give the function a concrete annotation to check one type"
                )
            )

    else
        case Inputs.makeSampled (hiddenFrom task owner definition) task.inputs.types makers arguments largestSample of
            Err reason ->
                refused (Unsupported reason)

            Ok plan ->
                let
                    roots =
                        Model.keyOf definition :: extra task definition plan

                    world =
                        task.world

                    pending reached =
                        { owner = owner, definition = definition, plan = plan, reached = reached }
                in
                case Reaching.reached world task.inputs roots of
                    Ok reached ->
                        Ok (pending reached)

                    Err stop ->
                        Err
                            { answer =
                                Wording.incompleteAnswer owner definition stop.reason
                                    |> placedAt task owner site stop.owner stop.site
                            , view = stop.view
                            , rule =
                                Reaching.reached { world | runsAll = True } task.inputs roots
                                    |> Result.toMaybe
                                    |> Maybe.map pending
                            }


{-| The types whose values only come from functions, for whoever calls the function that a rule is about. One that its
module keeps to itself is called from inside, where the constructors of the module's own types can be used.
-}
hiddenFrom : Task -> Module -> Definition -> Set TypeName
hiddenFrom { inputs } owner { name } =
    let
        about =
            String.split "/" name.name |> List.head |> Maybe.withDefault name.name

        own =
            ( owner.home.package, owner.home.name )
    in
    if Set.member about owner.exports then
        inputs.opaque

    else
        Set.filter (\( home, _ ) -> home /= own) inputs.opaque


{-| A rule that is not run can still be proved: then the function that can't be run may give any value. When the rule
does not hold for each of them and that function is written in .NET, the program has to test what it gives first.
-}
withoutRunning : Task -> Stopped -> Asking Answer
withoutRunning task { answer, view, rule } =
    let
        foreign =
            view |> Maybe.andThen (foreignName task)
    in
    case rule of
        Just ({ owner, definition, plan } as pending) ->
            solved task pending
                |> Asking.map
                    (\outcome ->
                        case ( outcome, plan.isBounded, foreign ) of
                            ( Valid, False, _ ) ->
                                proved pending

                            ( Counterexample _ example, _, Just name ) ->
                                Wording.untested owner definition name example |> placedAs answer

                            _ ->
                                answer
                    )

        Nothing ->
            Asking.answered answer


placedAs : Answer -> Answer -> Answer
placedAs other answer =
    { answer | place = other.place }


{-| `Rates.tax` of a function that is not one of ours, whose name has its package in front.
-}
foreignName : Task -> String -> Maybe String
foreignName task view =
    if Set.member view task.world.reviewed then
        Nothing

    else
        view |> String.split " " |> List.reverse |> List.head


{-| A line in somebody else's package helps nobody: then the rule is shown that led there.
-}
placedAt : Task -> Module -> Int -> GlobalName -> Int -> Answer -> Answer
placedAt task owner site name at answer =
    case Dict.get ( name.home.package, name.home.name ) task.inputs.modules of
        Just other ->
            if name.home.package == owner.home.package then
                { answer | place = placeOf other at }

            else
                { answer | place = placeOf owner site }

        Nothing ->
            answer


{-| What makes a rule's inputs, and what it assumes.
-}
extra : Task -> Definition -> Plan -> List TypeName
extra { inputs, premises, required } definition plan =
    let
        makers =
            Inputs.globals plan

        ofPremise =
            Dict.get (Model.keyOf definition) premises
                |> Maybe.map (Contracts.references >> Set.toList)
                |> Maybe.withDefault []

        ofResults =
            Inputs.functionRuleOutputs inputs.rules plan
                |> List.concatMap Tuple.second
                |> List.concatMap (Contracts.references >> Set.toList)
    in
    Set.toList (Set.union makers (Sampling.requiredOf required makers)) ++ ofPremise ++ ofResults


{-| Rules about functions that call themselves are first proved by opening calls, because no samples have to run then.
-}
proofsFirst : Task -> List Pending -> Asking (Dict TypeName String)
proofsFirst task pending =
    pending
        |> List.map
            (\{ definition, plan, reached } ->
                { name = definition.name, isBounded = plan.isBounded, reached = reached }
            )
        |> task.opened False


provedBy : Dict TypeName String -> List Pending -> Report
provedBy proofs pending =
    pending
        |> List.filterMap
            (\{ owner, definition } ->
                Dict.get (Model.keyOf definition) proofs |> Maybe.map (Wording.standingAlone owner definition)
            )


{-| A proof needs no samples. They are for what the solver left open, and for a rule that assumes something: they show
whether that ever holds. The solver only saw short lists, so lists stay open too.
-}
withSamples : Task -> List ( Pending, Outcome ) -> Asking Report
withSamples task found =
    let
        needsNone ( { definition, plan }, outcome ) =
            outcome
                == Valid
                && not plan.isBounded
                && not (Dict.member (Model.keyOf definition) task.premises)
                && List.isEmpty (Inputs.functionRuleOutputs task.inputs.rules plan)

        ( done, open ) =
            List.partition needsNone found
    in
    Sampling.ready task.world task.inputs task.premises task.required (List.map Tuple.first open)
        |> Asking.andThen (settled task open)
        |> Asking.map (List.append (List.map (Tuple.first >> proved) done))


settled : Task -> List ( Pending, Outcome ) -> Result String (List Ready) -> Asking Report
settled task open found =
    case found of
        Err problem ->
            open
                |> List.map
                    (\( { owner, definition }, _ ) ->
                        Wording.answer owner definition Unknown Nothing ("compiled replay could not link: " ++ problem)
                    )
                |> Asking.answered

        Ok rules ->
            -- Each makes its cases, which is much work, and `List.map` can give that to several cores.
            List.map2 (\rule ( _, outcome ) -> ( rule, outcome )) rules open
                |> List.map (\( rule, outcome ) -> settledOne task rule outcome)
                |> Asking.all


settledOne : Task -> Ready -> Outcome -> Asking Answer
settledOne task rule outcome =
    Sampling.sampled task.world rule
        |> Asking.andThen
            (\found -> judgement task rule found outcome |> Asking.map (withCoverage rule.plan found))
        |> Asking.andThen (tried task)


solved : Task -> Pending -> Asking Outcome
solved task rule =
    let
        (Expr _ site _) =
            rule.definition.body
    in
    if List.isEmpty rule.plan.sizes then
        Solver.solve thorough (contextFor task) rule.definition rule.plan

    else
        Unsupported "" |> Incomplete rule.definition.name site |> Asking.answered


thorough : Effort
thorough =
    { milliseconds = 2000, asksTwice = True }


contextFor : Task -> Context
contextFor { world, inputs } =
    let
        context =
            Model.contextOf inputs.definitions
    in
    { context
        | types = inputs.types
        , trusted = world.trusted
        , reviewed = world.reviewed
        , explaining = world.explaining
        , opaque = inputs.opaque
        , inputRules = inputs.rules
    }


judgement : Task -> Ready -> Found -> Outcome -> Asking Answer
judgement task rule found outcome =
    let
        unknown reason =
            Wording.answer rule.owner rule.definition Unknown Nothing reason

        incomplete name site reason =
            Wording.incompleteAnswer rule.owner rule.definition reason
                |> placedAt task rule.owner (siteOf rule.definition) name site

        size =
            List.maximum rule.plan.sizes |> Maybe.withDefault 0

        ofSizes =
            unknown
                ("recursive inputs sampled through size "
                    ++ String.fromInt size
                    ++ "; induction is not established"
                )
    in
    case ( found.failing, found.unavailable, outcome ) of
        ( Just values, _, _ ) ->
            Sampling.confirmed rule values (unknown "an example fails only sometimes")

        ( Nothing, Just reason, _ ) ->
            Asking.answered (unknown reason)

        ( Nothing, Nothing, Valid ) ->
            Asking.answered (proved rule)

        ( Nothing, Nothing, Counterexample values _ ) ->
            Sampling.confirmed rule values (notReproduced task rule)

        ( Nothing, Nothing, Doubtful values name site reason ) ->
            incomplete name site reason
                |> Sampling.confirmed rule values
                |> Asking.map
                    (\answer ->
                        if answer.verdict == Refuted then
                            answer

                        else
                            incomplete name site reason
                    )

        ( Nothing, Nothing, Incomplete name site reason ) ->
            if List.isEmpty rule.plan.sizes then
                Asking.answered (incomplete name site reason)

            else
                Asking.answered { ofSizes | bound = Just size }


siteOf : Definition -> Int
siteOf { body } =
    let
        (Expr _ site _) =
            body
    in
    site


proved : { rule | owner : Module, definition : Definition, plan : Plan } -> Answer
proved { owner, definition, plan } =
    let
        functions =
            if List.isEmpty (Inputs.functionResults plan) then
                ""

            else
                "; passed functions are arbitrary total extensional functions"
    in
    if plan.isBounded then
        Wording.bounded owner definition

    else
        Wording.answer owner
            definition
            Proved
            Nothing
            ("all signed 64-bit inputs and all constructors; z3 checked bit-vector overflow" ++ functions)


{-| A proof takes some functions as giving any value. An example can then rest on a value that the function never gives,
which is no fault of the prover.
-}
notReproduced : Task -> Ready -> Answer
notReproduced { inputs, world } { owner, definition, reached } =
    let
        views (Expr kind _ form) =
            case form of
                External view _ ->
                    [ ( view, kind ) ]

                _ ->
                    Core.children form |> List.concatMap views

        isOpaque kind =
            case kind of
                Named name _ ->
                    Set.member (typeName name) inputs.opaque

                _ ->
                    False

        takesOrGivesOpaque kind =
            let
                ( arguments, result ) =
                    Types.split kind
            in
            List.any isOpaque (result :: arguments)

        anyResult ( view, kind ) =
            (Dict.get view Primitives.byView == Just Primitives.AnyResult)
                || (not (Set.member view world.trusted) && takesOrGivesOpaque kind)

        nameOf view =
            case String.indexes "Kernel." view of
                at :: _ ->
                    String.dropLeft (at + 7) view

                [] ->
                    view
    in
    Set.toList reached
        |> List.filterMap (\name -> Dict.get name inputs.definitions)
        |> List.concatMap (.body >> views)
        |> List.filter anyResult
        |> List.head
        |> Maybe.map
            (\( view, _ ) ->
                Unsupported
                    ("it does not hold for every value "
                        ++ nameOf view
                        ++ " could give, and a proof does not know which one it is"
                    )
            )
        |> Maybe.withDefault (ProverBug "symbolic counterexample did not reproduce in compiled code")
        |> Wording.incompleteAnswer owner definition


withCoverage : Plan -> Found -> Answer -> Answer
withCoverage plan { samples, met } answer =
    let
        assumptions =
            if met == 0 then
                "none met the assumptions"

            else
                String.fromInt met ++ " met assumptions"

        size =
            case List.take samples plan.sizes |> List.maximum of
                Just largest ->
                    "; size reached " ++ String.fromInt largest

                Nothing ->
                    ""
    in
    { answer
        | samples = samples
        , met = met
        , found = answer.found ++ "; " ++ String.fromInt samples ++ " generated cases ran; " ++ assumptions ++ size
    }



-- WHAT IS STILL OPEN


isOpen : Answer -> Bool
isOpen { verdict, samples } =
    verdict == Unknown && samples > 0


tried : Task -> Answer -> Asking Answer
tried task answer =
    if isOpen answer then
        task.opened True [ { name = answer.property, isBounded = False, reached = Set.empty } ]
            |> Asking.andThen
                (\proofs ->
                    case ( Dict.get (typeName answer.property) proofs, ruleOf task answer ) of
                        ( Just basis, Just ( owner, definition ) ) ->
                            Asking.answered (Wording.standingAlone owner definition basis)

                        ( Nothing, Just rule ) ->
                            byInduction task Dict.empty rule answer

                        ( _, Nothing ) ->
                            Asking.answered answer
                )

    else
        Asking.answered answer


ruleOf : Task -> Answer -> Maybe ( Module, Definition )
ruleOf { inputs } { property } =
    Maybe.map2 Tuple.pair
        (Dict.get ( property.home.package, property.home.name ) inputs.modules)
        (Dict.get (typeName property) inputs.definitions)


byInduction : Task -> Dict TypeName (List Lemma) -> ( Module, Definition ) -> Answer -> Asking Answer
byInduction task lemmas ( owner, definition ) answer =
    let
        context =
            contextFor task

        within =
            { context | lemmas = lemmas }

        premise =
            Dict.get (typeName answer.property) task.premises

        names =
            Dict.values lemmas |> List.concat |> List.map .name

        withNames basis =
            if List.isEmpty names then
                basis

            else
                basis ++ "; using the proved checks " ++ String.join ", " (List.map qualified names)

        success basis =
            Wording.diagnostic owner
                (siteOf definition)
                definition.name.name
                Proved
                (withNames basis)
                { answer | verdict = Proved, bound = Nothing, reason = Nothing, lemmas = names }
    in
    firstOf
        [ \_ -> Induction.proveByItems thorough within definition
        , \_ -> Induction.prove thorough within premise definition
        , \_ -> Induction.proveByCases thorough within definition
        ]
        |> Asking.andThen
            (\basis ->
                case basis of
                    Just found ->
                        Asking.answered (success found)

                    Nothing ->
                        Induction.proveRecursive thorough within premise definition
                            |> Asking.map (byRecursion task ( owner, definition ) success answer)
            )


byRecursion : Task -> ( Module, Definition ) -> (String -> Answer) -> Answer -> Maybe Induction.Induction -> Answer
byRecursion task ( owner, definition ) success answer found =
    let
        noted =
            case found of
                Just (Induction.Breaks note) ->
                    if String.contains "induction is not established" answer.found then
                        { answer | found = String.replace "induction is not established" note answer.found }

                    else
                        { answer | found = answer.found ++ "; " ++ note }

                _ ->
                    answer
    in
    case ( found, Induction.suggestLemmas task.inputs.definitions definition ) of
        ( Just (Induction.Proved basis), _ ) ->
            success basis

        ( _, Just hint ) ->
            if task.world.isCheck owner.home then
                noted

            else
                { noted | hint = hint }

        _ ->
            noted


qualified : GlobalName -> String
qualified { home, name } =
    String.join "." (home.name ++ [ name ])


firstOf : List (() -> Asking (Maybe value)) -> Asking (Maybe value)
firstOf ways =
    case ways of
        [] ->
            Asking.answered Nothing

        way :: rest ->
            way ()
                |> Asking.andThen
                    (\found ->
                        case found of
                            Just _ ->
                                Asking.answered found

                            Nothing ->
                                firstOf rest
                    )


{-| A second attempt at the rules of functions that call themselves, with every proved check that says something about
one
of them. Checks are never proved this way, so no proof rests on itself.
-}
withLemmas : Task -> Report -> Asking Report
withLemmas task answers =
    let
        isWaiting answer =
            isOpen answer && not (task.world.isCheck answer.property.home)

        lemmas =
            if List.any isWaiting answers then
                lemmasOf task answers

            else
                Dict.empty

        again answer =
            case ( isWaiting answer, ruleOf task answer ) of
                ( True, Just ( owner, definition ) ) ->
                    let
                        mentioned =
                            Contracts.references definition.body

                        relevant =
                            lemmas |> Dict.filter (\name _ -> Set.member name mentioned)
                    in
                    if Dict.isEmpty relevant then
                        Asking.answered answer

                    else
                        byInduction task relevant ( owner, definition ) answer
                            |> Asking.map (betterOf answer)

                _ ->
                    Asking.answered answer
    in
    if Dict.isEmpty lemmas then
        Asking.answered answers

    else
        answers |> List.map again |> Asking.all


betterOf : Answer -> Answer -> Answer
betterOf before after =
    if after.verdict == Proved then
        after

    else
        before


lemmasOf : Task -> Report -> Dict TypeName (List Lemma)
lemmasOf task answers =
    let
        known =
            Induction.facts task.inputs.definitions

        lemmaIn answer =
            if answer.verdict == Proved && task.world.isCheck answer.property.home then
                Dict.get (typeName answer.property) task.inputs.definitions
                    |> Maybe.andThen
                        (Induction.lemma task.inputs.definitions
                            known
                            (Dict.get (typeName answer.property) task.premises)
                        )

            else
                Nothing

        add ( target, lemma ) found =
            Dict.update target (Maybe.withDefault [] >> (::) lemma >> Just) found
    in
    answers |> List.filterMap lemmaIn |> List.foldr add Dict.empty



-- OPENING CALLS


{-| `wanted` answers for rules of the program, and `holds` for one that only stands here.
-}
type alias Opening =
    { wanted : Bool -> List Wanted -> Asking (Dict TypeName String), holds : Definition -> Asking Bool }


openedIn : World -> Modules -> Opening
openedIn world modules =
    let
        inputs =
            Reaching.inputsOf world modules Dict.empty

        libraryFor =
            Opened.library world.trusted
                { opaque = Set.diff world.foreign world.listed, listed = world.listed }
                (Dict.union inputs.types listedTypes)
                modules

        explaining library =
            { library | explaining = world.explaining }

        listedTypes =
            Dict.values modules
                |> List.concatMap .types
                |> List.map (\definition -> ( typeName definition.name, definition ))
                |> List.filter (\( name, _ ) -> Set.member name world.listed)
                |> Dict.fromList

        -- Whether anything meets a condition is found by trying, and hardly ever a proof.
        isKnown { name } =
            not (String.startsWith "$requiresInhabited/" name.name)
                && (String.contains "/ensures" name.name || Dict.member (typeName name) inputs.definitions)

        wantedOf isLast wanted =
            let
                known =
                    List.filter isKnown wanted

                -- What a call requires is a rule of its own. A promise is a condition of its function.
                rootOf { name } =
                    if Dict.member (typeName name) inputs.definitions then
                        name

                    else
                        aboutOf name

                library =
                    libraryFor (List.map rootOf known) |> explaining

                isOurs { isBounded, reached } =
                    isLast || isBounded || not (Set.isEmpty (Set.intersect library.recursive reached))
            in
            case List.filter isOurs known of
                [] ->
                    Asking.answered Dict.empty

                ours ->
                    ours
                        |> List.filterMap (\{ name } -> Dict.get (typeName name) inputs.definitions)
                        |> Opened.prove 2000000 2 library modules
                        |> Asking.map provedIn

        holds rule =
            let
                library =
                    libraryFor (globalsIn rule.body) |> explaining

                withRule =
                    { library | definitions = Dict.insert (typeName rule.name) rule library.definitions }
            in
            Opened.prove 2000000 2 withRule modules [ rule ]
                |> Asking.map (provedIn >> Dict.member (typeName rule.name))

        provedIn =
            Dict.toList >> List.filterMap basisOf >> Dict.fromList
    in
    { wanted = wantedOf, holds = holds }


globalsIn : Expr -> List GlobalName
globalsIn (Expr _ _ form) =
    case form of
        Global name _ ->
            [ name ]

        _ ->
            Core.children form |> List.concatMap globalsIn


{-| `fill/ensures1` is about `fill`.
-}
aboutOf : GlobalName -> GlobalName
aboutOf name =
    { name | name = String.split "/" name.name |> List.head |> Maybe.withDefault name.name }


basisOf : ( TypeName, Opened.Opened ) -> Maybe ( TypeName, String )
basisOf ( name, answer ) =
    case answer of
        Opened.ProvedIn steps isInductive ->
            let
                way =
                    if isInductive then
                        "by induction, with calls opened "

                    else
                        "calls opened "

                count =
                    case steps of
                        0 ->
                            "in place"

                        1 ->
                            "1 step"

                        _ ->
                            String.fromInt steps ++ " steps"
            in
            Just ( name, "all signed 64-bit inputs, and lists and other data of any size; " ++ way ++ count )

        Opened.Undecided ->
            Nothing

        Opened.Outside _ ->
            Nothing


{-| A rule proved by opening calls rests only on promises proved the same way, so a promise that is still open can't
hold it
back. Where another proof was held back, this way is asked too.
-}
restored :
    World
    -> (Bool -> List Wanted -> Asking (Dict TypeName String))
    -> Modules
    -> Report
    -> Report
    -> Asking Report
restored world opened modules before after =
    let
        proofs =
            before
                |> List.filter (\{ verdict, property } -> verdict == Proved && not (String.contains "/" property.name))
                |> List.map (\answer -> ( typeName answer.property, answer ))
                |> Dict.fromList

        heldBack answer =
            if answer.verdict == Unknown then
                Dict.get (typeName answer.property) proofs

            else
                Nothing

        wanted =
            after
                |> List.filterMap heldBack
                |> List.filter (.standsAlone >> not)
                |> List.map (\{ property } -> { name = property, isBounded = False, reached = Set.empty })

        restore again answer =
            case heldBack answer of
                Nothing ->
                    answer

                Just proof ->
                    if proof.standsAlone then
                        proof

                    else
                        Dict.get (typeName answer.property) again
                            |> Maybe.map (\basis -> standing basis proof)
                            |> Maybe.withDefault answer

        standing basis proof =
            { proof | standsAlone = True, lemmas = [], found = "proved: " ++ basis }
    in
    if List.isEmpty wanted then
        Asking.answered (List.map (restore Dict.empty) after)

    else
        opened True wanted |> Asking.map (\again -> List.map (restore again) after)
