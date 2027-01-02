module Proof.Differing exposing (Difference, compare, isCompared, mutationCases, numbersIn)

{-| Whether an original and a changed function differ on the same samples.
-}

import Array
import Checked exposing (GlobalName, ModuleId, Type(..), TypeName, typeName)
import Core exposing (Binding(..), Constant(..), Definition, Expr(..), Form(..), Group(..), Module, TypeDefinition)
import Dict exposing (Dict)
import Proof.Asking as Asking exposing (Asking, Question(..))
import Proof.Contracts as Contracts
import Proof.Inputs as Inputs
import Proof.Model as Model exposing (Context, Outcome(..), Plan, Rule, typeKey)
import Proof.Primitives as Primitives
import Proof.Reaching as Reaching exposing (World)
import Proof.Rules as Rules
import Proof.Samples as Samples
import Proof.Sampling as Sampling exposing (Ready)
import Proof.Solver as Solver
import Set exposing (Set)
import Types


{-| Where the original and the changed function give different results.
-}
type alias Difference =
    { name : GlobalName
    , place : String
    , reason : String
    }


type alias Modules =
    Dict ( String, List String ) Module


type alias Key =
    ( String, List String )


type alias Tables =
    { types : Dict TypeName TypeDefinition
    , definitions : Dict TypeName Definition
    }


{-| `law` says that the two give the same, and `premise` is true where the original has a result.
-}
type alias FoundLaw =
    { name : GlobalName
    , law : Definition
    , premise : Expr
    , owner : Module
    }


type alias PendingLaw =
    { name : GlobalName
    , law : Definition
    , premise : Expr
    , owner : Module
    , plan : Plan
    , reached : Set TypeName
    }


{-| The differences between the original and the changed modules.
-}
compare :
    World
    -> Modules
    -> Set Key
    -> Modules
    -> Int
    -> Asking (List Difference)
compare world original own changed seed =
    let
        contracts =
            Contracts.prepare original

        rules =
            Rules.prepareWith world.isCheck contracts.forced contracts.premises contracts.modules

        definitions =
            definitionsOf rules.modules

        types =
            typesOf original

        ( names, combined ) =
            withOriginals rules definitions own changed

        affected =
            affectedDefinitions own original changed

        laws =
            collectLaws own original changed names contracts rules types definitions affected
    in
    if List.isEmpty laws then
        Asking.answered []

    else
        let
            withLaws =
                addLaws laws combined

            inputs =
                Reaching.inputsOf world withLaws Dict.empty

            pending =
                laws
                    |> List.filterMap (pendLaw world inputs required (typesOf combined) makers)

            makers =
                Reaching.offered inputs

            required =
                contracts.premises |> Dict.map (\_ -> rewriteExpression names)
        in
        if List.isEmpty pending then
            Asking.answered []

        else
            Sampling.ready world
                inputs
                (pending |> List.map (\{ law, premise } -> ( typeName law.name, premise )) |> Dict.fromList)
                required
                (List.map asPending pending)
                |> Asking.andThen (runReady world withLaws inputs pending seed)


asPending :
    PendingLaw
    ->
        { owner : Module
        , definition : Definition
        , plan : Plan
        , reached : Set TypeName
        }
asPending pending =
    { owner = pending.owner
    , definition = pending.law
    , plan = pending.plan
    , reached = pending.reached
    }


pendLaw :
    World
    -> Reaching.Inputs
    -> Dict TypeName Expr
    -> Dict TypeName TypeDefinition
    -> Dict TypeName Definition
    -> FoundLaw
    -> Maybe PendingLaw
pendLaw world inputs required types definitions found =
    let
        arguments =
            Tuple.first (Types.split (typeOf found.law.body))
    in
    case Inputs.makeSampledWithin inputs.opaque types definitions arguments 4 of
        Err _ ->
            Nothing

        Ok plan ->
            let
                makers =
                    Inputs.globals plan

                roots =
                    typeName found.law.name
                        :: Set.toList (Set.union makers (Sampling.requiredOf required makers))
            in
            case Reaching.reached world inputs roots of
                Err _ ->
                    Nothing

                Ok reached ->
                    Just
                        { name = found.name
                        , law = found.law
                        , premise = found.premise
                        , owner = found.owner
                        , plan = plan
                        , reached = reached
                        }


{-| What is run first is quick and finds most differences. Only when nothing shows one is the solver asked for one.
-}
runReady :
    World
    -> Modules
    -> Reaching.Inputs
    -> List PendingLaw
    -> Int
    -> Result String (List Ready)
    -> Asking (List Difference)
runReady world withLaws inputs pending seed readyResult =
    case readyResult of
        Err _ ->
            Asking.answered []

        Ok readyList ->
            let
                ofEach ask =
                    List.map2 ask pending readyList
                        |> Asking.all
                        |> Asking.map (List.filterMap identity)
            in
            ofEach (askLaw withLaws seed)
                |> Asking.andThen
                    (\found ->
                        if List.isEmpty found then
                            ofEach (solveLaw (contextFor world withLaws inputs))

                        else
                            Asking.answered found
                    )


askLaw : Modules -> Int -> PendingLaw -> Ready -> Asking (Maybe Difference)
askLaw withLaws seed pending ready =
    let
        numbers =
            numbersIn (definitionsOf withLaws) pending.law
    in
    runCases pending ready (mutationCases pending.plan numbers seed)


runCases : PendingLaw -> Ready -> List (List String) -> Asking (Maybe Difference)
runCases pending ready cases =
    case cases of
        [] ->
            Asking.answered Nothing

        _ ->
            Asking.ask
                (cases
                    |> List.map (Samples.numbers ready.writing)
                    |> Run ready.program ready.function (not ready.isSafe) 10000
                )
                |> Asking.map (differenceOf pending cases)


{-| What the solver finds is run as well, so a difference is only told when the two programs show it. A plan with sizes
is of a type that contains itself, which the solver can't be asked about in one question.
-}
solveLaw : Context -> PendingLaw -> Ready -> Asking (Maybe Difference)
solveLaw context pending ready =
    if List.isEmpty pending.plan.sizes then
        Solver.solve { milliseconds = 500, asksTwice = False } context pending.law pending.plan
            |> Asking.andThen
                (\outcome ->
                    case outcome of
                        Counterexample values _ ->
                            runCases pending ready [ values ]

                        Doubtful values _ _ _ ->
                            runCases pending ready [ values ]

                        Valid ->
                            Asking.answered Nothing

                        Incomplete _ _ _ ->
                            Asking.answered Nothing
                )

    else
        Asking.answered Nothing


contextFor : World -> Modules -> Reaching.Inputs -> Context
contextFor world withLaws inputs =
    let
        context =
            Model.contextOf (definitionsOf withLaws)
    in
    { context
        | types = inputs.types
        , trusted = world.trusted
        , reviewed = world.reviewed
        , opaque = inputs.opaque
        , countsFaults = False
    }


differenceOf : PendingLaw -> List (List String) -> String -> Maybe Difference
differenceOf pending cases answer =
    case parseRun answer of
        Nothing ->
            Nothing

        Just ( ran, reason ) ->
            let
                failed =
                    ran
                        - 1
                        |> max 0
                        |> (\index -> List.drop index cases |> List.head |> Maybe.withDefault [])
            in
            Just { name = pending.name, place = Inputs.show pending.plan failed, reason = reason }


parseRun : String -> Maybe ( Int, String )
parseRun answer =
    case String.split " " answer of
        ranText :: _ :: "failed" :: rest ->
            Just ( String.toInt ranText |> Maybe.withDefault 0, String.join " " rest )

        _ ->
            Nothing


typeOf : Expr -> Type
typeOf (Expr kind _ _) =
    kind


keyOfModule : Module -> Key
keyOfModule owner =
    ( owner.home.package, owner.home.name )


definitionsOf : Modules -> Dict TypeName Definition
definitionsOf modules =
    modules
        |> Dict.values
        |> List.concatMap (.definitions >> List.concatMap Tuple.second)
        |> List.map (\definition -> ( typeName definition.name, definition ))
        |> Dict.fromList


typesOf : Modules -> Dict TypeName TypeDefinition
typesOf modules =
    modules
        |> Dict.values
        |> List.concatMap .types
        |> List.map (\definition -> ( typeName definition.name, definition ))
        |> Dict.fromList


keyOfName : GlobalName -> Key
keyOfName name =
    ( name.home.package, name.home.name )


findDefinitionIn : Modules -> GlobalName -> Maybe Definition
findDefinitionIn modules name =
    Dict.get (keyOfName name) modules
        |> Maybe.andThen
            (\owner ->
                owner.definitions
                    |> List.concatMap Tuple.second
                    |> List.filter (\definition -> definition.name == name)
                    |> List.head
            )


rewriteExpression : Dict TypeName GlobalName -> Expr -> Expr
rewriteExpression names (Expr kind site form) =
    let
        changedForm =
            case form of
                Global name given ->
                    Global (Dict.get (typeName name) names |> Maybe.withDefault name) given

                _ ->
                    Core.withChildren form (Core.children form |> List.map (rewriteExpression names))
    in
    Expr kind site changedForm


unplacedExpression : Expr -> Expr
unplacedExpression (Expr kind _ form) =
    Expr kind 0 (Core.withChildren form (Core.children form |> List.map unplacedExpression))


affectedDefinitions : Set Key -> Modules -> Modules -> Set TypeName
affectedDefinitions own original changed =
    let
        definitions =
            own
                |> Set.toList
                |> List.filterMap (\home -> Dict.get home original)
                |> List.concatMap (.definitions >> List.concatMap Tuple.second)

        uses =
            definitions
                |> List.map
                    (\definition ->
                        ( typeName definition.name, namesUsed definition.body )
                    )

        isChanged definition =
            case findDefinitionIn changed definition.name of
                Just after ->
                    unplacedExpression after.body /= unplacedExpression definition.body

                Nothing ->
                    True

        grow found =
            let
                more =
                    uses
                        |> List.filter
                            (\( name, used ) ->
                                not (Set.member name found) && not (Set.isEmpty (Set.intersect used found))
                            )
                        |> List.map Tuple.first
            in
            if List.isEmpty more then
                found

            else
                grow (Set.union found (Set.fromList more))
    in
    definitions
        |> List.filter isChanged
        |> List.map (.name >> typeName)
        |> Set.fromList
        |> grow


namesUsed : Expr -> Set TypeName
namesUsed (Expr _ _ form) =
    case form of
        Global name _ ->
            Set.singleton (typeName name)

        _ ->
            Core.children form |> List.map namesUsed |> List.foldl Set.union Set.empty


withOriginals :
    Rules.Prepared
    -> Dict TypeName Definition
    -> Set Key
    -> Modules
    -> ( Dict TypeName GlobalName, Modules )
withOriginals rules definitions own changed =
    let
        homes =
            originalHomes own changed

        names =
            originalNames definitions own homes

        clones =
            rules.modules
                |> Dict.toList
                |> List.filterMap
                    (\( key, owner ) ->
                        case Dict.get key homes of
                            Nothing ->
                                Nothing

                            Just cloned ->
                                Just ( ( cloned.package, cloned.name ), cloneModule names owner cloned )
                    )
    in
    ( names, List.foldl insertClone changed clones )


originalHomes : Set Key -> Modules -> Dict Key ModuleId
originalHomes own changed =
    let
        cloneHome home =
            let
                candidate =
                    { home | name = "$MutationOriginal" :: home.name }
            in
            if Dict.member ( candidate.package, candidate.name ) changed then
                cloneHome candidate

            else
                candidate

        one ( package, name ) =
            let
                home =
                    { package = package, name = name }
            in
            ( ( package, name ), cloneHome home )
    in
    own |> Set.toList |> List.map one |> Dict.fromList


originalNames :
    Dict TypeName Definition
    -> Set Key
    -> Dict Key ModuleId
    -> Dict TypeName GlobalName
originalNames definitions own homes =
    let
        one ( key, definition ) =
            if Set.member (keyOfName definition.name) own then
                let
                    originalName =
                        definition.name

                    clonedHome =
                        Dict.get (keyOfName originalName) homes
                            |> Maybe.withDefault originalName.home
                in
                Just ( key, { originalName | home = clonedHome } )

            else
                Nothing
    in
    definitions |> Dict.toList |> List.filterMap one |> Dict.fromList


cloneModule : Dict TypeName GlobalName -> Module -> ModuleId -> Module
cloneModule names owner cloned =
    let
        renamed definition =
            let
                originalName =
                    definition.name
            in
            { definition
                | name = Dict.get (typeName originalName) names |> Maybe.withDefault originalName
                , body = rewriteExpression names definition.body
            }
    in
    { owner
        | home = cloned
        , types = []
        , aliases = []
        , conditions = []
        , signatures = Dict.empty
        , ruleTexts = Dict.empty
        , invariants = []
        , definitions =
            owner.definitions
                |> List.map (\( recursive, members ) -> ( recursive, List.map renamed members ))
    }


insertClone : ( Key, Module ) -> Modules -> Modules
insertClone ( key, owner ) modules =
    Dict.insert key owner modules


addLaws : List FoundLaw -> Modules -> Modules
addLaws laws combined =
    let
        add owner law =
            { owner
                | definitions = owner.definitions ++ [ ( False, [ law ] ) ]
            }

        one found modules =
            case Dict.get (keyOfModule found.owner) modules of
                Just owner ->
                    Dict.insert (keyOfModule found.owner) (add owner found.law) modules

                Nothing ->
                    modules
    in
    List.foldl one combined laws


collectLaws :
    Set Key
    -> Modules
    -> Modules
    -> Dict TypeName GlobalName
    -> Contracts.Prepared
    -> Rules.Prepared
    -> Dict TypeName TypeDefinition
    -> Dict TypeName Definition
    -> Set TypeName
    -> List FoundLaw
collectLaws own original changed names contracts rules types definitions affected =
    own
        |> Set.toList
        |> List.filterMap (\key -> Dict.get key original)
        |> List.concatMap
            (\owner ->
                definitionsOfModule owner
                    |> List.filter (eligibleDefinition rules types definitions affected owner)
                    |> List.filterMap
                        (\definition ->
                            case findDefinitionIn changed definition.name of
                                Just mutant ->
                                    if typeKey (typeOf mutant.body) == typeKey (typeOf definition.body) then
                                        let
                                            ( law, premise ) =
                                                sameLaw contracts rules.rules names definition
                                        in
                                        Just { name = definition.name, law = law, premise = premise, owner = owner }

                                    else
                                        Nothing

                                Nothing ->
                                    Nothing
                        )
            )


definitionsOfModule : Module -> List Definition
definitionsOfModule owner =
    owner.definitions |> List.concatMap Tuple.second


eligibleDefinition :
    Rules.Prepared
    -> Dict TypeName TypeDefinition
    -> Dict TypeName Definition
    -> Set TypeName
    -> Module
    -> Definition
    -> Bool
eligibleDefinition rules types definitions affected owner definition =
    let
        arguments =
            Types.split (typeOf definition.body) |> Tuple.first
    in
    Set.member (typeName definition.name) affected
        && isComparedIn types owner definition
        && trusted definitions Set.empty definition.body
        && List.all
            (\kind ->
                not (nestedRules rules.rules types Set.empty kind) || hasDirect rules.rules kind
            )
            arguments


{-| Whether samples can show that a changed function gives something else: others can call it, and there are values of
its types that are equal or not.
-}
isCompared : Modules -> Definition -> Bool
isCompared modules =
    let
        types =
            typesOf modules
    in
    \definition ->
        Dict.get (keyOfName definition.name) modules
            |> Maybe.map (\owner -> isComparedIn types owner definition)
            |> Maybe.withDefault False


isComparedIn : Dict TypeName TypeDefinition -> Module -> Definition -> Bool
isComparedIn types owner definition =
    let
        ( arguments, result ) =
            Types.split (typeOf definition.body)
    in
    Set.member definition.name.name owner.exports
        && List.isEmpty definition.quantified
        && List.all (comparable types Set.empty) (result :: arguments)


hasDirect : List Rule -> Type -> Bool
hasDirect rules kind =
    rules |> List.any (\rule -> typeKey rule.target == typeKey kind)


isFloat : GlobalName -> Bool
isFloat name =
    String.startsWith "elm/core@" name.home.package
        && name.home.name
        == [ "Basics" ]
        && name.name
        == "Float"


comparable : Dict TypeName TypeDefinition -> Set String -> Type -> Bool
comparable types active kind =
    let
        key =
            typeKey kind
    in
    if Set.member key active then
        True

    else
        let
            nextActive =
                Set.insert key active

            each =
                comparable types nextActive
        in
        case kind of
            Function _ _ ->
                False

            Variable _ ->
                False

            Checked.Tuple items ->
                List.all each items

            Checked.Record fields _ ->
                Dict.values fields |> List.all each

            Named name arguments ->
                if isFloat name then
                    False

                else
                    case Dict.get (typeName name) types of
                        Just definition ->
                            definition.cases
                                |> List.all
                                    (\( _, fields ) ->
                                        fields
                                            |> List.all
                                                (Types.instantiate definition.parameters arguments >> each)
                                    )

                        Nothing ->
                            List.all each arguments

            Checked.Unit ->
                True

            Poison _ ->
                True


trusted : Dict TypeName Definition -> Set TypeName -> Expr -> Bool
trusted definitions active (Expr _ _ form) =
    case form of
        External view _ ->
            Set.member view Primitives.views

        Global name _ ->
            if Set.member (typeName name) active then
                True

            else
                case Dict.get (typeName name) definitions of
                    Just definition ->
                        trusted definitions (Set.insert (typeName name) active) definition.body

                    Nothing ->
                        False

        _ ->
            Core.children form |> List.all (trusted definitions active)


nestedRules : List Rule -> Dict TypeName TypeDefinition -> Set String -> Type -> Bool
nestedRules rules types active kind =
    if hasDirect rules kind then
        True

    else
        let
            key =
                typeKey kind
        in
        if Set.member key active then
            False

        else
            let
                nextActive =
                    Set.insert key active

                each =
                    nestedRules rules types nextActive
            in
            case kind of
                Checked.Tuple items ->
                    List.any each items

                Checked.Record fields _ ->
                    Dict.values fields |> List.any each

                Named name arguments ->
                    case Dict.get (typeName name) types of
                        Just definition ->
                            definition.cases
                                |> List.any
                                    (\( _, fields ) ->
                                        fields
                                            |> List.any
                                                (Types.instantiate definition.parameters arguments >> each)
                                    )

                        Nothing ->
                            List.any each arguments

                Function _ _ ->
                    False

                Variable _ ->
                    False

                Checked.Unit ->
                    False

                Poison _ ->
                    False


expression : Type -> Form -> Expr
expression kind form =
    Expr kind 0 form


sameLaw :
    Contracts.Prepared
    -> List Rule
    -> Dict TypeName GlobalName
    -> Definition
    -> ( Definition, Expr )
sameLaw contracts rules names definition =
    let
        boolean =
            Inputs.boolType

        ( arguments, result ) =
            Types.split (typeOf definition.body)

        parameters =
            lawParameters arguments

        values =
            lawValues parameters

        same =
            lawSame names definition result boolean values

        requires =
            lawRequires contracts names definition boolean values

        valid =
            lawValid rules names arguments values boolean

        wherever holds otherwise =
            List.foldr
                (\condition rest -> expression boolean (If condition rest (truth boolean otherwise)))
                holds
                (requires ++ valid)

        bodyKind =
            List.foldr Function boolean arguments

        wrapped body =
            if List.isEmpty parameters then
                body

            else
                expression bodyKind (Lambda parameters body)

        -- Where the original faults there is no result to compare. Its value is not used, but it may fault, so it is
        -- worked out.
        original =
            lawCall definition result values (lawGlobal names definition.name)

        hasResult =
            expression boolean
                (Let (Group False [ Binding 9100000 "original" [] original ]) (truth boolean True))

        originalName =
            definition.name

        lawName =
            { originalName | name = "$mutationSame/" ++ originalName.name }
    in
    ( { name = lawName, quantified = [], body = wrapped (wherever same True) }
    , wrapped (wherever hasResult False)
    )


truth : Type -> Bool -> Expr
truth boolean value =
    expression boolean (Constant (Bool value))


lawParameters : List Type -> List Core.Parameter
lawParameters arguments =
    arguments
        |> List.indexedMap
            (\index kind ->
                { local = 9000000 + index
                , name = "argument" ++ String.fromInt (index + 1)
                , kind = kind
                }
            )


lawValues : List Core.Parameter -> List Expr
lawValues parameters =
    parameters
        |> List.map
            (\parameter -> expression parameter.kind (Local parameter.local []))


lawGlobal : Dict TypeName GlobalName -> GlobalName -> GlobalName
lawGlobal names name =
    Dict.get (typeName name) names |> Maybe.withDefault name


lawSame : Dict TypeName GlobalName -> Definition -> Type -> Type -> List Expr -> Expr
lawSame names definition result boolean values =
    let
        equality =
            expression
                (Function result (Function result boolean))
                (External "Elm.Kernel.Utils.equal" [ result ])

        one =
            lawCall definition result values
    in
    expression boolean
        (Apply equality [ one (lawGlobal names definition.name), one definition.name ])


lawCall : Definition -> Type -> List Expr -> GlobalName -> Expr
lawCall definition result values name =
    let
        called =
            Global name []
    in
    if List.isEmpty values then
        expression result called

    else
        expression result (Apply (expression (typeOf definition.body) called) values)


lawRequires :
    Contracts.Prepared
    -> Dict TypeName GlobalName
    -> Definition
    -> Type
    -> List Expr
    -> List Expr
lawRequires contracts names definition boolean values =
    Dict.get (typeName definition.name) contracts.premises
        |> Maybe.map (\premise -> expression boolean (Apply (rewriteExpression names premise) values))
        |> Maybe.map List.singleton
        |> Maybe.withDefault []


lawValid :
    List Rule
    -> Dict TypeName GlobalName
    -> List Type
    -> List Expr
    -> Type
    -> List Expr
lawValid rules names arguments values boolean =
    let
        ruleOf value rule =
            let
                check =
                    expression
                        (typeOf rule.definition.body)
                        (Global (lawGlobal names rule.definition.name) [])
            in
            expression boolean (Apply check [ value ])
    in
    List.map2 Tuple.pair arguments values
        |> List.concatMap
            (\( kind, value ) ->
                rules
                    |> List.filter (\rule -> typeKey rule.target == typeKey kind)
                    |> List.map (ruleOf value)
            )


type alias CaseState =
    { seenNames : Set TypeName
    , seenNumbers : Set Int
    , found : List Int
    }


numbersIn : Dict TypeName Definition -> Definition -> List Int
numbersIn definitions root =
    let
        addNumber number state =
            if List.length state.found >= 16 || Set.member number state.seenNumbers then
                state

            else
                { state
                    | seenNumbers = Set.insert number state.seenNumbers
                    , found = number :: state.found
                }

        collect (Expr _ _ form) state =
            case form of
                Constant (Number text) ->
                    case String.toInt text of
                        Just number ->
                            addNumber number state

                        Nothing ->
                            state

                Global name _ ->
                    if Set.member (typeName name) state.seenNames then
                        state

                    else
                        case Dict.get (typeName name) definitions of
                            Just definition ->
                                let
                                    next =
                                        { state
                                            | seenNames = Set.insert (typeName name) state.seenNames
                                        }
                                in
                                collect definition.body next

                            Nothing ->
                                state

                _ ->
                    Core.children form |> List.foldl collect state
    in
    collect root.body { seenNames = Set.empty, seenNumbers = Set.empty, found = [] }
        |> .found
        |> List.reverse


mutationCases : Plan -> List Int -> Int -> List (List String)
mutationCases plan numbers seed =
    let
        stages =
            [ randomCases plan seed
            , variantCases plan numbers
            , edgeCases plan numbers
            , slotCases plan numbers
            , combinationCases plan
            , mixedCases plan numbers seed
            ]
    in
    List.concat stages |> distinctWords


randomCases : Plan -> Int -> List (List String)
randomCases plan seed =
    List.range 0 255
        |> List.foldl
            (\round ( currentSeed, found ) ->
                let
                    ( values, nextSeed ) =
                        Inputs.sample plan round currentSeed
                in
                ( nextSeed, values :: found )
            )
            ( seed, [] )
        |> Tuple.second
        |> List.reverse


distinctInts : List Int -> List Int
distinctInts numbers =
    numbers
        |> List.foldl
            (\number ( seen, kept ) ->
                if Set.member number seen then
                    ( seen, kept )

                else
                    ( Set.insert number seen, number :: kept )
            )
            ( Set.empty, [] )
        |> Tuple.second
        |> List.reverse


edgeNumbers : List Int -> List Int
edgeNumbers numbers =
    distinctInts
        ([ 0
         , 1
         , -1
         , -9223372036854775808
         , 9223372036854775807
         , 2
         , -2
         , 10
         , -10
         , 11
         , -11
         ]
            ++ numbers
        )


setWord : Int -> String -> List String -> List String
setWord index word values =
    if index < 0 || index >= List.length values then
        values

    else
        List.take index values ++ word :: List.drop (index + 1) values


variantCases : Plan -> List Int -> List (List String)
variantCases plan numbers =
    if List.isEmpty plan.sizes then
        []

    else
        let
            edges =
                edgeNumbers numbers |> List.map String.fromInt

            bits =
                List.length plan.bits
        in
        List.range 0 (List.length plan.sizes - 1)
            |> List.concatMap
                (\variant ->
                    edges
                        |> List.map
                            (\edge -> setWord 0 (String.fromInt variant) (List.repeat bits edge))
                )


edgeCases : Plan -> List Int -> List (List String)
edgeCases plan numbers =
    edgeNumbers numbers
        |> List.map String.fromInt
        |> List.concatMap
            (\edge ->
                [ plan.bits
                    |> List.map
                        (\isBit ->
                            if isBit then
                                "0"

                            else
                                edge
                        )
                , plan.bits
                    |> List.map
                        (\isBit ->
                            if isBit then
                                "1"

                            else
                                edge
                        )
                ]
            )


slotCases : Plan -> List Int -> List (List String)
slotCases plan numbers =
    let
        edges =
            edgeNumbers numbers

        bits =
            List.length plan.bits

        base =
            List.repeat bits "0"
    in
    List.range 0 (bits - 1)
        |> List.concatMap
            (\slot ->
                let
                    isBit =
                        List.drop slot plan.bits |> List.head |> Maybe.withDefault False

                    choices =
                        if isBit then
                            [ 0, 1 ]

                        else
                            edges
                in
                choices
                    |> List.map (\edge -> setWord slot (String.fromInt edge) base)
            )


combinationCases : Plan -> List (List String)
combinationCases plan =
    let
        domains =
            plan.bits
                |> List.map
                    (\isBit ->
                        if isBit then
                            [ 0, 1 ]

                        else
                            [ -2, -1, 0, 1, 2 ]
                    )

        count =
            domains
                |> List.foldl (\domain total -> min 20001 (total * List.length domain)) 1
    in
    if count > 20000 then
        []

    else
        List.range 0 (count - 1)
            |> List.map
                (\index ->
                    let
                        step domain ( remaining, found ) =
                            let
                                width =
                                    List.length domain

                                position =
                                    modBy width remaining

                                value =
                                    List.drop position domain |> List.head |> Maybe.withDefault 0
                            in
                            ( remaining // width, String.fromInt value :: found )
                    in
                    domains
                        |> List.foldl step ( index, [] )
                        |> Tuple.second
                        |> List.reverse
                )


{-| Each slot by itself gets a number of the program, or one beside it, so that values inside several ranges meet any
`Bool`s and constructors.
-}
mixedCases : Plan -> List Int -> Int -> List (List String)
mixedCases plan numbers seed =
    let
        wholes =
            distinctInts ([ 0, 1, -1 ] ++ List.concatMap besides numbers) |> Array.fromList

        bits =
            Array.fromList [ 0, 1 ]

        -- A plan with sizes does not say which slots are bits. So half of what they get is 0 or 1.
        choicesFor isBit turn =
            if isBit || (not (List.isEmpty plan.sizes) && modBy 2 (turn // 65536) == 0) then
                bits

            else
                wholes

        chosen choices turn =
            Array.get (modBy (Array.length choices) turn) choices |> Maybe.withDefault 0 |> String.fromInt

        slot ( index, isBit ) ( found, current ) =
            let
                kindTurn =
                    Inputs.nextSeed current

                turn =
                    Inputs.nextSeed kindTurn

                word =
                    if index == 0 && not (List.isEmpty plan.sizes) then
                        modBy (List.length plan.sizes) turn |> String.fromInt

                    else
                        chosen (choicesFor isBit kindTurn) turn
            in
            ( word :: found, turn )

        slots =
            List.indexedMap Tuple.pair plan.bits

        next _ ( found, current ) =
            let
                ( words, after ) =
                    List.foldl slot ( [], current ) slots
            in
            ( List.reverse words :: found, after )
    in
    List.range 1 512 |> List.foldl next ( [], seed ) |> Tuple.first |> List.reverse


{-| A number and its neighbours, where a comparison with it changes. The largest and the smallest have only one.
-}
besides : Int -> List Int
besides number =
    (if number > -9223372036854775808 then
        [ number - 1 ]

     else
        []
    )
        ++ (if number < 9223372036854775807 then
                [ number, number + 1 ]

            else
                [ number ]
           )


distinctWords : List (List String) -> List (List String)
distinctWords cases =
    cases
        |> List.foldl
            (\words ( seen, kept ) ->
                let
                    key =
                        String.join "," words
                in
                if Set.member key seen then
                    ( seen, kept )

                else
                    ( Set.insert key seen, words :: kept )
            )
            ( Set.empty, [] )
        |> Tuple.second
        |> List.reverse
