module Proof.Differing exposing (Difference, compare, isCompared, mutationCases, numbersIn)

{-| Whether an original and a changed function differ on the same samples.
-}

import Checked exposing (GlobalName, ModuleId, Type(..), TypeName, typeName)
import Core exposing (Constant(..), Definition, Expr(..), Form(..), Module, TypeDefinition)
import Dict exposing (Dict)
import Proof.Asking as Asking exposing (Asking, Question(..))
import Proof.Contracts as Contracts
import Proof.Inputs as Inputs
import Proof.Model exposing (Plan, Rule, typeKey)
import Proof.Primitives as Primitives
import Proof.Reaching as Reaching exposing (World)
import Proof.Rules as Rules
import Proof.Samples as Samples
import Proof.Sampling as Sampling exposing (Ready)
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


type alias FoundLaw =
    { name : GlobalName
    , law : Definition
    , owner : Module
    }


type alias PendingLaw =
    { name : GlobalName
    , law : Definition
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
                    |> List.filterMap (pendLaw world inputs (typesOf combined) (definitionsOf combined))
        in
        if List.isEmpty pending then
            Asking.answered []

        else
            Sampling.ready world
                inputs
                Dict.empty
                (List.map asPending pending)
                |> Asking.andThen (runReady world withLaws pending seed)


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
    -> Dict TypeName TypeDefinition
    -> Dict TypeName Definition
    -> FoundLaw
    -> Maybe PendingLaw
pendLaw world inputs types definitions found =
    let
        arguments =
            Tuple.first (Types.split (typeOf found.law.body))
    in
    case Inputs.makeSampledWithin types definitions arguments 4 of
        Err _ ->
            Nothing

        Ok plan ->
            let
                roots =
                    typeName found.law.name
                        :: Set.toList (Inputs.globals plan)
            in
            case Reaching.reached world inputs roots of
                Err _ ->
                    Nothing

                Ok reached ->
                    Just
                        { name = found.name
                        , law = found.law
                        , owner = found.owner
                        , plan = plan
                        , reached = reached
                        }


runReady :
    World
    -> Modules
    -> List PendingLaw
    -> Int
    -> Result String (List Ready)
    -> Asking (List Difference)
runReady world withLaws pending seed readyResult =
    case readyResult of
        Err _ ->
            Asking.answered []

        Ok readyList ->
            List.map2 (askLaw world withLaws seed) pending readyList
                |> Asking.all
                |> Asking.map (List.filterMap identity)


askLaw : World -> Modules -> Int -> PendingLaw -> Ready -> Asking (Maybe Difference)
askLaw world withLaws seed pending ready =
    let
        numbers =
            numbersIn (definitionsOf withLaws) pending.law

        cases =
            mutationCases pending.plan numbers seed
    in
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
                                        Just
                                            { name = definition.name
                                            , law = sameLaw contracts rules.rules names definition
                                            , owner = owner
                                            }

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
    -> Definition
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

        body =
            List.foldr
                (\premise rest -> expression boolean (If premise rest (truth boolean)))
                same
                (requires ++ valid)

        bodyKind =
            List.foldr Function boolean arguments

        wrapped =
            if List.isEmpty parameters then
                body

            else
                expression bodyKind (Lambda parameters body)

        originalName =
            definition.name

        lawName =
            { originalName | name = "$mutationSame/" ++ originalName.name }
    in
    { name = lawName, quantified = [], body = wrapped }


truth : Type -> Expr
truth boolean =
    expression boolean (Constant (Bool True))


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

        one name =
            expression result
                (Apply (expression (typeOf definition.body) (Global name [])) values)
    in
    expression boolean
        (Apply equality [ one (lawGlobal names definition.name), one definition.name ])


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
