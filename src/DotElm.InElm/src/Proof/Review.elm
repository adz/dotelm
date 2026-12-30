module Proof.Review exposing
    ( Entry
    , Sources
    , Touch
    , annotatedRules
    , parseSnapshot
    , payload
    , propose
    , review
    , rules
    , snapshot
    , snapshotWith
    , touches
    )

{-| What changed in a project's rules, conditions and checks, compared with an earlier snapshot. It informs and never
blocks.
-}

import Checked exposing (GlobalName, ModuleId, TypeName, typeName)
import Core
    exposing
        ( Binding(..)
        , Branch(..)
        , Case
        , Condition
        , Constant(..)
        , Definition
        , Expr(..)
        , Form(..)
        , Group(..)
        , Module
        , Parameter
        , Step(..)
        , Test(..)
        , Tree(..)
        )
import Dict exposing (Dict)
import Hashes
import Json
import Letters
import Proof.Model as Model exposing (Answer, Modules, Rule, Verdict(..))
import Proof.Primitives as Primitives
import Proof.Rules as Rules
import Set exposing (Set)
import Syntax exposing (ConditionKind(..), Located(..), Range(..))
import TypeText
import Types


type alias Entry =
    { name : String
    , kind : String
    , typeText : String
    , elm : String
    , hash : String
    , status : String
    , touches : List String
    }


type alias Touch =
    { function : String
    , message : String
    , fields : List String
    , values : List String
    , conservative : Bool
    }


type alias Sources =
    Dict ( String, List String ) String


type alias TouchContext =
    { modules : Modules
    , definitions : Dict TypeName Definition
    , allFields : Set String
    , recordFields : Dict String Checked.Type
    , otherResults : List Checked.Type
    }


type alias ValueTouches =
    { values : Set String
    , conservative : Bool
    }


type alias FieldTouches =
    { fields : Set String
    , conservative : Bool
    }


type alias TouchLocation =
    { function : String
    , message : String
    , target : String
    }


type alias Mutation =
    { body : Expr
    , site : Int
    , before : String
    , after : String
    }


type alias Candidate =
    { owner : Module
    , definition : Definition
    , mutation : Mutation
    }


moduleKey : ModuleId -> ( String, List String )
moduleKey home =
    ( home.package, home.name )


globalName : GlobalName -> String
globalName { home, name } =
    String.join "." (home.name ++ [ name ])


verdictWord : Verdict -> String
verdictWord verdict =
    case verdict of
        Proved ->
            "proved"

        Refuted ->
            "refuted"

        Refused ->
            "refused"

        Unknown ->
            "unknown"


qualifiedTypeName : GlobalName -> String
qualifiedTypeName name =
    String.join "." name.home.name ++ "." ++ name.name


typeText : Checked.Type -> String
typeText kind =
    case kind of
        Checked.Variable number ->
            "'" ++ String.fromInt number

        Checked.Named name [] ->
            qualifiedTypeName name

        Checked.Named name arguments ->
            "(" ++ qualifiedTypeName name ++ " " ++ String.join " " (List.map typeText arguments) ++ ")"

        Checked.Function argument result ->
            "(" ++ typeText argument ++ " -> " ++ typeText result ++ ")"

        Checked.Unit ->
            "()"

        Checked.Tuple items ->
            "(" ++ String.join ", " (List.map typeText items) ++ ")"

        Checked.Record fields rest ->
            let
                tail =
                    case rest of
                        Just number ->
                            "'" ++ String.fromInt number ++ " | "

                        Nothing ->
                            ""

                field ( name, fieldKind ) =
                    name ++ ": " ++ typeText fieldKind
            in
            "{" ++ tail ++ String.join ", " (Dict.toList fields |> List.map field) ++ "}"

        Checked.Poison _ ->
            "?"


guardedName : Checked.Type -> String
guardedName target =
    case target of
        Checked.Named name [] ->
            name.name

        Checked.Named name arguments ->
            String.join " " (name.name :: List.map typeText arguments)

        _ ->
            typeText target


definitionsOfModule : Module -> List Definition
definitionsOfModule owner =
    owner.definitions |> List.concatMap Tuple.second


indexDefinitions : Modules -> Dict TypeName Definition
indexDefinitions modules =
    modules
        |> Dict.values
        |> List.concatMap definitionsOfModule
        |> List.map (\definition -> ( typeName definition.name, definition ))
        |> Dict.fromList


bodyType : Definition -> Checked.Type
bodyType definition =
    case definition.body of
        Expr kind _ _ ->
            kind


bodySite : Definition -> Int
bodySite definition =
    case definition.body of
        Expr _ site _ ->
            site



-- SNAPSHOT ENTRIES


rules : Modules -> List Entry
rules modules =
    let
        prepared =
            Rules.prepare (\_ -> False) modules
    in
    prepared.rules
        |> List.map
            (\rule ->
                { name = globalName rule.definition.name
                , kind = "rule"
                , typeText = guardedName rule.target
                , elm = rule.text
                , hash = Hashes.hash rule.text
                , status = "annotation"
                , touches = []
                }
            )
        |> List.sortBy .name


annotatedRules : Modules -> List Entry
annotatedRules modules =
    modules
        |> Dict.filter (\_ owner -> owner.home.package == "app")
        |> rules


jsonString : String -> String
jsonString text =
    let
        escape letter =
            case letter of
                '"' ->
                    "\\\""

                '\\' ->
                    "\\\\"

                '\n' ->
                    "\\n"

                '\u{000D}' ->
                    "\\r"

                '\t' ->
                    "\\t"

                _ ->
                    let
                        code =
                            Char.toCode letter
                    in
                    if code < 0x20 then
                        "\\u" ++ hex4 code

                    else
                        String.fromChar letter
    in
    "\"" ++ Letters.each escape text ++ "\""


hex4 : Int -> String
hex4 code =
    List.range 0 3
        |> List.map
            (\position ->
                let
                    nibble =
                        modBy 16 (code // (16 ^ (3 - position)))
                in
                if nibble < 10 then
                    String.fromInt nibble

                else
                    String.fromChar (Char.fromCode (87 + nibble))
            )
        |> String.concat


entryJson : Entry -> String
entryJson entry =
    "{"
        ++ String.join ","
            [ "\"Name\":" ++ jsonString entry.name
            , "\"Kind\":" ++ jsonString entry.kind
            , "\"Type\":" ++ jsonString entry.typeText
            , "\"Elm\":" ++ jsonString entry.elm
            , "\"Hash\":" ++ jsonString entry.hash
            , "\"Status\":" ++ jsonString entry.status
            , "\"Touches\":[" ++ String.join "," (List.map jsonString entry.touches) ++ "]"
            ]
        ++ "}"


payload : List Entry -> String
payload entries =
    entries
        |> List.sortBy .name
        |> List.map entryJson
        |> (\items -> "[" ++ String.join "," items ++ "]")


parseSnapshot : String -> Result String (List Entry)
parseSnapshot text =
    case Json.read text of
        Nothing ->
            Err "The earlier review snapshot cannot be read: it is not JSON."

        Just (Json.Plain "null") ->
            Err "The earlier review snapshot is empty."

        Just (Json.Items items) ->
            items
                |> List.foldr
                    (\item rest -> Result.map2 (::) (entryFromJson item) rest)
                    (Ok [])
                |> Result.map List.reverse

        Just _ ->
            Err "The earlier review snapshot cannot be read: it is not a list."


entryFromJson : Json.Json -> Result String Entry
entryFromJson json =
    case json of
        Json.Fields fields ->
            Ok
                { name = fieldText "Name" fields
                , kind = fieldText "Kind" fields
                , typeText = fieldText "Type" fields
                , elm = fieldText "Elm" fields
                , hash = fieldText "Hash" fields
                , status = fieldText "Status" fields
                , touches = fieldTexts "Touches" fields
                }

        _ ->
            Err "The earlier review snapshot cannot be read: an entry is not an object."


fieldText : String -> List ( String, Json.Json ) -> String
fieldText name fields =
    fields
        |> List.filter (\( key, _ ) -> key == name)
        |> List.head
        |> Maybe.andThen
            (\( _, value ) ->
                case value of
                    Json.Text text ->
                        Just text

                    _ ->
                        Nothing
            )
        |> Maybe.withDefault ""


fieldTexts : String -> List ( String, Json.Json ) -> List String
fieldTexts name fields =
    fields
        |> List.filter (\( key, _ ) -> key == name)
        |> List.head
        |> Maybe.andThen
            (\( _, value ) ->
                case value of
                    Json.Items items ->
                        Just (List.filterMap textOfJson items)

                    _ ->
                        Nothing
            )
        |> Maybe.withDefault []


textOfJson : Json.Json -> Maybe String
textOfJson json =
    case json of
        Json.Text text ->
            Just text

        _ ->
            Nothing


formatTouch : TouchLocation -> String
formatTouch location =
    location.function ++ "|" ++ location.message ++ "|" ++ location.target


parseTouch : String -> Maybe TouchLocation
parseTouch text =
    case String.split "|" text of
        [ functionName, message, target ] ->
            Just { function = functionName, message = message, target = target }

        _ ->
            Nothing


type alias Change =
    ( Int, String, String )


addChange :
    Int
    -> String
    -> Maybe Entry
    -> Maybe Entry
    -> List Change
    -> List Change
addChange priority label beforeEntry afterEntry changes =
    let
        found =
            case afterEntry of
                Just entry ->
                    Just entry

                Nothing ->
                    beforeEntry
    in
    case found of
        Nothing ->
            changes

        Just entry ->
            let
                textOf maybeEntry =
                    case maybeEntry of
                        Just other ->
                            other.elm

                        Nothing ->
                            "(absent)"

                beforeBlock =
                    "## "
                        ++ label
                        ++ ": "
                        ++ entry.name
                        ++ " ("
                        ++ entry.typeText
                        ++ ")\nBefore:\n```elm\n"
                        ++ textOf beforeEntry
                        ++ "\n```\n"

                afterBlock =
                    "After:\n```elm\n" ++ textOf afterEntry ++ "\n```\n"
            in
            ( priority, entry.name, beforeBlock ++ afterBlock ) :: changes


previousChanges : Dict String Entry -> Dict String Entry -> List Change
previousChanges previous current =
    Dict.toList previous
        |> List.concatMap
            (\( key, entry ) ->
                case Dict.get key current of
                    Nothing ->
                        if entry.kind == "rule" then
                            addChange 0 "removed rule" (Just entry) Nothing []

                        else if entry.kind == "requires" || entry.kind == "ensures" then
                            addChange 0 "removed condition" (Just entry) Nothing []

                        else
                            []

                    Just other ->
                        if entry.kind == "rule" && entry.hash /= other.hash then
                            addChange 0 "potentially weakened rule" (Just entry) (Just other) []

                        else if entry.kind /= "rule" && entry.hash /= other.hash then
                            addChange 1 "changed condition" (Just entry) (Just other) []

                        else if entry.status == "proved" && other.status /= "proved" then
                            addChange 0 "rule no longer proved" (Just entry) (Just other) []

                        else if entry.status /= "unknown" && other.status == "unknown" then
                            addChange 1 "new unknown" (Just entry) (Just other) []

                        else
                            []
            )


currentChanges : Dict String Entry -> Dict String Entry -> List Change
currentChanges previous current =
    Dict.toList current
        |> List.concatMap
            (\( key, entry ) ->
                if Dict.member key previous then
                    []

                else if entry.kind == "rule" then
                    addChange 2 "new rule" Nothing (Just entry) []

                else if entry.status == "unknown" then
                    addChange 1 "new unknown" Nothing (Just entry) []

                else
                    []
            )


touchedStrings : List Entry -> Set String
touchedStrings entries =
    entries |> List.concatMap .touches |> Set.fromList


addedTouches : List Entry -> List Entry -> String
addedTouches before after =
    let
        added =
            Set.diff (touchedStrings after) (touchedStrings before)

        lineOf item =
            case parseTouch item of
                Just location ->
                    "- "
                        ++ location.message
                        ++ " can now also change or request `"
                        ++ location.target
                        ++ "` ("
                        ++ location.function
                        ++ ")"

                Nothing ->
                    "- " ++ item
    in
    added |> Set.toList |> List.map lineOf |> String.join "\n"


ruleSummary : Entry -> String
ruleSummary entry =
    "- " ++ entry.typeText ++ ": " ++ entry.name ++ " — " ++ entry.status


propose : String -> List Entry -> List Entry -> String
propose title before after =
    let
        previous =
            before |> List.map (\entry -> ( entry.name, entry )) |> Dict.fromList

        current =
            after |> List.map (\entry -> ( entry.name, entry )) |> Dict.fromList

        changes =
            previousChanges previous current ++ currentChanges previous current

        body =
            changes
                |> List.sortBy (\( priority, key, _ ) -> ( priority, key ))
                |> List.map (\( _, _, text ) -> text)
                |> String.join "\n"

        currentRules =
            after
                |> List.filter (\entry -> entry.kind == "rule")
                |> List.map ruleSummary
                |> String.join "\n"
    in
    "# Rule review: "
        ++ title
        ++ "\n\n"
        ++ body
        ++ "\n## What steps may touch\n"
        ++ addedTouches before after
        ++ "\n\n## Current rules\n"
        ++ currentRules
        ++ "\n"



-- WHAT STEPS MAY TOUCH


isOpaque : Modules -> Checked.Type -> Bool
isOpaque modules kind =
    case kind of
        Checked.Tuple items ->
            List.any (isOpaque modules) items

        Checked.Record fields _ ->
            Dict.values fields |> List.any (isOpaque modules)

        Checked.Named name _ ->
            if TypeText.primitive name then
                False

            else
                case Dict.get (moduleKey name.home) modules of
                    Just owner ->
                        owner.types
                            |> List.any
                                (\definition ->
                                    typeName definition.name
                                        == typeName name
                                        && List.all
                                            (\( constructor, _ ) -> not (Set.member constructor.name owner.exports))
                                            definition.cases
                                )

                    Nothing ->
                        True

        _ ->
            False


mergeValues : ValueTouches -> ValueTouches -> ValueTouches
mergeValues left right =
    { values = Set.union left.values right.values
    , conservative = left.conservative || right.conservative
    }


knownValues : List String -> ValueTouches
knownValues values =
    { values = Set.fromList values, conservative = False }


producedValues : TouchContext -> Set TypeName -> Expr -> ValueTouches
producedValues context active expression =
    let
        (Expr kind _ form) =
            expression

        known values =
            knownValues values

        unknown =
            { values = Set.singleton "*", conservative = True }

        own =
            case form of
                Global name _ ->
                    if Set.member (typeName name) active then
                        known []

                    else
                        let
                            made =
                                if isOpaque context.modules (Tuple.second (Types.split kind)) then
                                    known [ globalName name ]

                                else
                                    known []

                            dependency =
                                case Dict.get (typeName name) context.definitions of
                                    Just definition ->
                                        producedValues context (Set.insert (typeName name) active) definition.body

                                    Nothing ->
                                        unknown
                        in
                        mergeValues made dependency

                External view _ ->
                    if isOpaque context.modules (Tuple.second (Types.split kind)) then
                        known [ view ]

                    else
                        known []

                Constructor constructor _ ->
                    let
                        isOtherResult result =
                            case result of
                                Checked.Named name _ ->
                                    name == constructor.owner

                                _ ->
                                    False
                    in
                    if List.any isOtherResult context.otherResults then
                        known [ globalName constructor.owner ++ "." ++ constructor.name ]

                    else
                        known []

                Apply head _ ->
                    case head of
                        Expr _ _ (Local _ _) ->
                            unknown

                        _ ->
                            known []

                _ ->
                    known []

        children =
            Core.children form |> List.map (producedValues context active)
    in
    List.foldl mergeValues own children


mergeFields : FieldTouches -> FieldTouches -> FieldTouches
mergeFields left right =
    { fields = Set.union left.fields right.fields
    , conservative = left.conservative || right.conservative
    }


unknownFields : TouchContext -> FieldTouches
unknownFields context =
    { fields = context.allFields, conservative = True }


knownFields : Set String -> FieldTouches
knownFields fields =
    { fields = fields, conservative = False }


unchangedField : Dict Int (Set String) -> String -> Expr -> Bool
unchangedField environment label value =
    case value of
        Expr _ _ (Part target step) ->
            case ( target, step ) of
                ( Expr _ _ (Local local _), Label original ) ->
                    if label /= original then
                        False

                    else
                        case Dict.get local environment of
                            Just fields ->
                                Set.isEmpty fields

                            Nothing ->
                                False

                _ ->
                    False

        _ ->
            False


changedFields :
    TouchContext
    -> Set TypeName
    -> Dict Int (Set String)
    -> Expr
    -> FieldTouches
changedFields context active environment expression =
    let
        (Expr _ _ form) =
            expression

        changed =
            changedFields context active environment

        unknown =
            unknownFields context

        fromLet (Group _ bindings) body =
            let
                step (Binding local _ _ bindingBody) ( innerScope, innerConservative ) =
                    let
                        bindingResult =
                            changedFields context active innerScope bindingBody
                    in
                    ( Dict.insert local bindingResult.fields innerScope
                    , innerConservative || bindingResult.conservative
                    )

                ( letScope, letConservative ) =
                    List.foldl step ( environment, False ) bindings

                letResult =
                    changedFields context active letScope body
            in
            { letResult | conservative = letConservative || letResult.conservative }

        fromApply head arguments =
            case head of
                Expr _ _ (Global name _) ->
                    if Set.member (typeName name) active then
                        unknown

                    else
                        case Dict.get (typeName name) context.definitions of
                            Just definition ->
                                case definition.body of
                                    Expr _ _ (Lambda parameters body) ->
                                        if List.length parameters /= List.length arguments then
                                            unknown

                                        else
                                            let
                                                step ( parameter, value ) ( innerScope, innerConservative ) =
                                                    let
                                                        argumentResult =
                                                            changed value
                                                    in
                                                    ( Dict.insert parameter.local argumentResult.fields innerScope
                                                    , innerConservative || argumentResult.conservative
                                                    )

                                                ( applyScope, applyConservative ) =
                                                    List.map2 Tuple.pair parameters arguments
                                                        |> List.foldl step ( environment, False )

                                                applyResult =
                                                    changedFields context
                                                        (Set.insert (typeName name) active)
                                                        applyScope
                                                        body
                                            in
                                            { applyResult
                                                | conservative =
                                                    applyConservative
                                                        || applyResult.conservative
                                            }

                                    _ ->
                                        unknown

                            Nothing ->
                                unknown

                _ ->
                    unknown
    in
    case form of
        Tuple (first :: _) ->
            changed first

        Tuple [] ->
            unknown

        Local local _ ->
            Dict.get local environment
                |> Maybe.map knownFields
                |> Maybe.withDefault unknown

        Update target replacements ->
            mergeFields (changed target)
                (knownFields (replacements |> List.map Tuple.first |> Set.fromList))

        Record replacements ->
            replacements
                |> List.filter (\( label, value ) -> not (unchangedField environment label value))
                |> List.map Tuple.first
                |> Set.fromList
                |> knownFields

        If _ whenTrue whenFalse ->
            mergeFields (changed whenTrue) (changed whenFalse)

        Match _ _ branches ->
            branches
                |> List.map (\(Branch _ branchBody) -> changed branchBody)
                |> List.foldl mergeFields (knownFields Set.empty)

        Let group body ->
            fromLet group body

        Apply head arguments ->
            fromApply head arguments

        _ ->
            unknown


typeCases : Modules -> GlobalName -> Maybe (List ( Case, List Checked.Type ))
typeCases modules name =
    Dict.get (moduleKey name.home) modules
        |> Maybe.andThen
            (\owner ->
                owner.types
                    |> List.filter (\definition -> typeName definition.name == typeName name)
                    |> List.head
            )
        |> Maybe.map .cases


messageBranches :
    Modules
    -> List Parameter
    -> Expr
    -> Checked.Type
    -> List ( String, Expr )
messageBranches modules parameters body message =
    let
        fallback =
            case message of
                Checked.Named name _ ->
                    case typeCases modules name of
                        Just cases ->
                            if List.isEmpty cases then
                                [ ( "*", body ) ]

                            else
                                cases |> List.map (\( constructor, _ ) -> ( constructor.name, body ))

                        Nothing ->
                            [ ( "*", body ) ]

                _ ->
                    [ ( "*", body ) ]

        branchBodyAt index branches =
            branches
                |> List.drop index
                |> List.head
                |> Maybe.map (\(Branch _ branch) -> branch)
    in
    case body of
        Expr _ _ (Match subject tree branches) ->
            case ( subject, parameters ) of
                ( Expr _ _ (Local local _), first :: _ ) ->
                    if local /= first.local then
                        fallback

                    else
                        let
                            leaves label current =
                                case current of
                                    Leaf index _ ->
                                        case branchBodyAt index branches of
                                            Just branch ->
                                                [ ( label, branch ) ]

                                            Nothing ->
                                                []

                                    Switch _ tests otherwise ->
                                        let
                                            fromTests =
                                                tests
                                                    |> List.concatMap
                                                        (\( test, next ) ->
                                                            let
                                                                nextLabel =
                                                                    case ( label, test ) of
                                                                        ( "*", CaseTest constructor ) ->
                                                                            constructor.name

                                                                        _ ->
                                                                            label
                                                            in
                                                            leaves nextLabel next
                                                        )

                                            fromOtherwise =
                                                case otherwise of
                                                    Just next ->
                                                        leaves "*" next

                                                    Nothing ->
                                                        []
                                        in
                                        fromTests ++ fromOtherwise

                                    Stuck _ ->
                                        []
                        in
                        leaves "*" tree

                _ ->
                    fallback

        _ ->
            fallback


recordTouches :
    TouchContext
    -> Definition
    -> List Parameter
    -> Expr
    -> Checked.Type
    -> List Touch
recordTouches context definition parameters body message =
    let
        recordType =
            Checked.Record context.recordFields Nothing

        environment =
            parameters
                |> List.drop 1
                |> List.take 1
                |> List.filter
                    (\parameter ->
                        Model.typeKey parameter.kind == Model.typeKey recordType
                    )
                |> List.map (\parameter -> ( parameter.local, Set.empty ))
                |> Dict.fromList
    in
    messageBranches context.modules parameters body message
        |> List.map
            (\( messageName, branch ) ->
                let
                    values =
                        producedValues context Set.empty branch

                    changed =
                        changedFields context Set.empty environment branch
                in
                { function = globalName definition.name
                , message = messageName
                , fields = Set.toList changed.fields
                , values = Set.toList values.values
                , conservative =
                    messageName
                        == "*"
                        || values.conservative
                        || changed.conservative
                }
            )


recordContext :
    Modules
    -> Dict TypeName Definition
    -> Dict String Checked.Type
    -> List Checked.Type
    -> TouchContext
recordContext modules definitions fields otherResults =
    { modules = modules
    , definitions = definitions
    , allFields = fields |> Dict.keys |> Set.fromList
    , recordFields = fields
    , otherResults = otherResults
    }


namedTouches :
    Modules
    -> Definition
    -> List Checked.Type
    -> Checked.Type
    -> List Touch
namedTouches modules definition arguments result =
    case ( arguments, result ) of
        ( (Checked.Named message _) :: restArguments, Checked.Tuple (model :: _) ) ->
            if List.any (\argument -> Model.typeKey argument == Model.typeKey model) restArguments then
                let
                    cases =
                        typeCases modules message
                            |> Maybe.map (List.map (Tuple.first >> .name))
                            |> Maybe.withDefault [ "*" ]
                in
                cases
                    |> List.map
                        (\messageName ->
                            { function = globalName definition.name
                            , message = messageName
                            , fields = [ "*" ]
                            , values = [ "*" ]
                            , conservative = True
                            }
                        )

            else
                []

        _ ->
            []


definitionTouches :
    Modules
    -> Dict TypeName Definition
    -> Definition
    -> List Touch
definitionTouches modules definitions definition =
    let
        ( arguments, result ) =
            Types.split (bodyType definition)
    in
    case definition.body of
        Expr _ _ (Lambda parameters body) ->
            case ( arguments, result ) of
                ( message :: _, Checked.Tuple ((Checked.Record fields Nothing) :: otherResults) ) ->
                    if Dict.isEmpty fields then
                        namedTouches modules definition arguments result

                    else
                        recordTouches
                            (recordContext modules definitions fields otherResults)
                            definition
                            parameters
                            body
                            message

                _ ->
                    namedTouches modules definition arguments result

        _ ->
            []


touches : Modules -> List Touch
touches modules =
    let
        definitions =
            indexDefinitions modules
    in
    modules
        |> Dict.values
        |> List.filter (\owner -> owner.home.package == "app")
        |> List.concatMap definitionsOfModule
        |> List.concatMap (definitionTouches modules definitions)
        |> List.sortBy (\touch -> ( touch.function, touch.message ))



-- SNAPSHOT OF THE CURRENT PROJECT


ruleEntries : List String -> List Answer -> List Rule -> List Entry
ruleEntries touched report listedRules =
    listedRules
        |> List.map
            (\rule ->
                let
                    suffix =
                        "/" ++ rule.label

                    relevant =
                        report
                            |> List.filter
                                (\answer -> String.endsWith suffix answer.property.name)

                    status =
                        if List.isEmpty relevant then
                            "unknown: no exposed producer"

                        else if List.any (\answer -> answer.verdict == Refuted) relevant then
                            "refuted"

                        else if List.any (\answer -> answer.verdict == Unknown) relevant then
                            "unknown"

                        else
                            "proved"
                in
                { name = globalName rule.definition.name
                , kind = "rule"
                , typeText = typeText rule.target
                , elm = rule.text
                , hash = Hashes.hash rule.text
                , status = status
                , touches = touched
                }
            )


conditionEntries : List String -> List Answer -> Modules -> List Entry
conditionEntries touched report modules =
    modules
        |> Dict.values
        |> List.concatMap
            (\owner ->
                owner.conditions
                    |> List.map
                        (\condition ->
                            let
                                kind =
                                    case condition.kind of
                                        Requires ->
                                            "requires"

                                        Ensures ->
                                            "ensures"

                                subject =
                                    { home = condition.function.home
                                    , name =
                                        condition.function.name
                                            ++ "/"
                                            ++ kind
                                            ++ String.fromInt condition.number
                                    }

                                status =
                                    report
                                        |> List.filter (\answer -> answer.property == subject)
                                        |> List.head
                                        |> Maybe.map (.verdict >> verdictWord)
                                        |> Maybe.withDefault "premise"

                                elmText =
                                    kind ++ " " ++ condition.text

                                predicateKind =
                                    case condition.predicate of
                                        Expr predicateType _ _ ->
                                            predicateType
                            in
                            { name = globalName subject
                            , kind = kind
                            , typeText = typeText predicateKind
                            , elm = elmText
                            , hash = Hashes.hash elmText
                            , status = status
                            , touches = touched
                            }
                        )
            )


lastNewlineAtOrBefore : Int -> String -> Int
lastNewlineAtOrBefore limit text =
    String.indexes "\n" text
        |> List.filter (\at -> at <= limit)
        |> List.reverse
        |> List.head
        |> Maybe.withDefault -1


obligationEntry :
    Modules
    -> Sources
    -> List String
    -> Answer
    -> Maybe Entry
obligationEntry modules sources touched answer =
    case Dict.get (moduleKey answer.property.home) modules of
        Nothing ->
            Nothing

        Just owner ->
            let
                original =
                    { home = answer.property.home
                    , name =
                        answer.property.name
                            |> String.split "/"
                            |> List.head
                            |> Maybe.withDefault answer.property.name
                    }

                foundDefinition =
                    owner.definitions
                        |> List.concatMap Tuple.second
                        |> List.filter (\definition -> typeName definition.name == typeName original)
                        |> List.head
            in
            case foundDefinition of
                Nothing ->
                    Nothing

                Just definition ->
                    let
                        site =
                            bodySite definition

                        range =
                            owner.sites
                                |> List.drop site
                                |> List.head
                                |> Maybe.withDefault (Range 0 0 0 0 0 0)

                        (Range rangeStart _ _ rangeEnd _ _) =
                            range

                        annotationStart =
                            Dict.get (typeName original) owner.annotations
                                |> Maybe.map
                                    (\(At (Range start _ _ _ _ _) _) -> start)
                                |> Maybe.withDefault rangeStart

                        source =
                            Dict.get (moduleKey owner.home) sources |> Maybe.withDefault ""

                        lineStart =
                            lastNewlineAtOrBefore (max 0 (annotationStart - 1)) source + 1

                        finish =
                            max lineStart rangeEnd

                        elmText =
                            String.slice lineStart finish source

                        status =
                            case answer.bound of
                                Just _ ->
                                    "bounded"

                                Nothing ->
                                    verdictWord answer.verdict
                    in
                    Just
                        { name = globalName answer.property
                        , kind = "obligation"
                        , typeText = typeText (bodyType definition)
                        , elm = elmText
                        , hash = Hashes.hash elmText
                        , status = status
                        , touches = touched
                        }


snapshot : Modules -> List Answer -> List Entry
snapshot modules report =
    snapshotWith Dict.empty modules report


snapshotWith : Sources -> Modules -> List Answer -> List Entry
snapshotWith sources modules report =
    let
        prepared =
            Rules.prepare (\_ -> False) modules

        touched =
            touches modules
                |> List.concatMap
                    (\touch ->
                        (touch.fields ++ touch.values)
                            |> List.map
                                (\target ->
                                    formatTouch
                                        { function = touch.function
                                        , message = touch.message
                                        , target = target
                                        }
                                )
                    )

        ruleList =
            ruleEntries touched report prepared.rules

        conditionList =
            conditionEntries touched report modules

        conditionNames =
            conditionList |> List.map .name |> Set.fromList

        obligations =
            report
                |> List.filter
                    (\answer -> not (Set.member (globalName answer.property) conditionNames))
                |> List.filterMap (obligationEntry modules sources touched)
    in
    ruleList ++ conditionList ++ obligations |> List.sortBy .name


{-| What to read about the rules after a change, and the rules as they are now, for the next time. `title` says what
`before` was.
-}
review : { title : String, before : List Entry } -> Sources -> Modules -> List Answer -> ( String, String )
review { title, before } sources modules answers =
    let
        current =
            snapshotWith sources modules answers

        footprint { function, message, fields, values, conservative } =
            "- "
                ++ function
                ++ "/"
                ++ message
                ++ ": "
                ++ String.join ", " fields
                ++ "; values "
                ++ String.join ", " values
                ++ (if conservative then
                        " (overapproximation)"

                    else
                        ""
                   )

        footprints =
            touches modules |> List.map footprint |> String.join "\n"
    in
    ( propose title before current ++ "\n## Current step footprints\n" ++ footprints ++ "\n", payload current )
