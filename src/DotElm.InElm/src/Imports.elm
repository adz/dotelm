module Imports exposing (Imported, moduleKey, read, reportUnexposed)

{-| What the imports of a module bring into it, and what errors elsewhere leave in doubt.
-}

import Checked exposing (..)
import Context exposing (Context)
import Dict exposing (Dict)
import Reports exposing (Reports, report)
import Scope exposing (Candidate(..), Scope)
import Set exposing (Set)
import Suggestions
import Syntax exposing (Exposed(..), Exposing(..), Import(..), Located(..), Name, QualifiedName, Range)


{-| `uncertain` has the qualifiers that may hold more than can be seen, and "" for names without one.
-}
type alias Imported =
    { values : Scope ValueInfo
    , types : Scope TypeInfo
    , operators : Scope OperatorInfo
    , qualifiers : Dict String ModuleId
    , uncertain : Dict String (List String)
    , refused : Set String
    , reports : Reports
    }


moduleKey : ModuleId -> ( String, List String )
moduleKey id =
    ( id.package, id.name )


dotted : List String -> String
dotted parts =
    String.join "." parts


read : Context -> List (Located Import) -> Reports -> Imported
read context imports reports =
    let
        repeats =
            if context.lastCounts then
                []

            else
                repeated imports

        tell item now =
            let
                found =
                    String.concat [ "'", item.name, "' from ", item.before, " and from ", item.after ]
            in
            now |> report "R022" item.range "one import of each type name" found [] |> Tuple.second

        nothing =
            { values = Scope.empty
            , types = Scope.empty
            , operators = Scope.empty
            , qualifiers = Dict.empty
            , uncertain = Dict.empty
            , refused = repeats |> List.map .name |> Set.fromList
            , reports = repeats |> List.foldl tell reports
            }

        unwritten ((Import (At range _) _ _) as declaration) =
            At range declaration
    in
    nothing
        |> foldOver (List.map unwritten context.defaults) (readOne context False)
        |> foldOver imports (readOne context True)


foldOver : List item -> (item -> state -> state) -> state -> state
foldOver items step state =
    items |> List.foldl step state



-- TYPES NAMED TWICE


type alias Repeated =
    { name : String, before : String, after : String, range : Range }


{-| Types that are named in more than one import. The same type named again from the same module is one import too many,
but no doubt about what the name means.
-}
repeated : List (Located Import) -> List Repeated
repeated imports =
    let
        named (At _ (Import (At _ name) _ exposing_)) =
            case exposing_ of
                Just (At _ (Explicit items)) ->
                    items |> List.filterMap (typeFrom (dotted name))

                _ ->
                    []

        typeFrom home (At _ item) =
            case item of
                ExposedType name _ ->
                    Just ( home, name )

                _ ->
                    Nothing

        look ( home, At range name ) ( found, homes ) =
            ( case Dict.get name homes of
                Just before ->
                    if before == home then
                        found

                    else
                        { name = name, before = before, after = home, range = range } :: found

                Nothing ->
                    found
            , Dict.insert name home homes
            )
    in
    imports |> List.concatMap named |> List.foldl look ( [], Dict.empty ) |> Tuple.first |> List.reverse



-- ADDING NAMES


doubt : String -> List String -> Imported -> Imported
doubt qualifier ids imported =
    let
        all =
            case Dict.get qualifier imported.uncertain of
                Just before ->
                    distinct (before ++ ids)

                Nothing ->
                    ids
    in
    { imported | uncertain = Dict.insert qualifier all imported.uncertain }


exposeValue : String -> Candidate ValueInfo -> Imported -> Imported
exposeValue text candidate imported =
    { imported | values = Scope.expose text candidate imported.values }


{-| A type named in an import. One that was refused is told once, where it is imported, and not again wherever it is
used.
-}
exposeType : Context -> String -> Candidate TypeInfo -> Imported -> Imported
exposeType context text candidate imported =
    if context.lastCounts || Set.member text imported.refused then
        { imported | types = Scope.replace text candidate imported.types }

    else
        { imported | types = Scope.expose text candidate imported.types }


exposeOperator : Context -> String -> Candidate OperatorInfo -> Imported -> Imported
exposeOperator context text candidate imported =
    if context.lastCounts then
        { imported | operators = Scope.replace text candidate imported.operators }

    else
        { imported | operators = Scope.expose text candidate imported.operators }


known : { info | name : GlobalName } -> Candidate { info | name : GlobalName }
known info =
    Known info.name info


{-| A name that a module does not expose. Nobody can change a library, so there the advice is what it does offer.
-}
reportUnexposed : Context -> ModuleId -> Range -> String -> String -> Reports -> ( String, Reports )
reportUnexposed context id range kind written reports =
    let
        ( reported, next ) =
            reports |> report "R002" range ("exposed " ++ kind) ("unexposed " ++ kind ++ " '" ++ written ++ "'") []
    in
    case Dict.get (moduleKey id) context.dependencies of
        Just (Ready contract) ->
            if id.package == context.home.package then
                ( reported, next )

            else
                let
                    names =
                        if kind == "type" then
                            Dict.keys contract.types

                        else
                            Dict.keys contract.values

                    advice =
                        String.concat
                            [ "Use what ", dotted id.name, " exposes: ", String.join ", " names, ".", elsewhere ]

                    elsewhere =
                        Suggestions.elsewhere id.name (Dict.keys context.visible)
                in
                ( reported, Reports.advise advice next )

        _ ->
            ( reported, next )


{-| Records an error and then uses its ID.
-}
telling : (Reports -> ( String, Reports )) -> (String -> Imported -> Imported) -> Imported -> Imported
telling tell use imported =
    let
        ( id, reports ) =
            tell imported.reports
    in
    use id { imported | reports = reports }



-- ONE IMPORT


{-| `isWritten` is false for the imports that every module has.
-}
readOne : Context -> Bool -> Located Import -> Imported -> Imported
readOne context isWritten (At _ (Import ((At range parts) as name) alias_ exposing_)) imported =
    let
        qualifier =
            case alias_ of
                Just (At _ text) ->
                    text

                Nothing ->
                    dotted parts

        items =
            exposing_ |> Maybe.map (\(At _ value) -> value)
    in
    if isKernel parts then
        if context.allowKernel then
            imported

        else
            imported |> telling (report "R010" range "public Elm module" "kernel module" []) (\_ next -> next)

    else
        let
            dependency =
                dependencyOf context parts

            home =
                homeOf dependency

            next =
                { imported | qualifiers = Dict.insert qualifier home imported.qualifiers }

            mentioned =
                if isWritten then
                    { next | reports = next.reports |> Reports.homeMention range home |> mentionItems home items }

                else
                    next
        in
        case dependency of
            Ready contract ->
                mentioned |> bringIn context qualifier contract items

            Blocked id surface ids ->
                let
                    ( causes, told ) =
                        causesOf context name ids mentioned
                in
                told |> bringBlocked context qualifier (Unread id surface causes) items


isKernel : List String -> Bool
isKernel parts =
    case parts of
        "Elm" :: "Kernel" :: _ ->
            True

        _ ->
            False


dependencyOf : Context -> List String -> Dependency
dependencyOf context parts =
    case Dict.get parts context.visible of
        Just id ->
            context.dependencies |> Dict.get (moduleKey id) |> Maybe.withDefault (Blocked id Nothing [])

        Nothing ->
            Blocked { package = "", name = parts } Nothing []


homeOf : Dependency -> ModuleId
homeOf dependency =
    case dependency of
        Ready contract ->
            contract.home

        Blocked id _ _ ->
            id


mentionItems : ModuleId -> Maybe Exposing -> Reports -> Reports
mentionItems home items reports =
    let
        one (At _ item) =
            case item of
                ExposedValue name ->
                    mentionOne name ValueKey

                ExposedType name _ ->
                    mentionOne name TypeKey

                ExposedOperator name ->
                    mentionOne name OperatorKey

        mentionOne (At range text) key =
            Reports.mention (At range [ text ]) (key { home = home, name = text })
    in
    case items of
        Just (Explicit names) ->
            names |> List.foldl one reports

        _ ->
            reports


{-| The errors that leave a module unknown: its own, those found at this import before, or that there is no such module.
-}
causesOf : Context -> QualifiedName -> List String -> Imported -> ( List String, Imported )
causesOf context (At range parts) ids imported =
    let
        before =
            context.problems
                |> List.filter (\error -> error.path == imported.reports.path && error.range == range)
                |> List.map .id
    in
    if not (List.isEmpty ids) then
        ( ids, imported )

    else if not (List.isEmpty before) then
        ( before, imported )

    else
        let
            ( id, reports ) =
                imported.reports
                    |> report "R001" range "visible module" ("unknown module '" ++ dotted parts ++ "'") []
                    |> Tuple.mapSecond (Reports.advise (Suggestions.forModule parts (Dict.keys context.visible)))
        in
        ( [ id ], { imported | reports = reports } )


bringIn : Context -> String -> Interface -> Maybe Exposing -> Imported -> Imported
bringIn context qualifier contract items imported =
    let
        qualified =
            { imported
                | values = imported.values |> addAll (Scope.qualify qualifier) contract.values
                , types = imported.types |> addAll (Scope.qualify qualifier) contract.types
            }
    in
    case items of
        Nothing ->
            qualified

        Just (Explicit names) ->
            names |> List.foldl (exposeFrom context contract) qualified

        Just ExposeAll ->
            { qualified
                | values = qualified.values |> addAll Scope.expose contract.values
                , types = qualified.types |> addAll Scope.expose contract.types
                , operators = qualified.operators |> addAll Scope.expose contract.operators
            }


addAll :
    (String -> Candidate { info | name : GlobalName } -> scope -> scope)
    -> Dict String { info | name : GlobalName }
    -> scope
    -> scope
addAll add infos scope =
    infos |> Dict.foldl (\text info -> add text (known info)) scope


exposeFrom : Context -> Interface -> Located Exposed -> Imported -> Imported
exposeFrom context contract (At range item) imported =
    let
        name text =
            { home = contract.home, name = text }

        shown text =
            dotted contract.home.name ++ "." ++ text
    in
    case item of
        ExposedValue (At _ text) ->
            case Dict.get text contract.values of
                Just info ->
                    imported |> exposeValue text (known info)

                Nothing ->
                    imported
                        |> telling (reportUnexposed context contract.home range "value" (shown text))
                            (\id -> exposeValue text (Unusable (name text) [ id ]))

        ExposedOperator (At _ text) ->
            case Dict.get text contract.operators of
                Just info ->
                    imported |> exposeOperator context text (known info)

                Nothing ->
                    imported
                        |> telling
                            (report "R002" range "exposed operator" ("unexposed operator '" ++ shown text ++ "'") [])
                            (\id -> exposeOperator context text (Unusable (name text) [ id ]))

        ExposedType (At _ text) constructors ->
            case Dict.get text contract.types of
                Just info ->
                    imported
                        |> exposeType context text (known info)
                        |> exposeMembers contract range text constructors info

                Nothing ->
                    imported
                        |> telling (reportUnexposed context contract.home range "type" (shown text))
                            (\id -> exposeType context text (Unusable (name text) [ id ]))


{-| The values that come with a type: the constructors of a custom one, or the one that makes a record.
-}
exposeMembers : Interface -> Range -> String -> Bool -> TypeInfo -> Imported -> Imported
exposeMembers contract range text constructors info imported =
    case info.shape of
        Union cases ->
            if constructors then
                cases |> List.foldl (exposeConstructor contract) imported

            else
                imported

        Alias body ->
            let
                next =
                    if constructors then
                        imported
                            |> telling
                                (report "R013" range "custom union type" (aliasKind body ++ " '" ++ text ++ "'") [])
                                (\_ now -> now)

                    else
                        imported
            in
            case Dict.get text contract.values of
                Just value ->
                    if isRecordConstructor value then
                        next |> exposeValue text (known value)

                    else
                        next

                Nothing ->
                    next

        _ ->
            imported


exposeConstructor : Interface -> ConstructorInfo -> Imported -> Imported
exposeConstructor contract constructor imported =
    case Dict.get constructor.name.name contract.values of
        Just value ->
            imported |> exposeValue constructor.name.name (known value)

        Nothing ->
            imported



-- A MODULE THAT CANNOT BE READ


{-| Its names when they are known, and the errors that leave it unread.
-}
type alias Unread =
    { home : ModuleId, surface : Maybe Surface, causes : List String }


bringBlocked : Context -> String -> Unread -> Maybe Exposing -> Imported -> Imported
bringBlocked context qualifier unread items imported =
    let
        qualified =
            case unread.surface of
                Nothing ->
                    imported |> doubt qualifier unread.causes

                Just surface ->
                    { imported
                        | values =
                            imported.values |> addUnread (Scope.qualify qualifier) unread (Set.toList surface.values)
                        , types =
                            imported.types |> addUnread (Scope.qualify qualifier) unread (Dict.keys surface.types)
                    }
    in
    case ( items, unread.surface ) of
        ( Nothing, _ ) ->
            qualified

        ( Just (Explicit names), _ ) ->
            names |> List.foldl (exposeUnread context unread) qualified

        ( Just ExposeAll, Nothing ) ->
            qualified |> doubt "" unread.causes

        ( Just ExposeAll, Just surface ) ->
            { qualified
                | values = qualified.values |> addUnread Scope.expose unread (Set.toList surface.values)
                , types = qualified.types |> addUnread Scope.expose unread (Dict.keys surface.types)
                , operators = qualified.operators |> addUnread Scope.expose unread (Set.toList surface.operators)
            }


unusable : Unread -> String -> Candidate info
unusable unread text =
    Unusable { home = unread.home, name = text } unread.causes


addUnread : (String -> Candidate info -> scope -> scope) -> Unread -> List String -> scope -> scope
addUnread add unread names scope =
    names |> List.foldl (\text -> add text (unusable unread text)) scope


exposeUnread : Context -> Unread -> Located Exposed -> Imported -> Imported
exposeUnread context unread (At _ item) imported =
    case item of
        ExposedValue (At _ text) ->
            imported |> exposeValue text (unusable unread text)

        ExposedOperator (At _ text) ->
            imported |> exposeOperator context text (unusable unread text)

        ExposedType (At _ text) constructors ->
            let
                -- Which constructors belong to the type is not known, so any name it might have brought in is in doubt.
                doubted =
                    if constructors then
                        doubt "" unread.causes

                    else
                        identity

                mayBeValue =
                    unread.surface |> Maybe.map (\surface -> Set.member text surface.values) |> Maybe.withDefault True

                next =
                    imported |> exposeType context text (unusable unread text) |> doubted
            in
            if mayBeValue then
                next |> exposeValue text (unusable unread text)

            else
                next
