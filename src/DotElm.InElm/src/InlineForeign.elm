module InlineForeign exposing (bindings, claims, claimsByHand)

{-| The .NET reader gets resolved Elm types, so an alias or an import cannot change what type is compared.
-}

import Catalog exposing (Catalog)
import Checked exposing (Type(..))
import Dict exposing (Dict)
import Editor.Json exposing (encodeArray, encodeFields, encodeString)
import ForeignCases exposing (Handed)
import ForeignSyntax
import Parsing
import Project
import Set exposing (Set)
import Syntax
    exposing
        ( DotnetKind(..)
        , ForeignImport(..)
        , ForeignLine(..)
        , Header(..)
        , Import(..)
        , Located(..)
        , ModuleKind(..)
        , Range(..)
        )
import TypeText


type alias Source fields =
    { fields | home : Checked.ModuleId, path : String, tree : Parsing.Report }


type alias Member =
    { member : String, operation : String, line : Int }


bindings : Project.Analysis -> String
bindings analysis =
    analysis.pages |> List.concatMap bindingsIn |> encodeArray


bindingsIn : Project.Page -> List String
bindingsIn page =
    if List.isEmpty page.errors then
        case page.resolved of
            Just resolved ->
                ForeignSyntax.bindings page.tree.declarations
                    |> List.filterMap (binding page resolved.handed)

            Nothing ->
                []

    else
        []


binding : Source fields -> Dict String Handed -> ForeignSyntax.Binding -> Maybe String
binding source handed one =
    let
        (At _ name) =
            one.name
    in
    Maybe.map2
        (\target { scheme, cases } ->
            encodeFields
                (identity source name target
                    ++ [ ( "pure", bool (isPure one.lines) )
                       , ( "reason", optional (reasonOf one.lines) )
                       , ( "signature", encodeString (TypeText.mono scheme.variables scheme.body) )
                       , ( "types", encodeArray (List.map kind (arrowParts scheme.body)) )
                       , ( "cases", encodeArray (List.map oneCase cases) )
                       ]
                )
        )
        (member source.tree one.lines)
        (Dict.get name handed)


oneCase : Checked.ConstructorInfo -> String
oneCase one =
    let
        made =
            arrowParts one.scheme.body |> List.reverse |> List.head |> Maybe.withDefault Unit
    in
    encodeFields
        [ ( "name", encodeString one.name.name )
        , ( "fields", encodeArray (List.map kind one.arguments) )
        , ( "makes", kind made )
        ]


identity : Source fields -> String -> Member -> List ( String, String )
identity source name target =
    [ ( "package", encodeString source.home.package )
    , ( "module", encodeString (String.join "." source.home.name) )
    , ( "function", encodeString name )
    , ( "path", encodeString source.path )
    , ( "line", String.fromInt target.line )
    , ( "member", encodeString target.member )
    , ( "operation", encodeString target.operation )
    ]


member : Parsing.Report -> List (Located ForeignLine) -> Maybe Member
member tree lines =
    let
        alias (At _ entry) =
            case entry of
                DotnetImport (At _ parts) (At _ name) ->
                    Just ( name, parts )

                NativeImport _ _ ->
                    Nothing

        aliases =
            tree.foreignImports |> List.filterMap alias |> Dict.fromList

        expand parts =
            case parts of
                first :: rest ->
                    (Dict.get first aliases |> Maybe.withDefault [ first ]) ++ rest

                [] ->
                    []

        read (At (Range _ line _ _ _ _) entry) =
            case entry of
                DotnetMember operation (At _ parts) ->
                    Just { operation = operationName operation, member = String.join "." (expand parts), line = line }

                _ ->
                    Nothing
    in
    List.filterMap read lines |> List.head


operationName : DotnetKind -> String
operationName operation =
    case operation of
        Syntax.Member ->
            "member"

        New ->
            "new"


isPure : List (Located ForeignLine) -> Bool
isPure lines =
    not (List.isEmpty (reasons lines))


reasonOf : List (Located ForeignLine) -> Maybe String
reasonOf lines =
    reasons lines |> List.head |> Maybe.withDefault Nothing


reasons : List (Located ForeignLine) -> List (Maybe String)
reasons lines =
    let
        reason (At _ entry) =
            case entry of
                PureClaim text ->
                    Just text

                _ ->
                    Nothing
    in
    List.filterMap reason lines


optional : Maybe String -> String
optional text =
    Maybe.map encodeString text |> Maybe.withDefault "null"


bool : Bool -> String
bool value =
    if value then
        "true"

    else
        "false"


arrowParts : Type -> List Type
arrowParts body =
    case body of
        Function argument result ->
            argument :: arrowParts result

        _ ->
            [ body ]


kind : Type -> String
kind body =
    let
        nodes name package arguments =
            encodeArray (encodeString name :: encodeString package :: List.map kind arguments)
    in
    case body of
        Named name arguments ->
            nodes (String.join "." (name.home.name ++ [ name.name ])) name.home.package arguments

        Unit ->
            nodes "()" "" []

        Tuple arguments ->
            nodes "tuple" "" arguments

        _ ->
            nodes "?" "" []


{-| Each function that says `pure` in the modules that the project's own ones lead to.
-}
claims : Catalog -> Bool -> List Project.Written -> List String
claims catalog isLibrary files =
    let
        written =
            List.map ownSource files

        libraries =
            Dict.values catalog.packages |> List.concatMap (.sources >> Dict.values)

        add source =
            Dict.update source.home.name (Maybe.withDefault [] >> (++) (importedBy source) >> Just)

        reached =
            reachedFrom (List.foldl add Dict.empty libraries) (List.concatMap importedBy written) Set.empty

        own =
            if isLibrary then
                List.concatMap claimsIn written

            else
                []
    in
    own ++ (libraries |> List.filter (\{ home } -> Set.member home.name reached) |> List.concatMap claimsIn)


importedBy : Source fields -> List (List String)
importedBy { tree } =
    List.map (\(At _ (Import (At _ name) _ _)) -> name) tree.imports


reachedFrom : Dict (List String) (List (List String)) -> List (List String) -> Set (List String) -> Set (List String)
reachedFrom imports left found =
    case left of
        name :: rest ->
            if Set.member name found then
                reachedFrom imports rest found

            else
                reachedFrom imports
                    ((Dict.get name imports |> Maybe.withDefault []) ++ rest)
                    (Set.insert name found)

        [] ->
            found


ownSource : Project.Written -> Source {}
ownSource { name, path, text } =
    { home = { package = "app", name = name }, path = path, tree = Parsing.parse text }


claimsIn : Source fields -> List String
claimsIn source =
    let
        one { name, lines } =
            if isPure lines then
                member source.tree lines
                    |> Maybe.map
                        (\target -> claim source (nameOf name) (Just target.member) (reasonOf lines) target.line)

            else
                Nothing
    in
    byHand source ++ (ForeignSyntax.bindings source.tree.declarations |> List.filterMap one)


{-| The claims for functions whose .NET code is the library's own.
-}
claimsByHand : List Project.Written -> String
claimsByHand files =
    List.concatMap (ownSource >> byHand) files |> encodeArray


byHand : Source fields -> List String
byHand source =
    case source.tree.header of
        Just (At _ (Header Foreign _ _)) ->
            ForeignSyntax.claims source.tree.declarations
                |> Dict.toList
                |> List.map (\( name, { range, reason } ) -> claim source name Nothing reason (lineOf range))

        _ ->
            []


claim : Source fields -> String -> Maybe String -> Maybe String -> Int -> String
claim source name target reason line =
    let
        function =
            String.join "." (source.home.name ++ [ name ])
    in
    encodeFields
        [ ( "kind", encodeString "pure" )
        , ( "name", encodeString (Maybe.withDefault function target) )
        , ( "function", encodeString function )
        , ( "owner", encodeString function )
        , ( "reason", optional reason )
        , ( "path", encodeString source.path )
        , ( "line", String.fromInt line )
        ]


lineOf : Range -> Int
lineOf (Range _ line _ _ _ _) =
    line


nameOf : Syntax.Name -> String
nameOf (At _ name) =
    name
