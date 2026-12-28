module Editor.Core exposing (..)

{-| Shared data and lookups for the editor.
-}

import Catalog exposing (Catalog)
import Checked exposing (..)
import Context exposing (Context)
import Dict exposing (Dict)
import Editor.Text exposing (..)
import Infer exposing (Typed)
import Letters
import Lexing
import Parsing
import Project exposing (Analysis, Page, Settings, Written)
import Reports exposing (Diagnostic, Related)
import Resolve exposing (ResolvedModule)
import Resolved
import Set exposing (Set)
import Syntax
    exposing
        ( Associativity
        , BindingHead(..)
        , Condition(..)
        , Declaration(..)
        , Exposed(..)
        , Exposing(..)
        , Import(..)
        , Located(..)
        , Name
        , Range(..)
        )
import TypeText
import Types


application : String
application =
    "app"


type Kind
    = ValueKind
    | FunctionKind
    | TypeKind
    | ConstructorKind
    | FieldKind
    | ModuleKind


type alias Place =
    { page : Page, range : Range }


type alias Item =
    { name : String, kind : Kind, detail : String }


type Outline
    = Outline
        { name : String
        , kind : Kind
        , whole : Range
        , range : Range
        , inside : List Outline
        }


type alias Declared =
    { item : Outline, typeText : String, doc : Maybe String }


type Symbol
    = LocalSymbol ModuleId Int
    | GlobalSymbol OriginKey
    | HomeSymbol ModuleId


type alias State =
    { settings : Settings
    , catalog : Catalog
    , written : List Written
    , pages : List Page
    , byPath : Dict String Page
    , byKey : Dict ( String, List String ) Page
    , errors : List Diagnostic
    }


stateOf : Settings -> Catalog -> List Written -> Analysis -> State
stateOf settings catalog written analysis =
    { settings = settings
    , catalog = catalog
    , written = written
    , pages = analysis.pages
    , byPath = Dict.fromList (List.map (\page -> ( page.path, page )) analysis.pages)
    , byKey = Dict.fromList (List.map (\page -> ( keyOf page.home, page )) analysis.pages)
    , errors = analysis.errors
    }


withText : String -> String -> State -> State
withText path text state =
    let
        changed =
            state.written
                |> List.map
                    (\item ->
                        if item.path == path then
                            { item | text = text }

                        else
                            item
                    )

        analysis =
            Project.editor Project.Everything state.settings state.catalog changed
    in
    stateOf state.settings state.catalog changed analysis


keyOf : ModuleId -> ( String, List String )
keyOf home =
    ( home.package, home.name )


dotted : List String -> String
dotted =
    String.join "."


type alias RangeParts =
    { offset : Int
    , line : Int
    , column : Int
    , endOffset : Int
    , endLine : Int
    , endColumn : Int
    }


rangeParts : Range -> RangeParts
rangeParts (Range offset line column endOffset endLine endColumn) =
    { offset = offset
    , line = line
    , column = column
    , endOffset = endOffset
    , endLine = endLine
    , endColumn = endColumn
    }


rangeStart : Range -> Int
rangeStart (Range offset _ _ _ _ _) =
    offset


rangeEnd : Range -> Int
rangeEnd (Range _ _ _ endOffset _ _) =
    endOffset


findPage : State -> ModuleId -> Maybe Page
findPage state home =
    Dict.get (keyOf home) state.byKey


findPageByPath : State -> String -> Maybe Page
findPageByPath state path =
    Dict.get path state.byPath


originOf : State -> OriginKey -> Maybe Related
originOf state key =
    let
        home =
            (nameOfKey key).home
    in
    findPage state home
        |> Maybe.andThen
            (\page ->
                page.origins
                    |> firstJust
                        (\( other, place ) ->
                            if other == key then
                                Just place

                            else
                                Nothing
                        )
            )


distinctBy : (item -> comparable) -> List item -> List item
distinctBy key items =
    let
        step item ( seen, found ) =
            let
                identity =
                    key item
            in
            if Set.member identity seen then
                ( seen, found )

            else
                ( Set.insert identity seen, item :: found )
    in
    items |> List.foldl step ( Set.empty, [] ) |> Tuple.second |> List.reverse


firstJust : (item -> Maybe found) -> List item -> Maybe found
firstJust step items =
    case items of
        [] ->
            Nothing

        item :: rest ->
            case step item of
                Just found ->
                    Just found

                Nothing ->
                    firstJust step rest



-- WHAT IS DECLARED AND ITS TYPES


{-| A module can have tens of thousands of variables, and a type has a few.
-}
variablesAmong : Set Int -> Typed -> Dict Int VariableInfo
variablesAmong ids typed =
    typed.variables
        |> List.filter (\item -> Set.member item.id ids)
        |> List.map (\item -> ( item.id, item ))
        |> Dict.fromList


schemesOf : Typed -> Dict Int Scheme
schemesOf typed =
    typed.schemes |> Dict.fromList


variableIn : Dict Int VariableInfo -> Int -> VariableInfo
variableIn known id =
    Dict.get id known
        |> Maybe.withDefault { id = id, constraint = Unconstrained, recordOnly = False }


writtenAll : Typed -> List Type -> List String
writtenAll typed kinds =
    let
        ids =
            kinds
                |> List.foldl (\kind found -> Types.mentioned kind found) Set.empty

        variables =
            Set.toList ids |> List.map (variableIn (variablesAmong ids typed))
    in
    TypeText.monoAll variables kinds


writtenType : Typed -> Type -> String
writtenType typed kind =
    case writtenAll typed [ TypeText.short kind ] of
        first :: _ ->
            first

        [] ->
            ""


writtenScheme : Typed -> Scheme -> String
writtenScheme typed scheme =
    let
        body =
            TypeText.short scheme.body

        own =
            scheme.variables |> List.map (\item -> ( item.id, item )) |> Dict.fromList

        ids =
            Types.mentioned body Set.empty

        others =
            variablesAmong ids typed

        variables =
            Set.toList ids
                |> List.map
                    (\id ->
                        Dict.get id own |> Maybe.withDefault (variableIn others id)
                    )
    in
    TypeText.mono variables body


type alias LocatedNames =
    List ( Resolved.Binder, Type )


type alias FoundExpression =
    ( Resolved.Expr Type, LocatedNames )


type alias Around =
    ( Maybe (Resolved.Expr Type), LocatedNames )


patternType : Resolved.Pattern Type -> Type
patternType (Resolved.Pattern _ _ kind _) =
    kind


exprType : Resolved.Expr Type -> Type
exprType (Resolved.Expr _ _ kind _) =
    kind


exprRange : Resolved.Expr Type -> Range
exprRange (Resolved.Expr _ range _ _) =
    range


bound : Resolved.Pattern Type -> List ( Resolved.Binder, Type )
bound pattern =
    case pattern of
        Resolved.Pattern _ _ kind form ->
            case form of
                Resolved.BindPattern binder ->
                    [ ( binder, kind ) ]

                Resolved.ConstructorPattern _ items ->
                    List.concatMap bound items

                Resolved.TuplePattern items ->
                    List.concatMap bound items

                Resolved.ConsPattern head tail ->
                    bound head ++ bound tail

                Resolved.RecordPattern fields ->
                    let
                        kinds =
                            case kind of
                                Checked.Record table _ ->
                                    table

                                _ ->
                                    Dict.empty
                    in
                    fields
                        |> List.map
                            (\( name, binder ) ->
                                ( binder
                                , Dict.get name kinds |> Maybe.withDefault (Checked.Poison [])
                                )
                            )

                Resolved.AliasPattern inner binder ->
                    ( binder, kind ) :: bound inner

                Resolved.WildcardPattern ->
                    []

                Resolved.LiteralPattern _ ->
                    []

                Resolved.UnitPattern ->
                    []

                Resolved.NilPattern ->
                    []

                Resolved.BrokenPattern _ ->
                    []


headNames : Resolved.Binding Type -> List ( Resolved.Binder, Type )
headNames (Resolved.Binding item) =
    case item.head of
        Resolved.Function binder arguments ->
            let
                bodyType =
                    exprType item.body

                kind =
                    List.foldr
                        (\argument rest -> Checked.Function (patternType argument) rest)
                        bodyType
                        arguments
            in
            [ ( binder, kind ) ]

        Resolved.Destructure pattern ->
            bound pattern


definitions : Int -> List (Resolved.Group Type) -> LocatedNames -> ( LocatedNames, Maybe FoundExpression )
definitions offset groups names =
    let
        all =
            groups
                |> List.concatMap
                    (\(Resolved.Group item) -> item.bindings)

        innerNames =
            List.concatMap headNames all ++ names

        found =
            all
                |> firstJust
                    (\(Resolved.Binding item) ->
                        if not (has offset item.range) then
                            Nothing

                        else
                            let
                                arguments =
                                    case item.head of
                                        Resolved.Function _ foundArguments ->
                                            foundArguments

                                        Resolved.Destructure _ ->
                                            []
                            in
                            if has offset (exprRange item.body) || not (List.isEmpty arguments) then
                                Just
                                    ( item.body
                                    , List.concatMap bound arguments ++ innerNames
                                    )

                            else
                                Nothing
                    )
    in
    ( innerNames, found )


around : Int -> List (Resolved.Group Type) -> Around
around offset groups =
    case definitions offset groups [] of
        ( _, Just ( body, inner ) ) ->
            if has offset (exprRange body) then
                aroundLoop offset body inner

            else
                ( Nothing, inner )

        ( names, Nothing ) ->
            ( Nothing, names )


aroundLoop : Int -> Resolved.Expr Type -> LocatedNames -> Around
aroundLoop offset code names =
    case aroundNext offset code names of
        Just ( nextCode, nextNames ) ->
            aroundLoop offset nextCode nextNames

        Nothing ->
            ( Just code, names )


inside : Int -> LocatedNames -> List (Resolved.Expr Type) -> Maybe FoundExpression
inside offset names items =
    items
        |> firstJust
            (\item ->
                if has offset (exprRange item) then
                    Just ( item, names )

                else
                    Nothing
            )


aroundNext : Int -> Resolved.Expr Type -> LocatedNames -> Maybe FoundExpression
aroundNext offset code names =
    case code of
        Resolved.Expr _ _ _ form ->
            aroundForm offset form names


aroundForm : Int -> Resolved.Form Type -> LocatedNames -> Maybe FoundExpression
aroundForm offset form names =
    case form of
        Resolved.Tuple items ->
            inside offset names items

        Resolved.ListOf items ->
            inside offset names items

        Resolved.TextWith _ parts ->
            inside offset names parts

        Resolved.Then _ step rest ->
            inside offset names [ step, rest ]

        Resolved.Record fields ->
            inside offset names (List.map Tuple.second fields)

        Resolved.Update _ fields ->
            inside offset names (List.map Tuple.second fields)

        Resolved.Access target _ ->
            inside offset names [ target ]

        Resolved.Negate target ->
            inside offset names [ target ]

        Resolved.Apply head items ->
            inside offset names (head :: items)

        Resolved.Infix _ left right ->
            inside offset names [ left, right ]

        Resolved.If condition yes no ->
            inside offset names [ condition, yes, no ]

        Resolved.Lambda arguments body ->
            inside offset (List.concatMap bound arguments ++ names) [ body ]

        Resolved.Let bodyGroups body ->
            aroundLet offset bodyGroups body names

        Resolved.Case subject branches ->
            aroundCase offset subject branches names

        Resolved.Value _ ->
            Nothing

        Resolved.Literal _ ->
            Nothing

        Resolved.Unit ->
            Nothing

        Resolved.Accessor _ ->
            Nothing


aroundLet : Int -> List (Resolved.Group Type) -> Resolved.Expr Type -> LocatedNames -> Maybe FoundExpression
aroundLet offset bodyGroups body names =
    let
        ( nextNames, found ) =
            definitions offset bodyGroups names
    in
    case found of
        Just ( definedBody, inner ) ->
            if has offset (exprRange definedBody) then
                Just ( definedBody, inner )

            else
                inside offset nextNames [ body ]

        Nothing ->
            inside offset nextNames [ body ]


aroundCase :
    Int
    -> Resolved.Expr Type
    -> List ( Resolved.Pattern Type, Resolved.Expr Type )
    -> LocatedNames
    -> Maybe FoundExpression
aroundCase offset subject branches names =
    case inside offset names [ subject ] of
        Just found ->
            Just found

        Nothing ->
            branches
                |> firstJust
                    (\( pattern, body ) ->
                        inside offset (bound pattern ++ names) [ body ]
                    )


schemeOf : State -> GlobalName -> Maybe String
schemeOf state name =
    findPage state name.home |> Maybe.andThen (\page -> schemesIn page name.name)


{-| The types of what a module declares, by name. Whoever wants several asks `schemesIn page` once: to find one it goes
through the whole module.
-}
schemesIn : Page -> String -> Maybe String
schemesIn page =
    case ( page.resolved, page.typed ) of
        ( Just resolved, Just typed ) ->
            let
                schemes =
                    schemesOf typed

                declared =
                    around -1 typed.groups |> Tuple.second |> List.foldr add Dict.empty

                add ( binder, kind ) found =
                    case binder.global of
                        Just { home, name } ->
                            if home == page.home then
                                Dict.insert name ( binder.id, kind ) found

                            else
                                found

                        Nothing ->
                            found

                written ( id, kind ) =
                    case Dict.get id schemes of
                        Just scheme ->
                            writtenScheme typed scheme

                        Nothing ->
                            writtenType typed kind
            in
            \name ->
                case Dict.get name resolved.statics of
                    Just info ->
                        Just (schemeText info.scheme)

                    Nothing ->
                        Dict.get name declared |> Maybe.map written

        ( Just resolved, Nothing ) ->
            \name -> Dict.get name resolved.statics |> Maybe.map (.scheme >> schemeText)

        ( Nothing, _ ) ->
            \_ -> Nothing


conditionsOf : State -> GlobalName -> List String
conditionsOf state name =
    findPage state name.home
        |> Maybe.map
            (\page ->
                page.tree.declarations
                    |> firstJust
                        (\(At _ declaration) ->
                            case declaration of
                                Syntax.ConditionedValue (Syntax.Named (At _ defined) _) conditions _ ->
                                    if defined == name.name then
                                        Just
                                            (conditions
                                                |> List.map
                                                    (\(At range _) ->
                                                        String.slice (rangeStart range) (rangeEnd range) page.text
                                                    )
                                            )

                                    else
                                        Nothing

                                _ ->
                                    Nothing
                        )
                    |> Maybe.withDefault []
            )
        |> Maybe.withDefault []


typeText : State -> GlobalName -> Maybe String
typeText state name =
    findPage state name.home
        |> Maybe.andThen
            (\page ->
                case page.resolved of
                    Nothing ->
                        Nothing

                    Just resolved ->
                        Dict.get name.name resolved.types
                            |> Maybe.map
                                (\info ->
                                    let
                                        parameters =
                                            List.map (\item -> Checked.Variable item.id) info.parameters

                                        write rest =
                                            let
                                                all =
                                                    TypeText.monoAll info.parameters (parameters ++ rest)

                                                count =
                                                    List.length parameters
                                            in
                                            ( String.join " " (name.name :: List.take count all)
                                            , List.drop count all
                                            )
                                    in
                                    case info.shape of
                                        Alias body ->
                                            let
                                                ( head, rest ) =
                                                    write [ body ]
                                            in
                                            "type alias "
                                                ++ head
                                                ++ " = "
                                                ++ (List.head rest |> Maybe.withDefault "")

                                        Union cases ->
                                            let
                                                ( head, _ ) =
                                                    write []
                                            in
                                            "type "
                                                ++ head
                                                ++ " = "
                                                ++ String.join " | " (List.map (\item -> item.name.name) cases)

                                        Opaque ->
                                            "type " ++ Tuple.first (write [])

                                        Intrinsic ->
                                            "type " ++ Tuple.first (write [])
                                )
            )
