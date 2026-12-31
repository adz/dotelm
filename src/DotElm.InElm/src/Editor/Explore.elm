module Editor.Explore exposing (..)

{-| Answers about names, declarations and modules.
-}

import Catalog exposing (Catalog)
import Checked exposing (..)
import Context exposing (Context)
import Dict exposing (Dict)
import Editor.Core exposing (..)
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


viewMentions : Page -> List Mention
viewMentions page =
    case page.resolved of
        Nothing ->
            []

        Just _ ->
            page.mentions
                |> distinctBy (.range >> rangeStart)
                |> List.sortBy (.range >> rangeStart)


mentionAt : Page -> Int -> Maybe Mention
mentionAt page offset =
    viewMentions page |> mentionAmong offset


mentionAmong : Int -> List Mention -> Maybe Mention
mentionAmong offset mentions =
    mentions
        |> List.filter (\item -> has offset item.range)
        |> List.sortBy
            (\item ->
                if rangeEnd item.range == offset then
                    1

                else
                    0
            )
        |> List.head


symbolOf : State -> ModuleId -> Meaning -> Symbol
symbolOf state home meaning =
    case meaning of
        Local id ->
            LocalSymbol home id

        Home moduleId ->
            HomeSymbol moduleId

        Global key ->
            case key of
                ValueKey name ->
                    case ( originOf state (ValueKey name), originOf state (TypeKey name) ) of
                        ( Just value, Just kind ) ->
                            if value.range == kind.range then
                                GlobalSymbol (TypeKey name)

                            else
                                GlobalSymbol key

                        _ ->
                            GlobalSymbol key

                TypeKey _ ->
                    GlobalSymbol key

                OperatorKey _ ->
                    GlobalSymbol key


at : State -> Page -> Int -> Maybe ( Page, Mention, Symbol )
at state page offset =
    mentionAt page offset
        |> Maybe.map
            (\mention ->
                ( page, mention, symbolOf state page.home mention.meaning )
            )


importersOf : State -> ModuleId -> List ModuleId
importersOf state home =
    state.pages
        |> List.filter (\page -> List.member home page.targets)
        |> List.map .home
        |> List.sortBy (\item -> ( item.package, item.name ))


placesOf : State -> Symbol -> List ModuleId
placesOf state symbol =
    let
        appImporters targetHome =
            importersOf state targetHome
                |> List.filter (\item -> item.package == application && item /= targetHome)

        moduleHome =
            case symbol of
                LocalSymbol location _ ->
                    location

                GlobalSymbol key ->
                    (nameOfKey key).home

                HomeSymbol location ->
                    location
    in
    case symbol of
        LocalSymbol location _ ->
            [ location ]

        GlobalSymbol _ ->
            moduleHome :: appImporters moduleHome

        HomeSymbol _ ->
            moduleHome :: appImporters moduleHome


mentionsOf : State -> Symbol -> List ( Page, List Mention )
mentionsOf state symbol =
    placesOf state symbol
        |> List.filterMap
            (\home ->
                findPage state home
                    |> Maybe.map
                        (\page ->
                            ( page
                            , viewMentions page
                                |> List.filter
                                    (\item -> symbolOf state page.home item.meaning == symbol)
                            )
                        )
            )


declarationOf : State -> Symbol -> Maybe Place
declarationOf state symbol =
    case symbol of
        GlobalSymbol key ->
            originOf state key
                |> Maybe.andThen
                    (\place ->
                        findPage state (nameOfKey key).home
                            |> Maybe.map (\page -> { page = page, range = place.range })
                    )

        LocalSymbol home _ ->
            declarationMention state home symbol

        HomeSymbol home ->
            declarationMention state home symbol


declarationMention : State -> ModuleId -> Symbol -> Maybe Place
declarationMention state home symbol =
    findPage state home
        |> Maybe.andThen
            (\page ->
                viewMentions page
                    |> firstJust
                        (\item ->
                            if item.declares && symbolOf state home item.meaning == symbol then
                                Just { page = page, range = item.range }

                            else
                                Nothing
                        )
            )


documentation : State -> Place -> Maybe String
documentation state place =
    let
        text =
            place.page.text

        line =
            lineStartAt text (max 0 (rangeStart place.range - 1))

        read comment =
            case comment of
                Lexing.Comment kind content offset _ _ stop _ _ ->
                    if
                        kind
                            == Lexing.DocumentationComment
                            && stop
                            <= line
                            && String.trim (String.slice stop line text)
                            == ""
                    then
                        Just
                            (String.slice offset stop text
                                |> String.trim
                                |> String.replace "{-|" ""
                                |> String.replace "-}" ""
                                |> String.trim
                            )

                    else
                        Nothing
    in
    place.page.tree.comments |> firstJust read



-- ANSWERS


definition : State -> Page -> Int -> Maybe Place
definition state page offset =
    at state page offset
        |> Maybe.andThen (\( _, _, symbol ) -> declarationOf state symbol)


references : State -> Page -> Int -> Bool -> List Place
references state page offset withDeclaration =
    case at state page offset of
        Nothing ->
            []

        Just ( _, _, symbol ) ->
            mentionsOf state symbol
                |> List.concatMap
                    (\( other, mentions ) ->
                        mentions
                            |> List.filter (\item -> withDeclaration || not item.declares)
                            |> List.map (\item -> { page = other, range = item.range })
                    )


operatorInfo : State -> Page -> GlobalName -> Maybe OperatorInfo
operatorInfo state page name =
    let
        inContract contract =
            contract.operators
                |> Dict.values
                |> firstJust
                    (\info ->
                        if info.name == name then
                            Just info

                        else
                            Nothing
                    )
    in
    page.context
        |> Maybe.andThen
            (\context ->
                context.dependencies
                    |> Dict.values
                    |> firstJust
                        (\dependency ->
                            case dependency of
                                Ready contract ->
                                    inContract contract

                                Blocked _ _ _ ->
                                    Nothing
                        )
            )


localText : State -> Page -> Int -> Int -> Maybe String
localText state page offset binding =
    page.typed
        |> Maybe.andThen
            (\typed ->
                case Dict.get binding (schemesOf typed) of
                    Just scheme ->
                        Just (writtenScheme typed scheme)

                    Nothing ->
                        around offset typed.groups
                            |> Tuple.second
                            |> firstJust
                                (\( binder, kind ) ->
                                    if binder.id == binding then
                                        Just (writtenType typed kind)

                                    else
                                        Nothing
                                )
            )


hoverText : State -> (GlobalName -> Maybe String) -> Page -> Int -> Mention -> Symbol -> Maybe String
hoverText state schemeFor page offset mention symbol =
    case symbol of
        GlobalSymbol (ValueKey name) ->
            case mention.meaning of
                Global (ValueKey _) ->
                    schemeFor name
                        |> Maybe.map
                            (\kind ->
                                let
                                    conditions =
                                        conditionsOf state name |> String.join "\n"
                                in
                                String.replace "$invariant/" "" name.name
                                    ++ " : "
                                    ++ kind
                                    ++ (if conditions == "" then
                                            ""

                                        else
                                            "\n\n" ++ conditions
                                       )
                            )

                _ ->
                    typeText state name

        GlobalSymbol (OperatorKey name) ->
            operatorInfo state page name
                |> Maybe.map
                    (\info -> "(" ++ name.name ++ ") : " ++ schemeText info.function.scheme)

        GlobalSymbol (TypeKey name) ->
            typeText state name

        HomeSymbol home ->
            Just ("module " ++ dotted home.name)

        LocalSymbol _ binding ->
            localText state page offset binding
                |> Maybe.map
                    (\kind ->
                        String.slice
                            (rangeStart mention.range)
                            (rangeEnd mention.range)
                            page.text
                            ++ " : "
                            ++ kind
                    )


hover : State -> Page -> Int -> Maybe ( String, Maybe String, Range )
hover state page offset =
    hoverAmong state (schemeOf state) (viewMentions page) page offset


{-| The same for several places in a module: its mentions in order, and the types, are found once.
-}
hoverAmong :
    State
    -> (GlobalName -> Maybe String)
    -> List Mention
    -> Page
    -> Int
    -> Maybe ( String, Maybe String, Range )
hoverAmong state schemeFor mentions page offset =
    case mentionAmong offset mentions of
        Just mention ->
            let
                symbol =
                    symbolOf state page.home mention.meaning

                documented =
                    declarationOf state symbol |> Maybe.andThen (documentation state)
            in
            hoverText state schemeFor page offset mention symbol
                |> Maybe.map (\text -> ( text, documented, mention.range ))

        Nothing ->
            page.typed
                |> Maybe.andThen
                    (\typed ->
                        around offset typed.groups
                            |> Tuple.first
                            |> Maybe.map
                                (\code ->
                                    ( writtenType typed (exprType code), Nothing, exprRange code )
                                )
                    )


type alias Outlines =
    ( List Outline, Dict String Int )


outline : State -> Page -> List Outline
outline state page =
    readOutline page.tree.declarations Dict.empty |> Tuple.first


readOutline : List (Located Declaration) -> Dict String Int -> Outlines
readOutline items invariants =
    case items of
        [] ->
            ( [], invariants )

        (At firstRange declaration) :: rest ->
            case ( declaration, rest ) of
                ( Syntax.TypeAnnotation _ _, (At nextRange nextDeclaration) :: later ) ->
                    case ( declaration, definesOf nextDeclaration ) of
                        ( Syntax.TypeAnnotation (At _ annotationName) _, Just found ) ->
                            case found of
                                ( At definedRange defined, arguments ) ->
                                    if defined == annotationName then
                                        let
                                            kind =
                                                if List.isEmpty arguments then
                                                    ValueKind

                                                else
                                                    FunctionKind

                                            ( made, nextInvariants ) =
                                                readOutline later invariants
                                        in
                                        ( makeOutline annotationName
                                            kind
                                            (wholeRange firstRange nextRange)
                                            definedRange
                                            []
                                            :: made
                                        , nextInvariants
                                        )

                                    else
                                        outlineNormal declaration firstRange rest invariants

                        _ ->
                            outlineNormal declaration firstRange rest invariants

                _ ->
                    outlineNormal declaration firstRange rest invariants


outlineNormal : Declaration -> Range -> List (Located Declaration) -> Dict String Int -> Outlines
outlineNormal declaration firstRange rest invariants =
    case declaration of
        Syntax.TypeAnnotation (At nameRange name) _ ->
            addOutline name FunctionKind nameRange firstRange rest invariants

        Syntax.PortDeclaration (At nameRange name) _ ->
            addOutline name FunctionKind nameRange firstRange rest invariants

        Syntax.ForeignValue (At nameRange name) _ ->
            addOutline name FunctionKind nameRange firstRange rest invariants

        Syntax.ValueDeclaration head _ ->
            addOutlineHead head firstRange rest invariants

        Syntax.ConditionedValue head _ _ ->
            addOutlineHead head firstRange rest invariants

        Syntax.TypeAlias (At nameRange name) _ _ ->
            addOutline name TypeKind nameRange firstRange rest invariants

        Syntax.CustomType (At nameRange name) _ cases ->
            let
                insideCases =
                    cases
                        |> List.map
                            (\(At caseRange (Syntax.Constructor (At caseNameRange caseName) _)) ->
                                makeOutline caseName ConstructorKind caseRange caseNameRange []
                            )

                ( made, nextInvariants ) =
                    readOutline rest invariants
            in
            ( makeOutline name TypeKind firstRange nameRange insideCases
                :: made
            , nextInvariants
            )

        Syntax.InvariantDeclaration (At _ target) _ _ ->
            let
                number =
                    (Dict.get target invariants |> Maybe.withDefault 0) + 1

                ( made, after ) =
                    readOutline rest (Dict.insert target number invariants)
            in
            ( makeOutline (target ++ ".invariant" ++ String.fromInt number)
                FunctionKind
                firstRange
                firstRange
                []
                :: made
            , after
            )

        Syntax.InfixDeclaration _ _ _ _ ->
            readOutline rest invariants

        Syntax.Deriving _ _ ->
            readOutline rest invariants


addOutline : String -> Kind -> Range -> Range -> List (Located Declaration) -> Dict String Int -> Outlines
addOutline name kind nameRange firstRange rest invariants =
    let
        ( made, nextInvariants ) =
            readOutline rest invariants
    in
    ( makeOutline name kind firstRange nameRange [] :: made
    , nextInvariants
    )


addOutlineHead : BindingHead -> Range -> List (Located Declaration) -> Dict String Int -> Outlines
addOutlineHead head firstRange rest invariants =
    case head of
        Syntax.Named (At nameRange name) arguments ->
            addOutline name
                (if List.isEmpty arguments then
                    ValueKind

                 else
                    FunctionKind
                )
                nameRange
                firstRange
                rest
                invariants

        Syntax.Destructuring _ ->
            readOutline rest invariants


definesOf : Declaration -> Maybe ( Name, List (Located Syntax.Pattern) )
definesOf declaration =
    case declaration of
        Syntax.ValueDeclaration (Syntax.Named name arguments) _ ->
            Just ( name, arguments )

        Syntax.ValueDeclaration (Syntax.Destructuring _) _ ->
            Nothing

        Syntax.ConditionedValue (Syntax.Named name arguments) _ _ ->
            Just ( name, arguments )

        Syntax.ConditionedValue (Syntax.Destructuring _) _ _ ->
            Nothing

        Syntax.ForeignValue name _ ->
            Just ( name, [] )

        Syntax.TypeAnnotation _ _ ->
            Nothing

        Syntax.TypeAlias _ _ _ ->
            Nothing

        Syntax.CustomType _ _ _ ->
            Nothing

        Syntax.PortDeclaration _ _ ->
            Nothing

        Syntax.InfixDeclaration _ _ _ _ ->
            Nothing

        Syntax.InvariantDeclaration _ _ _ ->
            Nothing

        Syntax.Deriving _ _ ->
            Nothing


makeOutline : String -> Kind -> Range -> Range -> List Outline -> Outline
makeOutline name kind whole range inside =
    Outline
        { name = name
        , kind = kind
        , whole = whole
        , range = range
        , inside = inside
        }


outlineFlatten : Outline -> List Outline
outlineFlatten item =
    case item of
        Outline body ->
            item :: body.inside


outlineName : Outline -> String
outlineName item =
    case item of
        Outline body ->
            body.name


outlineRange : Outline -> Range
outlineRange item =
    case item of
        Outline body ->
            body.range


declared : State -> Page -> List Declared
declared state page =
    let
        mentions =
            viewMentions page

        ownScheme =
            schemesIn page

        schemeFor name =
            if name.home == page.home then
                ownScheme name.name

            else
                schemeOf state name
    in
    outline state page
        |> List.concatMap outlineFlatten
        |> List.map
            (\item ->
                let
                    ( text, doc ) =
                        case hoverAmong state schemeFor mentions page (rangeStart (outlineRange item)) of
                            Just ( foundText, foundDoc, _ ) ->
                                ( foundText, foundDoc )

                            Nothing ->
                                ( "", Nothing )
                in
                { item = item, typeText = text, doc = doc }
            )


search : State -> String -> List ( Page, Outline )
search state text =
    let
        lower =
            String.toLower text
    in
    state.pages
        |> List.filter (\page -> page.home.package == application)
        |> List.sortBy (\page -> ( page.home.package, page.home.name ))
        |> List.concatMap
            (\page ->
                outline state page
                    |> List.concatMap outlineFlatten
                    |> List.filter
                        (\item -> String.contains lower (String.toLower (outlineName item)))
                    |> List.map (\item -> ( page, item ))
            )


imports : State -> Page -> List String
imports state page =
    page.tree.imports
        |> List.map
            (\(At _ (Import (At _ parts) _ _)) -> dotted parts)


uses : State -> Page -> List String
uses state page =
    viewMentions page
        |> List.filterMap
            (\item ->
                case item.meaning of
                    Global key ->
                        let
                            home =
                                (nameOfKey key).home
                        in
                        if home /= page.home then
                            Just (dotted home.name)

                        else
                            Nothing

                    Home home ->
                        if home /= page.home then
                            Just (dotted home.name)

                        else
                            Nothing

                    Local _ ->
                        Nothing
            )
        |> distinctBy identity
        |> List.sort


importers : State -> Page -> List ModuleId
importers state page =
    importersOf state page.home


affected : State -> Page -> List ModuleId
affected state page =
    let
        grow seen next =
            case next of
                [] ->
                    seen

                _ ->
                    let
                        more =
                            next
                                |> List.concatMap (importersOf state)
                                |> distinctBy (\item -> ( item.package, item.name ))
                                |> List.filter (\item -> not (List.member item seen))
                    in
                    grow (seen ++ more) more
    in
    grow [ page.home ] [ page.home ]
        |> List.sortBy (\item -> dotted item.name)


findPageByName : State -> String -> Maybe Page
findPageByName state name =
    let
        distance page =
            if page.home.package == application then
                0

            else
                1
    in
    state.pages
        |> List.filter (\page -> dotted page.home.name == name)
        |> List.sortBy (\page -> ( distance page, page.home.package ))
        |> List.head


lookableDeclared : State -> Page -> Maybe (List Declared)
lookableDeclared state page =
    if page.home.package == application then
        Just (declared state page)

    else
        case page.dependency of
            Ready contract ->
                Just
                    (declared state page
                        |> List.filter
                            (\found ->
                                let
                                    (Outline item) =
                                        found.item
                                in
                                Dict.member item.name contract.values
                                    || Dict.member item.name contract.types
                            )
                    )

            Blocked _ _ _ ->
                Nothing


lookSearch : State -> String -> Bool -> List ( Page, Declared )
lookSearch state query byType =
    let
        lower =
            String.toLower query

        matches found =
            let
                (Outline item) =
                    found.item

                sought =
                    if byType then
                        found.typeText

                    else
                        item.name
            in
            String.contains lower (String.toLower sought)
    in
    state.pages
        |> List.filter (\page -> page.home.package == application)
        |> List.sortBy (\page -> ( page.home.package, page.home.name ))
        |> List.concatMap
            (\page ->
                declared state page
                    |> List.filter matches
                    |> List.map (Tuple.pair page)
            )
