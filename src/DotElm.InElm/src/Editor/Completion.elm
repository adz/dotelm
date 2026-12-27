module Editor.Completion exposing (..)

{-| What can be written at a place.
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



-- COMPLETION


type alias Examined =
    { resolved : ResolvedModule
    , typed : Typed
    , context : Context
    }


candidateOf : Page -> Maybe CompletedCandidate
candidateOf page =
    case ( page.resolved, page.typed, page.context ) of
        ( Just resolved, Just typed, Just context ) ->
            Just { resolved = resolved, typed = typed, context = context }

        _ ->
            Nothing


type alias CompletedCandidate =
    { resolved : ResolvedModule, typed : Typed, context : Context }


valueItem : ValueInfo -> Item
valueItem info =
    let
        kind =
            if isUpperName info.name.name then
                ConstructorKind

            else if isFunctionType info.scheme.body then
                FunctionKind

            else
                ValueKind
    in
    { name = info.name.name, kind = kind, detail = schemeText info.scheme }


isFunctionType : Type -> Bool
isFunctionType kind =
    case kind of
        Checked.Function _ _ ->
            True

        Checked.Variable _ ->
            False

        Checked.Named _ _ ->
            False

        Checked.Unit ->
            False

        Checked.Tuple _ ->
            False

        Checked.Record _ _ ->
            False

        Checked.Poison _ ->
            False


typeItem : String -> Item
typeItem name =
    { name = name, kind = TypeKind, detail = "" }


allItems : Interface -> List Item
allItems contract =
    (contract.values |> Dict.values |> List.map valueItem)
        ++ (contract.types |> Dict.keys |> List.map typeItem)


contractOf : State -> ModuleId -> Maybe Interface
contractOf state home =
    findPage state home
        |> Maybe.andThen
            (\page ->
                case page.dependency of
                    Ready contract ->
                        Just contract

                    Blocked _ _ _ ->
                        Nothing
            )


importsFound :
    State
    -> State
    -> Page
    -> CompletedCandidate
    -> List ( String, Maybe (Located Exposing), Interface )
importsFound originalState afterState originalPage candidate =
    let
        written =
            originalPage.tree.imports
                |> List.map (\(At _ item) -> item)

        lookup item =
            case item of
                Import (At _ parts) alias exposes ->
                    candidate.context.visible
                        |> Dict.get parts
                        |> Maybe.andThen (contractOf afterState)
                        |> Maybe.map
                            (\contract ->
                                ( case alias of
                                    Just (At _ aliasName) ->
                                        aliasName

                                    Nothing ->
                                        dotted parts
                                , exposes
                                , contract
                                )
                            )
    in
    (candidate.context.defaults ++ written)
        |> List.filterMap lookup


distinctItems : List Item -> List Item
distinctItems items =
    distinctBy .name items


exposedItems : Interface -> Located Exposed -> List Item
exposedItems contract (At _ exposed) =
    case exposed of
        ExposedValue (At _ name) ->
            case Dict.get name contract.values of
                Just info ->
                    [ valueItem info ]

                Nothing ->
                    []

        ExposedOperator _ ->
            []

        ExposedType (At _ name) constructors ->
            typeItem name
                :: (case Dict.get name contract.types of
                        Just info ->
                            case info.shape of
                                Union cases ->
                                    if constructors then
                                        cases
                                            |> List.filterMap
                                                (\constructor ->
                                                    Dict.get constructor.name.name contract.values
                                                        |> Maybe.map valueItem
                                                )

                                    else
                                        []

                                Alias _ ->
                                    case Dict.get name contract.values of
                                        Just valueInfo ->
                                            [ valueItem valueInfo ]

                                        Nothing ->
                                            []

                                Opaque ->
                                    []

                                Intrinsic ->
                                    []

                        Nothing ->
                            []
                   )


complete : State -> Page -> Int -> List Item
complete state page offset =
    let
        text =
            page.text

        start =
            wordStart text offset

        stop =
            wordStop text offset

        beforeLine =
            min start (lineStartAt text (max 0 (start - 1)))

        line =
            String.slice beforeLine start text

        examinedText =
            String.slice 0 start text ++ "completion" ++ String.dropLeft stop text

        afterState =
            withText page.path examinedText state

        examined =
            findPageByPath afterState page.path
                |> Maybe.andThen candidateOf
    in
    completeAt state afterState page examined line text start


completeAt : State -> State -> Page -> Maybe CompletedCandidate -> String -> String -> Int -> List Item
completeAt state afterState page examined line text start =
    case parseImportExposing line of
        Just modulePath ->
            completeForExposing afterState examined modulePath

        Nothing ->
            if importKeywordLine line then
                completeImportLine examined line

            else
                case examined of
                    Nothing ->
                        []

                    Just candidate ->
                        if start > 0 && charAt text (start - 1) == Just '.' then
                            completeDot state afterState page candidate line start

                        else
                            completeGeneral state afterState page candidate start


completeForExposing : State -> Maybe CompletedCandidate -> String -> List Item
completeForExposing afterState examined modulePath =
    let
        parts =
            String.split "." modulePath
    in
    case examined of
        Nothing ->
            []

        Just candidate ->
            candidate.context.visible
                |> Dict.get parts
                |> Maybe.andThen (contractOf afterState)
                |> Maybe.map allItems
                |> Maybe.withDefault []


modulesOf : Maybe CompletedCandidate -> List Item
modulesOf examined =
    case examined of
        Just candidate ->
            candidate.context.visible
                |> Dict.keys
                |> List.map (\parts -> { name = dotted parts, kind = ModuleKind, detail = "" })

        Nothing ->
            []


completeImportLine : Maybe CompletedCandidate -> String -> List Item
completeImportLine examined line =
    let
        before =
            afterLastSpace line
    in
    modulesOf examined
        |> List.filter (\item -> String.startsWith before item.name)
        |> List.map (\item -> { item | name = String.dropLeft (String.length before) item.name })


completeDot : State -> State -> Page -> CompletedCandidate -> String -> Int -> List Item
completeDot state afterState page candidate line start =
    case qualifiedBeforeDot line of
        Just qualifier ->
            let
                before =
                    qualifier ++ "."

                found =
                    importsFound state afterState page candidate
                        |> List.concatMap (qualifierImportItems before)
            in
            distinctItems found

        Nothing ->
            recordFieldItems candidate.typed start


qualifierImportItems : String -> ( String, Maybe (Located Exposing), Interface ) -> List Item
qualifierImportItems before ( name, _, contract ) =
    if name ++ "." == before then
        allItems contract

    else if String.startsWith before name then
        [ { name = String.dropLeft (String.length before) name
          , kind = ModuleKind
          , detail = ""
          }
        ]

    else
        []


recordFieldItems : Typed -> Int -> List Item
recordFieldItems typed start =
    around start typed.groups
        |> Tuple.first
        |> Maybe.map
            (\code ->
                case code of
                    Resolved.Expr _ _ _ (Resolved.Access target _) ->
                        case exprType target of
                            Checked.Record fields _ ->
                                zipFieldItems typed (Dict.toList fields)

                            _ ->
                                []

                    _ ->
                        []
            )
        |> Maybe.withDefault []


zipFieldItems : Typed -> List ( String, Type ) -> List Item
zipFieldItems typed fieldList =
    let
        kinds =
            writtenAll typed (List.map Tuple.second fieldList)

        pairItems items values =
            case ( items, values ) of
                ( ( name, _ ) :: moreItems, kind :: moreValues ) ->
                    { name = name, kind = FieldKind, detail = kind }
                        :: pairItems moreItems moreValues

                ( _, _ ) ->
                    []
    in
    pairItems fieldList kinds


completeGeneral : State -> State -> Page -> CompletedCandidate -> Int -> List Item
completeGeneral state afterState page candidate start =
    localCompletionItems candidate start
        ++ (candidate.resolved.statics |> Dict.values |> List.map valueItem)
        ++ (candidate.resolved.types
                |> Dict.values
                |> List.map (\info -> typeItem info.name.name)
           )
        ++ importCompletionItems state afterState page candidate
        |> distinctItems


localCompletionItems : CompletedCandidate -> Int -> List Item
localCompletionItems candidate start =
    around start candidate.typed.groups
        |> Tuple.second
        |> List.filter (\( binder, _ ) -> binder.name /= "completion")
        |> List.map
            (\( binder, kind ) ->
                { name = binder.name
                , kind =
                    if isFunctionType kind then
                        FunctionKind

                    else
                        ValueKind
                , detail =
                    case Dict.get binder.id (schemesOf candidate.typed) of
                        Just scheme ->
                            writtenScheme candidate.typed scheme

                        Nothing ->
                            writtenType candidate.typed kind
                }
            )


importCompletionItems : State -> State -> Page -> CompletedCandidate -> List Item
importCompletionItems state afterState page candidate =
    importsFound state afterState page candidate
        |> List.concatMap
            (\( name, exposes, contract ) ->
                { name = name, kind = ModuleKind, detail = "" }
                    :: (case exposes of
                            Nothing ->
                                []

                            Just (At _ exposed) ->
                                case exposed of
                                    ExposeAll ->
                                        allItems contract

                                    Explicit entries ->
                                        entries |> List.concatMap (exposedItems contract)
                       )
            )
