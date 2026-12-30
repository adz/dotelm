module GapRules exposing (Page, told)

{-| Tells for each gap in a module what the rules ask of the value that belongs there: what the function promises of its
result, what a function requires of its argument, and what a type's invariants say.
-}

import Checked exposing (GlobalName, ModuleId, Rule(..), ValueKind(..))
import Reports exposing (Diagnostic, Related)
import Resolve exposing (ResolvedModule)
import Resolved
    exposing
        ( Binding(..)
        , Condition(..)
        , Expr(..)
        , Form(..)
        , Group(..)
        , Pattern(..)
        , PatternForm(..)
        , Reference(..)
        )
import Syntax exposing (ConditionKind(..), Declaration(..), Located(..), Range(..))


{-| A module as it was written and read.
-}
type alias Page =
    { path : String, text : String, declarations : List (Located Declaration), resolved : ResolvedModule }


{-| `pageOf` finds an imported module of the project.
-}
type alias World =
    { here : Page, pageOf : ModuleId -> Maybe Page }


told : (ModuleId -> Maybe Page) -> Page -> List Diagnostic -> List Diagnostic
told pageOf page errors =
    if List.any (\{ code } -> code == "T006") errors then
        let
            world =
                { here = page, pageOf = pageOf }

            gaps =
                bindings page |> List.concatMap (inBinding world)

            withRules error =
                if error.code == "T006" then
                    { error | related = error.related ++ rulesAt error.range }

                else
                    error

            rulesAt place =
                gaps |> List.filter (\( range, _ ) -> range == place) |> List.concatMap Tuple.second
        in
        List.map withRules errors

    else
        errors


bindings : Page -> List (Binding ())
bindings page =
    page.resolved.groups |> List.concatMap (\(Group group) -> group.bindings)


inBinding : World -> Binding () -> List ( Range, List Related )
inBinding world (Binding binding) =
    let
        promised =
            binding.conditions
                |> List.filter (\(Condition { kind }) -> kind == Ensures)
                |> List.map (condition world.here "ensures ")
    in
    binding.body |> inside world (promised ++ List.concatMap (invariants world) binding.rules.gives)


{-| The gaps in an expression whose own value has to keep `asked`.
-}
inside : World -> List Related -> Expr () -> List ( Range, List Related )
inside world asked (Expr _ range _ form) =
    let
        free =
            List.concatMap (inside world [])

        call function given =
            inside world [] function
                ++ (given
                        |> List.indexedMap (\index -> inside world (argument world function index))
                        |> List.concat
                   )
    in
    case form of
        Value (Gap _) ->
            [ ( range, asked ) ]

        If test yes no ->
            inside world [] test ++ inside world asked yes ++ inside world asked no

        Case subject branches ->
            inside world [] subject ++ List.concatMap (Tuple.second >> inside world asked) branches

        Let groups body ->
            (groups |> List.concatMap (\(Group group) -> group.bindings) |> List.concatMap (inBinding world))
                ++ inside world asked body

        Apply function given ->
            call function given

        Infix operator left right ->
            case operator.name.name of
                "|>" ->
                    lastArgument world right left ++ inside world [] right

                "<|" ->
                    inside world [] left ++ lastArgument world left right

                _ ->
                    free [ left, right ]

        TextWith _ parts ->
            free parts

        Tuple parts ->
            free parts

        ListOf items ->
            free items

        Record fields ->
            fields |> List.map Tuple.second |> free

        Update _ fields ->
            fields |> List.map Tuple.second |> free

        Access record _ ->
            free [ record ]

        Negate number ->
            free [ number ]

        Lambda _ body ->
            free [ body ]

        Then _ first rest ->
            free [ first, rest ]

        _ ->
            []


{-| What a pipe hands over comes after the arguments that are there already.
-}
lastArgument : World -> Expr () -> Expr () -> List ( Range, List Related )
lastArgument world ((Expr _ _ _ form) as function) given =
    case form of
        Apply first earlier ->
            given |> inside world (argument world first (List.length earlier))

        _ ->
            given |> inside world (argument world function 0)


{-| What the rules ask of the argument of this function that has so many before it.
-}
argument : World -> Expr () -> Int -> List Related
argument world (Expr _ _ _ form) index =
    case form of
        Value (Local id) ->
            bindings world.here
                |> List.filter (bindsOnly (\binder -> binder.id == id))
                |> List.concatMap (required world world.here index)

        Value (Global info) ->
            case ( info.kind, world.pageOf info.name.home ) of
                ( Constructor owner _, _ ) ->
                    invariantsOf world owner

                ( _, Just page ) ->
                    bindings page
                        |> List.filter (bindsOnly (\binder -> binder.name == info.name.name))
                        |> List.concatMap (required world page index)

                _ ->
                    []

        _ ->
            []


bindsOnly : (Resolved.Binder -> Bool) -> Binding () -> Bool
bindsOnly isMeant (Binding { head }) =
    case head of
        Resolved.Function binder _ ->
            isMeant binder

        _ ->
            False


required : World -> Page -> Int -> Binding () -> List Related
required world page index (Binding { head, conditions, rules }) =
    case head of
        Resolved.Function binder parameters ->
            let
                names =
                    parameters |> List.drop index |> List.take 1 |> List.concatMap boundIn

                isAsked (Condition { kind, body }) =
                    kind == Requires && mentions names body
            in
            (conditions |> List.filter isAsked |> List.map (condition page (binder.name ++ " requires ")))
                ++ (rules.takes |> List.drop index |> List.take 1 |> List.concat |> List.concatMap (invariants world))

        _ ->
            []


condition : Page -> String -> Condition () -> Related
condition page start (Condition { body }) =
    let
        (Expr _ range _ _) =
            body
    in
    { path = page.path, range = range, message = start ++ textAt range page, origin = Nothing }


invariants : World -> Rule -> List Related
invariants world rule =
    case rule of
        Holds name _ ->
            invariantsOf world name

        InField _ inner ->
            invariants world inner

        InItem _ inner ->
            invariants world inner

        InArgument _ inner ->
            invariants world inner

        InInput inner ->
            invariants world inner

        InOutput inner ->
            invariants world inner

        _ ->
            []


{-| Those of the type with this name.
-}
invariantsOf : World -> GlobalName -> List Related
invariantsOf world { home, name } =
    let
        own page (At _ declaration) =
            case declaration of
                InvariantDeclaration (At _ owner) (At range _) (At finish _) ->
                    if owner == name then
                        Just
                            { path = page.path
                            , range = range
                            , message = name ++ " has the invariant " ++ textBetween range finish page
                            , origin = Nothing
                            }

                    else
                        Nothing

                _ ->
                    Nothing

        found page =
            page.declarations |> List.filterMap (own page)
    in
    if home == world.here.resolved.surface.home then
        found world.here

    else
        world.pageOf home |> Maybe.map found |> Maybe.withDefault []


textAt : Range -> Page -> String
textAt range =
    textBetween range range


textBetween : Range -> Range -> Page -> String
textBetween (Range start _ _ _ _ _) (Range _ _ _ end _ _) page =
    page.text |> String.slice start end |> String.words |> String.join " "


{-| The numbers of the names that a pattern gives.
-}
boundIn : Pattern () -> List Int
boundIn (Pattern _ _ _ form) =
    case form of
        BindPattern binder ->
            [ binder.id ]

        ConstructorPattern _ parts ->
            List.concatMap boundIn parts

        TuplePattern parts ->
            List.concatMap boundIn parts

        ConsPattern first rest ->
            boundIn first ++ boundIn rest

        RecordPattern fields ->
            fields |> List.map (Tuple.second >> .id)

        AliasPattern inner binder ->
            binder.id :: boundIn inner

        _ ->
            []


mentions : List Int -> Expr () -> Bool
mentions names (Expr _ _ _ form) =
    let
        any =
            List.any (mentions names)

        isNamed reference =
            case reference of
                Local id ->
                    List.member id names

                _ ->
                    False
    in
    case form of
        Value reference ->
            isNamed reference

        TextWith _ parts ->
            any parts

        Tuple parts ->
            any parts

        ListOf items ->
            any items

        Record fields ->
            fields |> List.map Tuple.second |> any

        Update reference fields ->
            isNamed reference || (fields |> List.map Tuple.second |> any)

        Access record _ ->
            mentions names record

        Apply function given ->
            any (function :: given)

        Infix _ left right ->
            any [ left, right ]

        Negate number ->
            mentions names number

        If test yes no ->
            any [ test, yes, no ]

        Lambda _ body ->
            mentions names body

        Let groups body ->
            any (body :: List.concatMap bodies groups)

        Case subject branches ->
            any (subject :: List.map Tuple.second branches)

        Then _ first rest ->
            any [ first, rest ]

        _ ->
            False


bodies : Group () -> List (Expr ())
bodies (Group group) =
    group.bindings |> List.map (\(Binding { body }) -> body)
