module Unwritten exposing (lines)

{-| The lines that a reader would want and that the program doesn't need: the signature of each definition at the top
level, and the effects of each that other modules can reach. A program without them means the same.
-}

import Checked exposing (..)
import Context exposing (Context)
import Dict exposing (Dict)
import Infer exposing (Typed)
import Reports exposing (Diagnostic, Reports)
import Resolve exposing (ResolvedModule)
import Resolved exposing (Binding(..), Group(..), Head(..))
import Scope
import Set exposing (Set)
import Syntax exposing (Range)
import TypeText


type alias Names =
    { context : Context
    , resolved : ResolvedModule
    , aliases : List ( Dict String Type, GlobalName )
    , others : List ( GlobalName, GlobalName )
    }


{-| `needed` has the effects of each definition, and for each the name through which it is reached.
-}
lines : Context -> ResolvedModule -> Typed -> Dict String (Dict String String) -> List Diagnostic
lines context resolved typed needed =
    let
        schemes =
            Dict.fromList typed.schemes

        names =
            { context = context, resolved = resolved, aliases = aliasesOf resolved, others = othersOf resolved }

        inGroup (Group { bindings }) reports =
            bindings |> List.foldl one reports

        one (Binding { range, head, annotation }) reports =
            case head of
                Resolved.Function binder _ ->
                    reports
                        |> (case ( annotation, Dict.get binder.id schemes ) of
                                ( Nothing, Just scheme ) ->
                                    unsigned names binder.name binder.range scheme

                                _ ->
                                    identity
                           )
                        |> unlisted resolved binder.name binder.range (Dict.get binder.name needed)

                Destructure _ ->
                    reports
    in
    if resolved.isForeign then
        []

    else
        resolved.groups |> List.foldl inGroup (Reports.empty context.path) |> .errors |> List.reverse


unsigned : Names -> String -> Range -> Scheme -> Reports -> Reports
unsigned names name range scheme reports =
    reports
        |> Reports.report "L001" range "a signature" (name ++ " without a signature") []
        |> Tuple.second
        |> Reports.advise ("Add this line above it: " ++ name ++ " : " ++ typeText names scheme)


unlisted : ResolvedModule -> String -> Range -> Maybe (Dict String String) -> Reports -> Reports
unlisted resolved name range needed reports =
    case ( Dict.member name resolved.needs, needed |> Maybe.withDefault Dict.empty |> Dict.toList ) of
        ( False, (( _, through ) :: _) as effects ) ->
            if name == "main" || Set.member name resolved.exports.values then
                reports
                    |> Reports.report "L002" range "its effects" (name ++ " uses " ++ through) []
                    |> Tuple.second
                    |> Reports.advise
                        ("Add this line below its =: needs " ++ String.join ", " (List.map Tuple.first effects))

            else
                reports

        _ ->
            reports



-- TYPES AS THIS MODULE WRITES THEM


typeText : Names -> Scheme -> String
typeText names scheme =
    TypeText.mono scheme.variables (renamed names scheme.body)


{-| A type with each name in it as this module can write it, and a record by the name of its alias when one has just
these fields.
-}
renamed : Names -> Type -> Type
renamed names kind =
    case kind of
        Named name arguments ->
            Named (asWritten names name) (List.map (renamed names) arguments)

        Checked.Function argument result ->
            Checked.Function (renamed names argument) (renamed names result)

        Tuple items ->
            Tuple (List.map (renamed names) items)

        Record fields tail ->
            case names.aliases |> List.filter (\( known, _ ) -> tail == Nothing && known == fields) of
                [ ( _, name ) ] ->
                    Named (asWritten names name) []

                _ ->
                    Record (Dict.map (\_ -> renamed names) fields) tail

        _ ->
            kind


{-| The aliases of records that the module can name. An alias with parameters is left out. So is one with a rule: the
fields may fit by chance, and the name would say that the rule holds.
-}
aliasesOf : ResolvedModule -> List ( Dict String Type, GlobalName )
aliasesOf resolved =
    let
        recordOf info =
            case ( info.shape, info.parameters, info.rules ) of
                ( Alias (Record fields Nothing), [], [] ) ->
                    Just ( fields, info.name )

                _ ->
                    Nothing
    in
    Dict.values resolved.types ++ Scope.known resolved.imported.types |> List.filterMap recordOf |> unique


{-| The types that another module gives on under the same name, as `Task` does with `Platform.Task`: first the type and
then what it is called there.
-}
othersOf : ResolvedModule -> List ( GlobalName, GlobalName )
othersOf resolved =
    let
        otherOf info =
            case info.shape of
                Alias (Named name arguments) ->
                    if name.name == info.name.name && arguments == (info.parameters |> List.map (.id >> Variable)) then
                        Just ( name, info.name )

                    else
                        Nothing

                _ ->
                    Nothing
    in
    Scope.known resolved.imported.types |> List.filterMap otherOf


unique : List ( Dict String Type, GlobalName ) -> List ( Dict String Type, GlobalName )
unique aliases =
    aliases
        |> List.foldl
            (\( fields, name ) found ->
                if List.any (Tuple.second >> (==) name) found then
                    found

                else
                    ( fields, name ) :: found
            )
            []


{-| The type without a module when that is enough, or else as the module that gives it on has it, or else in full.
-}
asWritten : Names -> GlobalName -> GlobalName
asWritten names name =
    let
        byAnother =
            names.others
                |> List.filter (Tuple.first >> (==) name)
                |> List.filterMap (Tuple.second >> nameHere names)
                |> List.head
    in
    case ( nameHere names name, byAnother ) of
        ( Just own, Just other ) ->
            if String.contains "." own.name then
                other

            else
                own

        ( Just own, Nothing ) ->
            own

        ( Nothing, Just other ) ->
            other

        ( Nothing, Nothing ) ->
            name


{-| What the module can write for a type. A name without a home is shown as it is.
-}
nameHere : Names -> GlobalName -> Maybe GlobalName
nameHere { context, resolved } name =
    let
        bare written =
            Just { home = { package = "", name = [] }, name = written }

        means candidates =
            List.map Scope.nameOf candidates == [ name ]

        isImported =
            means (Scope.unqualified name.name resolved.imported.types)

        byQualifier =
            resolved.imported.qualifiers
                |> Dict.keys
                |> List.filter (\qualifier -> means (Scope.qualified qualifier name.name resolved.imported.types))
                |> List.sortBy String.length
    in
    if name.home == context.home || TypeText.primitive name then
        bare name.name

    else if isImported && not (Dict.member name.name resolved.types) then
        bare name.name

    else
        case byQualifier of
            qualifier :: _ ->
                bare (qualifier ++ "." ++ name.name)

            [] ->
                Nothing
