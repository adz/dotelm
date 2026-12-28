module Needs exposing (ofModule, wrong)

{-| Which effects each definition can have, by name. An effect is a function that is not written in Elm and gives a
`Task`, and it has the name of its module: `FileSystem`, or `Connection` for what is in `Connection.Raw`.

A definition needs what it mentions, and what those need in turn. It does not matter how the call comes about: a task
that is passed on, or kept in a record, was mentioned by whoever made it. So no type says anything of this.

-}

import Checked exposing (Dependency(..), Type(..), ValueInfo, ValueKind(..))
import Context exposing (Context)
import Dict exposing (Dict)
import Imports exposing (moduleKey)
import Reports exposing (Diagnostic)
import Resolve exposing (ResolvedModule)
import Resolved exposing (Binding(..), Expr(..), Form(..), Group(..), Reference)
import Syntax exposing (Located(..), Name, Range)


{-| The effects, each with the name in this definition by which it is reached.
-}
type alias Needed =
    Dict String String


{-| `own` has the definitions of this module that were looked through, by the number of their binding.
-}
type alias Known =
    { context : Context, own : Dict Int ( String, Needed ) }


{-| What every definition of a module needs. Groups come after those that they use, and the definitions of one group use
each other, so they need the same. Most modules import nothing that has effects, and there is nothing to look for there.
-}
ofModule : Context -> ResolvedModule -> Dict String Needed
ofModule context resolved =
    let
        foreign =
            if resolved.isForeign then
                resolved.statics
                    |> Dict.filter (\_ info -> isEffect info)
                    |> Dict.map (\name _ -> effectOf context name)

            else
                Dict.empty

        hasEffects dependency =
            case dependency of
                Ready { needs } ->
                    not (Dict.isEmpty needs)

                Blocked _ _ _ ->
                    False

        groups =
            if context.allowKernel || List.any hasEffects (Dict.values context.dependencies) then
                resolved.groups

            else
                []
    in
    groups
        |> List.foldl group { context = context, own = Dict.empty }
        |> .own
        |> Dict.values
        |> Dict.fromList
        |> Dict.union foreign
        |> Dict.filter (\_ needed -> not (Dict.isEmpty needed))


effectOf : Context -> String -> Needed
effectOf context name =
    context.home.name |> List.head |> Maybe.map (\home -> Dict.singleton home name) |> Maybe.withDefault Dict.empty


group : Group () -> Known -> Known
group (Group { recursive, bindings }) known =
    let
        named =
            bindings
                |> List.filterMap
                    (\(Binding { head, body }) ->
                        case head of
                            Resolved.Function binder _ ->
                                Just ( binder.id, ( binder.name, expression known body Dict.empty ) )

                            Resolved.Destructure _ ->
                                Nothing
                    )

        together =
            named |> List.foldl (\( _, ( _, needed ) ) all -> Dict.union all needed) Dict.empty

        shared ( id, ( name, needed ) ) =
            if recursive then
                ( id, ( name, Dict.union needed together ) )

            else
                ( id, ( name, needed ) )
    in
    { known | own = named |> List.map shared |> List.foldl (\( id, found ) own -> Dict.insert id found own) known.own }


expression : Known -> Expr () -> Needed -> Needed
expression known (Expr _ _ _ form) found =
    let
        each items =
            items |> List.foldl (expression known) found
    in
    case form of
        Value to ->
            reference known to found

        TextWith _ parts ->
            each parts

        Resolved.Tuple parts ->
            each parts

        ListOf items ->
            each items

        Resolved.Record fields ->
            each (fields |> List.map Tuple.second)

        Update _ fields ->
            each (fields |> List.map Tuple.second)

        Access record _ ->
            each [ record ]

        Apply function arguments ->
            each (function :: arguments)

        Infix operator left right ->
            each [ left, right ] |> reference known operator.function

        Negate inner ->
            each [ inner ]

        If condition yes no ->
            each [ condition, yes, no ]

        Lambda _ body ->
            each [ body ]

        Let groups body ->
            each (body :: List.concatMap bodies groups)

        Case value branches ->
            each (value :: List.map Tuple.second branches)

        Then _ step rest ->
            each [ step, rest ]

        Literal _ ->
            found

        Resolved.Unit ->
            found

        Accessor _ ->
            found


bodies : Group () -> List (Expr ())
bodies (Group { bindings }) =
    bindings |> List.map (\(Binding { body }) -> body)


reference : Known -> Reference -> Needed -> Needed
reference known to found =
    let
        through name needed =
            needed |> Dict.map (\_ _ -> name) |> Dict.union found
    in
    case to of
        Resolved.Local id ->
            case Dict.get id known.own of
                Just ( name, needed ) ->
                    needed |> through name

                Nothing ->
                    found

        Resolved.Global info ->
            case Dict.get (moduleKey info.name.home) known.context.dependencies of
                Just (Ready { home, needs }) ->
                    case Dict.get info.name.name needs of
                        Just names ->
                            names
                                |> List.map (\name -> ( name, name ))
                                |> Dict.fromList
                                |> through (String.join "." home.name ++ "." ++ info.name.name)

                        Nothing ->
                            found

                _ ->
                    if isKernelEffect known.context info then
                        effectOf known.context info.name.name |> through info.name.name

                    else
                        found

        Resolved.Broken _ ->
            found

        Resolved.Gap _ ->
            found


{-| The kernel gives `Task` and `Platform` their way to put tasks together, which does nothing by itself.
-}
isKernelEffect : Context -> ValueInfo -> Bool
isKernelEffect context info =
    not (List.member (List.head context.home.name) [ Just "Task", Just "Platform" ]) && isEffect info


isEffect : ValueInfo -> Bool
isEffect info =
    case info.kind of
        External _ ->
            givesTask info.scheme.body

        _ ->
            False


givesTask : Type -> Bool
givesTask kind =
    case kind of
        Checked.Function _ result ->
            givesTask result

        Named { home, name } _ ->
            home.name == [ "Platform" ] && name == "Task"

        _ ->
            False


{-| Where a definition lists something else than what it needs.
-}
wrong : Context -> ResolvedModule -> Dict String Needed -> List Diagnostic
wrong context resolved needed =
    let
        listed name ( range, names ) reports =
            let
                found =
                    needed |> Dict.get name |> Maybe.withDefault Dict.empty

                written =
                    names |> List.map (\(At _ text) -> text)

                missing =
                    found |> Dict.filter (\effect _ -> not (List.member effect written)) |> Dict.toList
            in
            names
                |> List.foldl (extra name found) reports
                |> (\now -> missing |> List.foldl (absent name range) now)
    in
    (resolved.needs |> Dict.foldl listed (Reports.empty context.path)).errors |> List.reverse


absent : String -> Range -> ( String, String ) -> Reports.Reports -> Reports.Reports
absent name range ( effect, through ) reports =
    reports
        |> Reports.report "E001" range ("needs with " ++ effect) (String.concat [ name, " uses ", through ]) []
        |> Tuple.second
        |> Reports.advise ("Add " ++ effect ++ " to this line, or do without " ++ through ++ ".")


extra : String -> Needed -> Name -> Reports.Reports -> Reports.Reports
extra name found (At range effect) reports =
    if Dict.member effect found then
        reports

    else
        reports
            |> Reports.report "E002" range "an effect that the definition can have" effect []
            |> Tuple.second
            |> Reports.advise
                (case Dict.keys found of
                    [] ->
                        name ++ " has no effects. Remove this line."

                    names ->
                        name ++ " needs " ++ String.join ", " names ++ ". Remove " ++ effect ++ "."
                )
