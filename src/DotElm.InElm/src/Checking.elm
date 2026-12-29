module Checking exposing (Result, check)

{-| Checks one module against what the modules it imports offer.
-}

import Checked exposing (..)
import Context exposing (Context)
import Coverage
import Dict exposing (Dict)
import Infer exposing (Typed)
import Interfaces
import Needs
import Reports exposing (Diagnostic, Related, Reports)
import Resolve exposing (ResolvedModule)
import ResolveTypes
import Set
import Unwritten


{-| `dependency` is what importers get to see. `typed` is there whatever errors the module has.
`unwritten` has the lines that are missing, which stop nothing that imports it.
-}
type alias Result =
    { resolved : ResolvedModule
    , typed : Typed
    , dependency : Dependency
    , errors : List Diagnostic
    , unwritten : List Diagnostic
    }


check : Context -> ResolvedModule -> Result
check context resolved =
    let
        typed =
            Infer.infer context resolved

        errors =
            resolved.errors ++ typed.errors ++ Coverage.check context resolved typed |> Reports.arrange

        unknown =
            unknowns resolved typed

        blocked found =
            Blocked context.home
                (if List.isEmpty context.damage then
                    Just resolved.surface

                 else
                    Nothing
                )
                (List.map .id found ++ unknown |> distinct)

        done dependency found =
            { resolved = resolved, typed = typed, dependency = dependency, errors = found, unwritten = [] }
    in
    if List.isEmpty errors && List.isEmpty unknown then
        let
            needed =
                Needs.ofModule context resolved

            contract =
                Interfaces.create context resolved typed needed
        in
        case leaks context resolved contract ++ Needs.wrong context resolved needed of
            [] ->
                let
                    right =
                        done (Ready contract) []
                in
                if context.asksLines then
                    { right | unwritten = Unwritten.lines context resolved typed needed }

                else
                    right

            leaked ->
                done (blocked leaked) leaked

    else
        done (blocked errors) errors


{-| A module can be without errors of its own and still depend on one that has some.
-}
unknowns : ResolvedModule -> Typed -> List String
unknowns resolved typed =
    let
        inType info =
            case info.shape of
                Alias body ->
                    ResolveTypes.poisonOf body

                Union cases ->
                    cases |> List.concatMap .arguments |> List.concatMap ResolveTypes.poisonOf

                _ ->
                    []
    in
    Set.toList typed.unknowns
        ++ (Dict.values resolved.types |> List.concatMap inType)
        ++ (Dict.values resolved.statics |> List.concatMap (.scheme >> .body >> ResolveTypes.poisonOf))


{-| What a module exposes may not show a type of a module that is hidden: whoever uses it could not name that type.
-}
leaks : Context -> ResolvedModule -> Interface -> List Diagnostic
leaks context resolved contract =
    let
        one key name kinds reports =
            kinds
                |> List.foldl Interfaces.mentioned Set.empty
                |> Set.foldl (leak key name) reports

        leak key name ( home, shown ) reports =
            if Set.member home context.hidden then
                reports
                    |> Reports.report "R021"
                        (placeOf key)
                        "only types of the library's own"
                        (name ++ ", which shows " ++ String.join "." (Tuple.second home ++ [ shown ]))
                        []
                    |> Tuple.second

            else
                reports

        placeOf key =
            resolved.origins
                |> List.filter (\( other, _ ) -> other == key)
                |> List.head
                |> Maybe.map (Tuple.second >> .range)
                |> Maybe.withDefault Reports.nowhere

        value name info reports =
            case info.kind of
                -- Its type says it.
                Constructor _ _ ->
                    reports

                RecordConstructor _ ->
                    reports

                _ ->
                    reports |> one (ValueKey info.name) name [ info.scheme.body ]

        type_ name info =
            one (TypeKey info.name) name (Interfaces.shown info)
    in
    if Set.isEmpty context.hidden then
        []

    else
        Reports.empty context.path
            |> (\reports -> Dict.foldl value reports contract.values)
            |> (\reports -> Dict.foldl type_ reports contract.types)
            |> Reports.arranged
