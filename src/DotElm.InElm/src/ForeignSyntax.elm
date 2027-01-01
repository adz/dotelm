module ForeignSyntax exposing
    ( Binding
    , Claim
    , afterClaim
    , bindings
    , claims
    , emptyReason
    , importText
    , isPrivate
    , lineText
    , privateName
    , replace
    , reportProblems
    )

{-| Source spelling shared by formatting and its check that nothing changed.
-}

import Dict exposing (Dict)
import Reports exposing (Reports, advise, report)
import Set
import Syntax exposing (..)


type alias Binding =
    { name : Name, range : Range, annotation : Maybe (Located TypeSyntax), lines : List (Located ForeignLine) }


bindings : List (Located Declaration) -> List Binding
bindings declarations =
    case declarations of
        (At _ (TypeAnnotation annotated kind)) :: (At range (ForeignValue name lines)) :: rest ->
            { name = name
            , range = range
            , annotation =
                if textOf annotated == textOf name then
                    Just kind

                else
                    Nothing
            , lines = lines
            }
                :: bindings rest

        (At range (ForeignValue name lines)) :: rest ->
            { name = name, range = range, annotation = Nothing, lines = lines } :: bindings rest

        _ :: rest ->
            bindings rest

        [] ->
            []


{-| Where a function says `pure`, and the reason behind the word.
-}
type alias Claim =
    { range : Range, reason : Maybe String }


{-| The functions of a foreign module that say `pure`. The word stands in a definition right below the signature, alone
or with a reason.
-}
claims : List (Located Declaration) -> Dict String Claim
claims declarations =
    case declarations of
        (At _ (TypeAnnotation name _)) :: next :: rest ->
            case claimOf name next of
                Just claim ->
                    Dict.insert (textOf name) claim (claims rest)

                Nothing ->
                    claims (next :: rest)

        _ :: rest ->
            claims rest

        [] ->
            Dict.empty


{-| What follows a signature in a foreign module, without the definition that only says `pure`.
-}
afterClaim : Name -> List (Located Declaration) -> List (Located Declaration)
afterClaim name declarations =
    case declarations of
        next :: rest ->
            if claimOf name next == Nothing then
                declarations

            else
                rest

        [] ->
            []


claimOf : Name -> Located Declaration -> Maybe Claim
claimOf name (At _ declaration) =
    case declaration of
        ValueDeclaration (Named defined []) (At range body) ->
            if textOf defined == textOf name then
                reasonIn body |> Maybe.map (Claim range)

            else
                Nothing

        _ ->
            Nothing


reasonIn : Expression -> Maybe (Maybe String)
reasonIn body =
    case body of
        Reference (At _ [ "pure" ]) ->
            Just Nothing

        Application (At _ (Reference (At _ [ "pure" ]))) [ At _ (StringLiteral reason) ] ->
            Just (Just reason)

        _ ->
            Nothing


{-| A reason of nothing but spaces tells a reader nothing.
-}
emptyReason : Range -> Maybe String -> Reports -> Reports
emptyReason range reason =
    if Maybe.map String.trim reason == Just "" then
        tell "R016" range "a reason behind pure" "an empty text"
            >> advise "Say why the function is pure although the check can't tell, or write only pure."

    else
        identity


textOf : Name -> String
textOf (At _ name) =
    name


privatePrefix : String
privatePrefix =
    "$dotnet:"


privateName : String -> String
privateName name =
    privatePrefix ++ name


isPrivate : String -> Bool
isPrivate =
    String.startsWith privatePrefix


{-| An ordinary definition keeps its public Elm name, and refers to a private, unspellable external.
-}
replace : List (Located Declaration) -> List (Located Declaration)
replace declarations =
    case declarations of
        ((At _ (TypeAnnotation annotated _)) as annotation) :: (At range (ForeignValue name lines)) :: rest ->
            let
                place =
                    lines |> List.head |> Maybe.map (\(At lineRange _) -> lineRange) |> Maybe.withDefault range

                body =
                    At place (Reference (At place [ privateName (textOf name) ]))

                declaration =
                    if textOf annotated == textOf name then
                        ValueDeclaration (Named name []) body

                    else
                        ForeignValue name lines
            in
            annotation :: At range declaration :: replace rest

        first :: rest ->
            first :: replace rest

        [] ->
            []


reportProblems : Bool -> List (Located ForeignImport) -> List Binding -> Reports -> Reports
reportProblems allowed imports found reports =
    let
        checkImport (At range entry) ( aliases, before ) =
            case entry of
                NativeImport _ _ ->
                    ( aliases, notBuilt range before )

                DotnetImport _ (At place name) ->
                    ( Set.insert name aliases
                    , if not allowed then
                        before
                            |> tell "R010" range "an Elm import" "a .NET import outside a library"
                            |> advise "Only a library can call .NET, and so has a use for this import."

                      else if Set.member name aliases then
                        tell "R004" place "unique .NET import alias" name before

                      else
                        before
                    )
    in
    List.foldl checkImport ( Set.empty, reports ) imports
        |> Tuple.second
        |> (\after -> List.foldl (checkBinding allowed) after found)


checkBinding : Bool -> Binding -> Reports -> Reports
checkBinding allowed binding reports =
    let
        one (At range entry) ( hasDotnet, before ) =
            case entry of
                NativeMember _ ->
                    ( hasDotnet, notBuilt range before )

                DotnetMember _ _ ->
                    ( True
                    , if hasDotnet then
                        before
                            |> tell "R016" range "one .NET binding per function" "another .NET binding"
                            |> advise "Keep just one dotnet line."

                      else
                        before
                    )

                PureClaim reason ->
                    ( hasDotnet, emptyReason range reason before )

        checked =
            List.foldl one ( False, reports ) binding.lines |> Tuple.second
    in
    if not allowed then
        reports
            |> tell "R010" binding.range "an ordinary Elm definition" "a foreign binding outside a library"
            |> advise
                ("Only a library can call .NET. Put this function in one, "
                    ++ "and name its folder under \"libraries\" in dotelm.json."
                )

    else
        case binding.annotation of
            Nothing ->
                tell "R007" binding.range "type annotation before this foreign function" "none" checked

            Just _ ->
                checked


notBuilt : Range -> Reports -> Reports
notBuilt range =
    tell "R016" range "a supported foreign platform" "native is not built yet"
        >> advise "Remove the native line; only dotnet bindings and imports are supported."


tell : String -> Range -> String -> String -> Reports -> Reports
tell code range expected found =
    report code range expected found [] >> Tuple.second


importText : ForeignImport -> String
importText entry =
    case entry of
        DotnetImport (At _ parts) (At _ aliasName) ->
            "import dotnet " ++ String.join "." parts ++ " as " ++ aliasName

        NativeImport header (At _ aliasName) ->
            "import native \"" ++ escaped header ++ "\" as " ++ aliasName


escaped : String -> String
escaped text =
    text
        |> String.replace "\\" "\\\\"
        |> String.replace "\"" "\\\""
        |> String.replace "\n" "\\n"
        |> String.replace "\u{000D}" "\\r"
        |> String.replace "\t" "\\t"


lineText : ForeignLine -> String
lineText entry =
    case entry of
        PureClaim Nothing ->
            "pure"

        PureClaim (Just reason) ->
            "pure \"" ++ escaped reason ++ "\""

        DotnetMember kind (At _ parts) ->
            let
                prefix =
                    case kind of
                        Member ->
                            "dotnet "

                        New ->
                            "dotnet new "
            in
            prefix ++ String.join "." parts

        NativeMember (At _ parts) ->
            "native " ++ String.join "." parts
