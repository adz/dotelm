module Suggestions exposing (elsewhere, forHidden, forMissing, forModule, forName, forQualifier, toInstall)

{-| What to write instead of a module name that means nothing. Suggestions.fs of the compiler in F# says the same.
-}


{-| Whether one begins or ends with the other, as `File` and `FileSystem`. Shorter than three letters says nothing.
-}
isLike : String -> String -> Bool
isLike wanted part =
    let
        lowered =
            String.map Char.toLower wanted

        other =
            String.map Char.toLower part

        fits short long =
            String.length short > 2 && (String.startsWith short long || String.endsWith short long)
    in
    if String.length lowered < String.length other then
        fits lowered other

    else
        fits other lowered


{-| The modules that someone who wrote this name may mean. The last part counts: `Files.Terminal` is like `Terminal`.
-}
like : List String -> List (List String) -> List (List String)
like wanted visible =
    let
        last =
            wanted |> List.reverse |> List.head |> Maybe.withDefault ""
    in
    visible |> List.filter (\name -> name /= wanted && (name |> List.any (isLike last)))


all : List (List String) -> String
all names =
    names |> List.map (String.join ".") |> String.join ", "


{-| For an import of a module that isn't there: those like it, or else every one there is.
-}
forModule : List String -> List (List String) -> String
forModule wanted visible =
    case like wanted visible of
        [] ->
            "These can be imported: " ++ all visible ++ "."

        found ->
            "Perhaps you mean " ++ all found ++ "."


{-| For an import of a module whose package the project does not list.
-}
toInstall : String -> String
toInstall package =
    "Run dotelm install " ++ package ++ ", which adds it to elm.json."


{-| For `Name.value` where `Name` is no import.
-}
forQualifier : List String -> List (List String) -> String
forQualifier wanted visible =
    if List.member wanted visible then
        "Add this line to the imports: import " ++ String.join "." wanted

    else
        forModule wanted visible


{-| For a name without a module before it that an import has: how to write it here. Exposing helps
where there is only one, but a case of a type cannot be exposed on its own.
-}
forName : Bool -> String -> List String -> List String -> Maybe String
forName isCase name qualifiers unimported =
    let
        exposing_ home =
            "import " ++ home ++ " exposing (" ++ name ++ ")"
    in
    case ( qualifiers |> List.map (\qualifier -> qualifier ++ "." ++ name), unimported ) of
        ( [ written ], _ ) ->
            if isCase then
                Just ("Write " ++ written ++ ".")

            else
                Just ("Write " ++ written ++ ", or expose " ++ name ++ " where that module is imported.")

        ( (_ :: _) as several, _ ) ->
            Just ("Write the one that you mean: " ++ String.join ", " several ++ ".")

        ( [], home :: _ ) ->
            Just ("Add this line to the imports: " ++ exposing_ home)

        ( [], [] ) ->
            Nothing


{-| For a function where its result is wanted, with the types it still has to be given.
-}
forMissing : List String -> String
forMissing arguments =
    String.concat
        [ "This still needs "
        , String.fromInt (List.length arguments)
        , " more argument"
        , if List.length arguments == 1 then
            ""

          else
            "s"
        , ": "
        , String.join ", " arguments
        , "."
        ]


{-| For a case of a type here that has the name of an imported one, where the types don't fit.
-}
forHidden : String -> List String -> String
forHidden name others =
    String.concat
        [ "There are two cases called "
        , name
        , ": your own, and "
        , String.join ", " others
        , ". A bare "
        , name
        , " means your own. Write "
        , others |> List.head |> Maybe.withDefault name
        , " for the other, or give yours another name."
        ]


{-| More to say when a module doesn't have a name.
-}
elsewhere : List String -> List (List String) -> String
elsewhere home visible =
    case like home visible of
        [] ->
            ""

        found ->
            " Or look in " ++ all found ++ "."
