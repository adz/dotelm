module Starting exposing (path, refusal, source)

{-| How a program whose `main` takes a record gets it. A small module is written that asks for every field by its name
and kind, and the library dotelm/settings reads them when the program starts.
-}

import Checked exposing (GlobalName, Type(..), TypeName, typeName)
import Dict
import Set exposing (Set)


{-| Its last folder is no `src`, so the module's name is all of it.
-}
path : String
path =
    "Generated/Start.elm"


{-| The module that starts this value, when its type is a function from a record of settings to something in `runs`.
-}
source : Set TypeName -> GlobalName -> Type -> Maybe String
source runs name kind =
    case kind of
        Function (Record fields Nothing) (Named result _) ->
            if Set.member (typeName result) runs then
                Dict.toList fields |> List.foldr addField (Just []) |> Maybe.map (written name)

            else
                Nothing

        _ ->
            Nothing


type alias Field =
    { name : String, reader : String, kind : String }


addField : ( String, Type ) -> Maybe (List Field) -> Maybe (List Field)
addField ( name, kind ) =
    let
        field known =
            if String.startsWith "Maybe " known then
                { name = name, reader = "maybe" ++ String.dropLeft 6 known, kind = known }

            else
                { name = name, reader = String.toLower known, kind = known }
    in
    Maybe.map2 (field >> (::)) (kindOf kind)


kindOf : Type -> Maybe String
kindOf kind =
    case kind of
        Named { home, name } [] ->
            if isCore home.package && List.member name [ "Int", "Float", "Bool", "String" ] then
                Just name

            else
                Nothing

        Named { home, name } [ (Named _ []) as inner ] ->
            if isCore home.package && name == "Maybe" then
                kindOf inner |> Maybe.map ((++) "Maybe ")

            else
                Nothing

        _ ->
            Nothing


{-| Why this value starts no program, given its type if the project has it.
-}
refusal : Set TypeName -> GlobalName -> Maybe Type -> String
refusal runs { home, name } found =
    let
        shown =
            String.join "." (home.name ++ [ name ])

        advice given =
            shown
                ++ " is not something that runs. Give "
                ++ given
                ++ " a type that a library can run, such as a program or a task."
    in
    case found of
        Nothing ->
            "There is no exposed value " ++ shown ++ "."

        Just (Function (Record fields Nothing) (Named result _)) ->
            if Set.member (typeName result) runs then
                "The settings that "
                    ++ name
                    ++ " takes can be Int, Float, Bool, String, or Maybe with one of these. Give "
                    ++ (fields
                            |> Dict.toList
                            |> List.filter (Tuple.second >> kindOf >> (==) Nothing)
                            |> List.map Tuple.first
                            |> String.join ", "
                       )
                    ++ " such a type, and make your own type from it in the program."

            else
                advice "what it returns"

        _ ->
            advice "it"


isCore : String -> Bool
isCore package =
    String.startsWith "elm/core@" package


written : GlobalName -> List Field -> String
written { home, name } fields =
    let
        module_ =
            String.join "." home.name

        listed one =
            fields |> List.map one |> String.join ", "

        wanted field =
            "\"" ++ field.name ++ " : " ++ field.kind ++ "\""

        given field =
            field.name ++ " = Settings.Start." ++ field.reader ++ " \"" ++ field.name ++ "\" values"
    in
    String.join "\n"
        [ "module Generated.Start exposing (main)"
        , ""
        , "import " ++ module_
        , "import Settings.Start"
        , ""
        , ""
        , "main ="
        , "    Settings.Start.program [ "
            ++ listed wanted
            ++ " ] (\\values -> "
            ++ module_
            ++ "."
            ++ name
            ++ " { "
            ++ listed given
            ++ " })"
        , ""
        ]
