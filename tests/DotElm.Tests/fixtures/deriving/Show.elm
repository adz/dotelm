module Show exposing (derive)

{-| Writes `NAMEFrom`, which holds the rules, and `NAMEShown`.
-}

import Derive exposing (Kind(..), Shape(..))


derive : Derive.Type -> Result String String
derive { name, shape, rules } =
    let
        lower =
            String.toLower (String.left 1 name) ++ String.dropLeft 1 name
    in
    case shape of
        Record fields ->
            let
                names =
                    fields |> List.map .name

                condition =
                    if List.isEmpty rules then
                        "True"

                    else
                        rules |> List.map (\rule -> $"({rule.condition})") |> String.join " && "

                shown field =
                    case field.kind of
                        Named "Int" [] ->
                            Ok $"String.fromInt it.{field.name}"

                        Named "String" [] ->
                            Ok $"it.{field.name}"

                        _ ->
                            Err $"the field {field.name} can't be shown"

                together found =
                    [ $"{lower}From : {fields |> List.map kindOf |> String.join " -> "} -> Result String {name}"
                    , $"{lower}From {String.join " " names} ="
                    , $"    if {condition} then"
                    , "        Ok { " ++ (names |> List.map (\one -> $"{one} = {one}") |> String.join ", ") ++ " }"
                    , "    else"
                    , $"        Err \"{condition}\""
                    , ""
                    , $"{lower}Shown : {name} -> String"
                    , $"{lower}Shown it ="
                    , $"    {String.join " ++ \" \" ++ " found}"
                    ]
                        |> String.join "\n"
            in
            fields |> List.foldr (\field -> Result.map2 (::) (shown field)) (Ok []) |> Result.map together

        Cases _ ->
            Err "only records can be shown"


kindOf : Derive.Field -> String
kindOf { kind } =
    case kind of
        Named name _ ->
            name

        _ ->
            "()"
