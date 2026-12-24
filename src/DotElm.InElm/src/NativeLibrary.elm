module NativeLibrary exposing (Answer(..), Operand(..), call, forShorter, inElm)

{-| What the functions that Elm cannot be written in are in C. Most are one expression. The others need to know how to
compare or order what they are given.
-}

import Set exposing (Set)


{-| What shorter expressions call. All of it is in `call`, except for the letter at a place, which `Native` writes.
-}
forShorter : Set String
forShorter =
    "List.foldl List.foldReversed List.map List.filter List.length List.reverse String.at String.characters"
        |> String.words
        |> List.map ((++) "Elm.Kernel.")
        |> Set.fromList


{-| Functions of `Elm.Kernel.String` that are in `NativeText`, by the same names.
-}
inElm : List String
inElm =
    String.words
        "contains endsWith filter foldr indexes lines map split startsWith trim trimLeft trimRight uncons words"


type Answer
    = Expression String
    | NeedsEquality Bool
    | NeedsOrder String
    | NeedsOrderFunction String
    | Missing


{-| What the first type of a call is, as far as C can tell numbers and texts apart.
-}
type Operand
    = Whole
    | Floating
    | Text
    | Other


call : String -> Operand -> List String -> Answer
call view operand items =
    let
        name =
            String.replace "Elm.Kernel." "" view
    in
    case items of
        [] ->
            if name == "JsArray.empty" then
                Expression "(V)&no_items"

            else
                Missing

        [ a ] ->
            one name a

        [ a, b ] ->
            two name operand a b

        [ a, b, c ] ->
            three name a b c

        _ ->
            Missing


applied : String -> List String -> Answer
applied function items =
    Expression (function ++ "(" ++ String.join ", " items ++ ")")


one : String -> String -> Answer
one name a =
    case name of
        "Basics.not" ->
            Expression ("!" ++ a)

        "Basics.toFloat" ->
            Expression ("vf((double)" ++ a ++ ")")

        "Basics.log" ->
            Expression ("vf(log(fl(" ++ a ++ ")))")

        "Basics.ceiling" ->
            Expression ("whole(ceil(fl(" ++ a ++ ")))")

        "Basics.floor" ->
            Expression ("whole(floor(fl(" ++ a ++ ")))")

        "Basics.round" ->
            Expression ("whole(rounded(fl(" ++ a ++ ")))")

        "Basics.truncate" ->
            Expression ("whole(trunc(fl(" ++ a ++ ")))")

        "Basics.sqrt" ->
            Expression ("vf(sqrt(fl(" ++ a ++ ")))")

        "Basics.isNaN" ->
            Expression ("!!isnan(fl(" ++ a ++ "))")

        "Basics.isInfinite" ->
            Expression ("!!isinf(fl(" ++ a ++ "))")

        "Bitwise.complement" ->
            Expression ("(V)~(int32_t)" ++ a)

        "Char.toCode" ->
            Expression a

        "Char.fromCode" ->
            Expression a

        "List.toArray" ->
            Expression a

        "List.fromArray" ->
            Expression a

        "Char.toLower" ->
            Expression ("((" ++ a ++ " >= 65 && " ++ a ++ " <= 90) ? " ++ a ++ " + 32 : " ++ a ++ ")")

        "List.reverse" ->
            Expression ("reverse(" ++ a ++ ")")

        "List.length" ->
            Expression ("list_length(" ++ a ++ ")")

        "String.length" ->
            Expression ("TX(" ++ a ++ ")->n")

        "String.characters" ->
            Expression ("characters(" ++ a ++ ")")

        "JsArray.length" ->
            Expression ("P(" ++ a ++ ")[0]")

        "String.fromNumber#int" ->
            Expression ("text_int(" ++ a ++ ")")

        "String.fromList" ->
            Expression ("text_of(" ++ a ++ ")")

        _ ->
            Missing


two : String -> Operand -> String -> String -> Answer
two name operand a b =
    case name of
        "Utils.equal" ->
            NeedsEquality True

        "Utils.notEqual" ->
            NeedsEquality False

        "Utils.compare" ->
            NeedsOrder ""

        "Utils.lt" ->
            ordered operand "<" a b

        "Utils.le" ->
            ordered operand "<=" a b

        "Utils.gt" ->
            ordered operand ">" a b

        "Utils.ge" ->
            ordered operand ">=" a b

        "Utils.append" ->
            if operand == Text then
                applied "append" [ a, b ]

            else
                applied "list_append" [ a, b ]

        "Basics.add" ->
            arithmetic operand "+" "add" a b

        "Basics.sub" ->
            arithmetic operand "-" "sub" a b

        "Basics.mul" ->
            arithmetic operand "*" "mul" a b

        "Basics.fdiv" ->
            arithmetic Floating "/" "" a b

        "Bitwise.and" ->
            Expression ("(V)((int32_t)" ++ a ++ " & (int32_t)" ++ b ++ ")")

        "Bitwise.or" ->
            Expression ("(V)((int32_t)" ++ a ++ " | (int32_t)" ++ b ++ ")")

        "Bitwise.xor" ->
            Expression ("(V)((int32_t)" ++ a ++ " ^ (int32_t)" ++ b ++ ")")

        "Basics.xor" ->
            Expression ("(" ++ a ++ " != " ++ b ++ ")")

        "Bitwise.shiftLeftBy" ->
            Expression ("(V)(int32_t)((uint32_t)" ++ b ++ " << (" ++ a ++ " & 31))")

        "Bitwise.shiftRightBy" ->
            Expression ("(V)((int32_t)" ++ b ++ " >> (" ++ a ++ " & 31))")

        "Bitwise.shiftRightZfBy" ->
            Expression ("(V)((uint32_t)" ++ b ++ " >> (" ++ a ++ " & 31))")

        "List.sortBy" ->
            NeedsOrderFunction "sort_by"

        "String.any" ->
            applied "text_any" [ a, b, "1" ]

        "String.all" ->
            applied "!text_any" [ a, b, "0" ]

        "Basics.idiv" ->
            applied "idiv" [ a, b ]

        "Basics.modBy" ->
            applied "modby" [ a, b ]

        "List.cons" ->
            applied "cons" [ a, b ]

        "List.map" ->
            applied "list_map" [ a, b ]

        "List.filter" ->
            applied "list_filter" [ a, b ]

        "JsArray.unsafeGet" ->
            applied "item" [ a, b ]

        "JsArray.initializeFromList" ->
            applied "from_list" [ a, b ]

        "String.cons" ->
            applied "text_cons" [ a, b ]

        "String.join" ->
            applied "join" [ a, b ]

        _ ->
            Missing


ordered : Operand -> String -> String -> String -> Answer
ordered operand sign a b =
    case operand of
        Whole ->
            Expression ("(" ++ a ++ " " ++ sign ++ " " ++ b ++ ")")

        Floating ->
            Expression ("(fl(" ++ a ++ ") " ++ sign ++ " fl(" ++ b ++ "))")

        _ ->
            -- As the numbers of the cases of `Order`, where equal is 1.
            NeedsOrder (" " ++ sign ++ " 1")


arithmetic : Operand -> String -> String -> String -> String -> Answer
arithmetic operand sign function a b =
    if operand == Floating then
        Expression ("vf(fl(" ++ a ++ ") " ++ sign ++ " fl(" ++ b ++ "))")

    else
        applied function [ a, b ]


three : String -> String -> String -> String -> Answer
three name a b c =
    case name of
        "String.slice" ->
            applied "slice" [ a, b, c ]

        "String.foldl" ->
            applied "text_foldl" [ a, b, c ]

        "List.foldl" ->
            applied "fold" [ a, b, c ]

        "List.map2" ->
            applied "map2" [ a, b, c ]

        "List.foldReversed" ->
            applied "fold" [ a, b, "reverse(" ++ c ++ ")" ]

        _ ->
            Missing
