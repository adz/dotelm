module NativeLibrary exposing (Answer(..), Operand(..), call, copying, forShorter, inElm, withFunction)

{-| What the functions that Elm cannot be written in are in C. Most are one expression. The others need to know how to
compare or order what they are given.
-}

import Set exposing (Set)


{-| What shorter expressions call. All of it is in `call`, except for the letter at a place, which `Native` writes.
-}
forShorter : Set String
forShorter =
    "List.foldl List.foldRange List.foldReversed List.map List.filter List.length List.reverse"
        ++ " String.at String.characters"
        |> String.words
        |> List.map ((++) "Elm.Kernel.")
        |> Set.fromList


{-| Functions in C that call the function they are given first: the name there, and with how many arguments. With `_by`
after the name they take what is known of that function too.
-}
withFunction : String -> Maybe ( String, Int )
withFunction view =
    case String.replace "Elm.Kernel." "" view of
        "List.map" ->
            Just ( "list_map", 1 )

        "List.filter" ->
            Just ( "list_filter", 1 )

        "List.foldl" ->
            Just ( "fold", 2 )

        "List.foldReversed" ->
            Just ( "fold_reversed", 2 )

        "List.foldRange" ->
            Just ( "fold_range", 2 )

        "List.map2" ->
            Just ( "map2", 2 )

        "String.foldl" ->
            Just ( "text_foldl", 2 )

        "JsArray.foldl" ->
            Just ( "row_foldl", 2 )

        "JsArray.foldr" ->
            Just ( "row_foldr", 2 )

        "JsArray.map" ->
            Just ( "row_map", 1 )

        "JsArray.indexedMap" ->
            Just ( "row_indexed_map", 2 )

        _ ->
            Nothing


{-| Functions inside Elm's own packages that are in `NativeText`, by the same names.
-}
inElm : List ( String, String )
inElm =
    let
        of_ home names =
            String.words names |> List.map (\name -> ( "Elm.Kernel." ++ home ++ "." ++ name, "NativeText." ++ name ))
    in
    of_ "String"
        "contains endsWith filter foldr indexes lines map split startsWith toInt trim trimLeft trimRight uncons words"
        ++ of_ "Parser"
            "chompBase10 consumeBase consumeBase16 findSubString isAsciiCode isSubChar isSubString"


{-| `Placed` is a function with its arguments, that wants the place in the source after those.
-}
type Answer
    = Expression String
    | Placed String (List String)
    | NeedsEquality Bool
    | NeedsOrder String
    | NeedsOrderFunction String
    | NeedsCopies Int String
    | NeedsText (String -> String)
    | Missing


{-| What the first type of a call is, as far as C can tell numbers and texts apart.
-}
type Operand
    = Whole
    | Floating
    | Text
    | Other


{-| What copies the values of a type that only the part written by hand knows.
-}
copying : String -> Maybe String
copying name =
    case name of
        "String.String" ->
            Just "copy_text"

        "Bytes.Bytes" ->
            Just "copy_block"

        "Connection.Raw.Connection" ->
            Just "same"

        "Platform.Task" ->
            Just "copy_task"

        "Terminal.Command" ->
            Just "copy_task"

        _ ->
            Nothing


{-| Functions of the platform's own packages, by their names without the package. They
have the same names in C but for the dot.
-}
outside : Set String
outside =
    "FileSystem.Raw.appendLine FileSystem.Raw.deleteFile FileSystem.Raw.exists FileSystem.Raw.getFullPath"
        ++ " FileSystem.Raw.getParent FileSystem.Raw.names FileSystem.Raw.readAllText FileSystem.Raw.readLines"
        ++ " FileSystem.Raw.whileLocked FileSystem.Raw.writeAllTextAtomic FileSystem.Raw.createDirectory"
        ++ " FileSystem.Raw.getFileLastWriteTimeUtc FileSystem.Raw.getFileLength FileSystem.Raw.moveFile"
        ++ " FileSystem.Raw.readAllBytes FileSystem.Raw.writeAllBytes"
        ++ " Terminal.arguments Terminal.command Terminal.readAll Terminal.readLine Terminal.write Terminal.writeError"
        ++ " Terminal.writeLine Connection.Raw.close Connection.Raw.passed Connection.Raw.receive Connection.Raw.send"
        ++ " Connection.Raw.tcp ChildProcess.Raw.run ChildProcess.Raw.textOf"
        ++ " ChildProcess.Raw.launch ChildProcess.Raw.thisProgram ChildProcess.Raw.whileRunning"
        |> String.words
        |> Set.fromList


call : String -> Operand -> List String -> Answer
call view operand items =
    case String.words view of
        [ package, name ] ->
            if String.startsWith "dotelm/" package && Set.member name outside then
                applied (String.replace "." "_" name) items

            else
                Missing

        _ ->
            known view operand items


known : String -> Operand -> List String -> Answer
known view operand items =
    let
        name =
            String.replace "Elm.Kernel." "" view
    in
    if String.startsWith "Bytes." name then
        ofBytes (String.dropLeft 6 name) items

    else
        ofCore name operand items


{-| All of `bytes.h` has the names that the functions have in Elm's own package.
-}
ofBytes : String -> List String -> Answer
ofBytes name items =
    case ( name, items ) of
        ( "getHostEndianness", [ little, _ ] ) ->
            -- So is every processor that there is a compiler for.
            applied "succeed" [ little, "same" ]

        _ ->
            applied ("bytes_" ++ name) items


ofCore : String -> Operand -> List String -> Answer
ofCore name operand items =
    case items of
        [] ->
            case name of
                "JsArray.empty" ->
                    Expression "(V)&no_items"

                "Basics.e" ->
                    Expression "vf(M_E)"

                "Basics.pi" ->
                    Expression "vf(M_PI)"

                _ ->
                    Missing

        [ a ] ->
            one name a

        [ a, b ] ->
            two name operand a b

        [ a, b, c ] ->
            three name a b c

        [ a, b, c, d ] ->
            if name == "List.foldRange" then
                applied "fold_range" [ a, b, c, d ]

            else if name == "List.map3" then
                mapMany a [ b, c, d ]

            else
                Missing

        function :: lists ->
            if List.member name [ "List.map4", "List.map5" ] then
                mapMany function lists

            else
                Missing


applied : String -> List String -> Answer
applied function items =
    Expression (function ++ "(" ++ String.join ", " items ++ ")")


mapMany : String -> List String -> Answer
mapMany function lists =
    applied "map_many"
        [ function, String.fromInt (List.length lists), "(V[]){ " ++ String.join ", " lists ++ " }" ]


{-| Functions of one number with a fraction, by their names in C, which are the same.
-}
curved : String -> Bool
curved name =
    List.member name [ "cos", "sin", "tan", "acos", "asin", "atan" ]


one : String -> String -> Answer
one name a =
    case name of
        "Debug.toString" ->
            NeedsText identity

        "Debug.todo" ->
            Placed "unfinished" [ a ]

        "Scheduler.succeed" ->
            NeedsCopies 0 "succeed"

        "Scheduler.fail" ->
            NeedsCopies 0 "fail"

        "Process.sleep" ->
            applied "sleep_task" [ a ]

        "Time.now" ->
            NeedsCopies 0 "clock_task"

        "Basics.not" ->
            Expression ("!" ++ a)

        "Basics.toFloat" ->
            Expression ("vf((double)" ++ a ++ ")")

        "Basics.log" ->
            Expression ("vf(log(fl(" ++ a ++ ")))")

        "Basics.ceiling" ->
            Placed "int_ceiling" [ a ]

        "Basics.floor" ->
            Placed "int_floor" [ a ]

        "Basics.round" ->
            Placed "int_round" [ a ]

        "Basics.truncate" ->
            Placed "int_truncate" [ a ]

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
            applied "char_from" [ a ]

        "List.toArray" ->
            Expression a

        "List.fromArray" ->
            Expression a

        "Char.toLower" ->
            applied "to_small" [ a ]

        "Char.toUpper" ->
            applied "to_capital" [ a ]

        "Char.toLocaleLower" ->
            applied "to_small" [ a ]

        "Char.toLocaleUpper" ->
            applied "to_capital" [ a ]

        "String.toLower" ->
            applied "text_lower" [ a ]

        "String.toUpper" ->
            applied "text_upper" [ a ]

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

        "JsArray.singleton" ->
            applied "row_of_one" [ a ]

        "String.reverse" ->
            applied "text_reverse" [ a ]

        "String.fromNumber#float" ->
            applied "text_float" [ a ]

        "String.toFloat" ->
            applied "text_to_float" [ a ]

        "String.fromNumber#int" ->
            Expression ("text_int(" ++ a ++ ")")

        "String.fromList" ->
            Expression ("text_of(" ++ a ++ ")")

        _ ->
            let
                short =
                    String.replace "Basics." "" name
            in
            if curved short then
                Expression ("vf(" ++ short ++ "(fl(" ++ a ++ ")))")

            else
                Missing


two : String -> Operand -> String -> String -> Answer
two name operand a b =
    case name of
        "Time.here" ->
            NeedsCopies 1 "zone_task"

        "Debug.log" ->
            NeedsText (\text -> "logged(" ++ String.join ", " [ a, text, b ] ++ ")")

        "Scheduler.andThen" ->
            applied "next" [ "THEN", a, b ]

        "Scheduler.onError" ->
            applied "next" [ "INSTEAD", a, b ]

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

        -- Written with both sides these are a choice. As functions, they are given two values.
        "Basics.and" ->
            Expression ("(" ++ a ++ " && " ++ b ++ ")")

        "Basics.or" ->
            Expression ("(" ++ a ++ " || " ++ b ++ ")")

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

        "Basics.pow" ->
            if operand == Floating then
                applied "power_float" [ a, b ]

            else
                Placed "power" [ a, b ]

        "Basics.remainderBy" ->
            Placed "remainder_by" [ a, b ]

        "Basics.atan2" ->
            Expression ("vf(atan2(fl(" ++ a ++ "), fl(" ++ b ++ ")))")

        "String.append" ->
            applied "append" [ a, b ]

        "List.sortWith" ->
            applied "sort_with" [ a, b ]

        "JsArray.push" ->
            applied "row_push" [ a, b ]

        "JsArray.map" ->
            applied "row_map" [ a, b ]

        "Basics.idiv" ->
            Placed "idiv" [ a, b ]

        "Basics.modBy" ->
            Placed "modby" [ a, b ]

        "List.cons" ->
            applied "cons" [ a, b ]

        "List.map" ->
            NeedsCopies 1 "list_map"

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
            -- What is no number is greater than anything, as `compare` has it. In C nothing is true of it.
            case sign of
                ">" ->
                    Expression ("!(fl(" ++ a ++ ") <= fl(" ++ b ++ "))")

                ">=" ->
                    Expression ("!(fl(" ++ a ++ ") < fl(" ++ b ++ "))")

                _ ->
                    Expression ("(fl(" ++ a ++ ") " ++ sign ++ " fl(" ++ b ++ "))")

        _ ->
            -- As the numbers of the cases of `Order`, where equal is 1.
            NeedsOrder (" " ++ sign ++ " 1")


arithmetic : Operand -> String -> String -> String -> String -> Answer
arithmetic operand sign function a b =
    if operand == Floating then
        Expression ("vf(fl(" ++ a ++ ") " ++ sign ++ " fl(" ++ b ++ "))")

    else
        Placed function [ a, b ]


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

        "JsArray.initialize" ->
            applied "row_made" [ a, b, c ]

        "JsArray.unsafeSet" ->
            applied "row_set" [ a, b, c ]

        "JsArray.foldl" ->
            applied "row_foldl" [ a, b, c ]

        "JsArray.foldr" ->
            applied "row_foldr" [ a, b, c ]

        "JsArray.indexedMap" ->
            applied "row_indexed_map" [ a, b, c ]

        "JsArray.slice" ->
            applied "row_slice" [ a, b, c ]

        "JsArray.appendN" ->
            applied "row_append" [ a, b, c ]

        "List.foldReversed" ->
            applied "fold_reversed" [ a, b, c ]

        _ ->
            Missing
