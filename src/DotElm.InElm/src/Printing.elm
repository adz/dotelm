module Printing exposing (escaped, printExpression, textWith)

{-| Expressions and declarations as Elm text, with parentheses wherever they make the tree clear.
-}

import ForeignSyntax
import Letters
import Numbers
import Syntax exposing (..)


pad : Int -> String
pad count =
    String.repeat count " "


join : String -> List String -> String
join separator parts =
    String.join separator parts


parens : String -> String
parens text =
    "(" ++ text ++ ")"


content : Located a -> a
content (At _ found) =
    found


qualified : QualifiedName -> String
qualified name =
    String.join "." (content name)


{-| A number as Elm can read it back, with the value that the source wrote.
-}
numberText : String -> String
numberText written =
    if String.startsWith "-" written then
        "-" ++ numberText (String.dropLeft 1 written)

    else if String.startsWith "0x" written then
        Numbers.decimal written

    else if isFraction written then
        fractionText written

    else
        written


isFraction : String -> Bool
isFraction written =
    not (String.startsWith "0x" written)
        && (String.contains "." written || String.contains "e" written || String.contains "E" written)


fractionText : String -> String
fractionText written =
    let
        parts =
            String.split "e" (String.toLower written)
    in
    case parts of
        [ mantissa ] ->
            exponentText mantissa 0

        [ mantissa, exponent ] ->
            exponentText mantissa (signedInt exponent 0)

        _ ->
            written


exponentText : String -> Int -> String
exponentText mantissa exponent =
    let
        places =
            case String.indexes "." mantissa of
                index :: _ ->
                    String.length mantissa - index - 1

                [] ->
                    0

        digits =
            mantissa |> String.replace "." "" |> stripZeros
    in
    digits ++ "e" ++ String.fromInt (exponent - places)


stripZeros : String -> String
stripZeros digits =
    case String.uncons digits of
        Just ( '0', rest ) ->
            if rest == "" then
                "0"

            else
                stripZeros rest

        Just _ ->
            digits

        Nothing ->
            "0"


signedInt : String -> Int -> Int
signedInt text fallback =
    if String.startsWith "-" text then
        negate (positiveInt (String.dropLeft 1 text) fallback)

    else if String.startsWith "+" text then
        positiveInt (String.dropLeft 1 text) fallback

    else
        positiveInt text fallback


positiveInt : String -> Int -> Int
positiveInt text fallback =
    text
        |> String.toList
        |> List.foldl
            (\letter found ->
                case found of
                    Just value ->
                        let
                            digit =
                                Char.toCode letter - 48
                        in
                        if digit < 0 || digit > 9 then
                            Nothing

                        else
                            Just (value * 10 + digit)

                    Nothing ->
                        Nothing
            )
            (Just 0)
        |> Maybe.withDefault fallback


{-| Text with the characters that a quoted literal cannot hold escaped.
-}
escaped : String -> String
escaped =
    Letters.each escapedLetter


escapedLetter : Char -> String
escapedLetter letter =
    case letter of
        '\\' ->
            "\\\\"

        '"' ->
            "\\\""

        '\'' ->
            "\\'"

        '\n' ->
            "\\n"

        '\u{000D}' ->
            "\\r"

        '\t' ->
            "\\t"

        _ ->
            if isControl (Char.toCode letter) then
                "\\u{" ++ hexDigits (Char.toCode letter) ++ "}"

            else
                String.fromChar letter


isControl : Int -> Bool
isControl code =
    code < 32 || (code >= 127 && code <= 159)


hexDigits : Int -> String
hexDigits code =
    [ 4096, 256, 16, 1 ]
        |> List.map (\place -> hexDigit (modBy 16 (code // place)))
        |> String.concat


hexDigit : Int -> String
hexDigit value =
    if value < 10 then
        String.fromInt value

    else
        String.fromChar (Char.fromCode (55 + value))


stringLiteral : String -> String
stringLiteral text =
    "\"" ++ escaped text ++ "\""


{-| A text with values in it, each of which is written by the function.
-}
textWith : (Located Expression -> String) -> List (Located Expression) -> String
textWith value parts =
    let
        write part =
            case content part of
                StringLiteral text ->
                    escaped text |> String.replace "{" "{{" |> String.replace "}" "}}" |> hexBraces

                _ ->
                    "{" ++ value part ++ "}"

        -- The braces of \u{0001} belong to the escape.
        hexBraces text =
            case String.split "\\u{{" text of
                before :: codes ->
                    before :: (codes |> List.map (\code -> "\\u{" ++ onceBrace code)) |> String.concat

                [] ->
                    text

        onceBrace code =
            case String.split "}}" code of
                hex :: rest ->
                    String.join "}}" rest |> (\others -> hex ++ "}" ++ others)

                [] ->
                    code
    in
    "$\"" ++ (parts |> List.map write |> String.concat) ++ "\""


characterLiteral : String -> String
characterLiteral text =
    "'" ++ escaped text ++ "'"


typeText : Located TypeSyntax -> String
typeText synthesized =
    case content synthesized of
        TypeVariable name ->
            content name

        TypeName name ->
            qualified name

        TypeApplication head arguments ->
            parens (join " " (typeText head :: List.map typeText arguments))

        FunctionType argument result ->
            parens (typeText argument ++ " -> " ++ typeText result)

        UnitType ->
            "()"

        TupleType items ->
            parens (items |> List.map typeText |> join ", ")

        RecordType extension fields ->
            let
                prefix =
                    case extension of
                        Just name ->
                            content name ++ " | "

                        Nothing ->
                            ""
            in
            "{ " ++ prefix ++ (fields |> List.map typeFieldText |> join ", ") ++ " }"


typeFieldText : Located TypeField -> String
typeFieldText field =
    case content field of
        TypeField name kind ->
            content name ++ " : " ++ typeText kind


patternText : Located Pattern -> String
patternText synthesized =
    case content synthesized of
        VariablePattern name ->
            content name

        WildcardPattern ->
            "_"

        NumberPattern value ->
            numberText value

        StringPattern value ->
            stringLiteral value

        CharacterPattern value ->
            characterLiteral value

        ConstructorPattern name [] ->
            qualified name

        ConstructorPattern name arguments ->
            parens (join " " (qualified name :: List.map patternText arguments))

        UnitPattern ->
            "()"

        TuplePattern items ->
            parens (items |> List.map patternText |> join ", ")

        ListPattern items ->
            "[" ++ (items |> List.map patternText |> join ", ") ++ "]"

        RecordPattern [] ->
            "{}"

        RecordPattern fields ->
            "{ " ++ (fields |> List.map content |> join ", ") ++ " }"

        ConsPattern head tail ->
            parens (patternText head ++ " :: " ++ patternText tail)

        AliasPattern inner name ->
            parens (patternText inner ++ " as " ++ content name)


expressionText : Int -> Located Expression -> String
expressionText indent synthesized =
    let
        render =
            expressionText indent
    in
    case content synthesized of
        Reference name ->
            qualified name

        NumberLiteral value ->
            numberText value

        StringLiteral value ->
            stringLiteral value

        TextWith parts ->
            textWith render parts

        CharacterLiteral value ->
            characterLiteral value

        UnitExpression ->
            "()"

        TupleExpression items ->
            parens (items |> List.map render |> join ", ")

        ListExpression items ->
            "[" ++ (items |> List.map render |> join ", ") ++ "]"

        RecordExpression fields ->
            "{ " ++ recordFieldsText indent fields ++ " }"

        RecordUpdate name fields ->
            "{ " ++ content name ++ " | " ++ recordFieldsText indent fields ++ " }"

        FieldAccess record field ->
            parens (render record) ++ "." ++ content field

        Accessor field ->
            "." ++ content field

        OperatorFunction symbol ->
            parens (content symbol)

        Application head arguments ->
            parens (join " " (render head :: List.map render arguments))

        OperatorChain first rest ->
            parens (render first ++ (rest |> List.map (operationText indent) |> join ""))

        Negation value ->
            "(-" ++ parens (render value) ++ ")"

        IfExpression _ _ _ ->
            conditionalText indent synthesized

        Lambda arguments body ->
            parens ("\\" ++ (arguments |> List.map patternText |> join " ") ++ " -> " ++ render body)

        LetExpression declarations body ->
            letExpressionText indent declarations body

        CaseExpression subject branches ->
            caseExpressionText indent subject branches

        DoExpression steps last ->
            doExpressionText indent steps last


letExpressionText : Int -> List (Located Declaration) -> Located Expression -> String
letExpressionText indent declarations body =
    "(\n"
        ++ pad indent
        ++ "let\n"
        ++ (declarations |> List.map (declarationText (indent + 4)) |> join "\n")
        ++ "\n"
        ++ pad indent
        ++ "in\n"
        ++ pad (indent + 4)
        ++ expressionText (indent + 4) body
        ++ "\n"
        ++ pad indent
        ++ ")"


doExpressionText : Int -> List (Located DoStep) -> Located Expression -> String
doExpressionText indent steps last =
    let
        inside =
            indent + 4

        stepText step =
            case content step of
                NamedStep name value ->
                    patternText name ++ " <- " ++ expressionText inside value

                PlainStep value ->
                    expressionText inside value

                LetStep declarations ->
                    "let\n" ++ (declarations |> List.map (declarationText (inside + 4)) |> join "\n")

        line written =
            pad inside ++ written ++ "\n"
    in
    "(do\n"
        ++ (steps |> List.map (stepText >> line) |> join "")
        ++ line (expressionText inside last)
        ++ pad indent
        ++ ")"


caseExpressionText : Int -> Located Expression -> List (Located CaseBranch) -> String
caseExpressionText indent subject branches =
    "(case "
        ++ expressionText indent subject
        ++ " of\n"
        ++ (branches
                |> List.map
                    (\branch ->
                        case content branch of
                            CaseBranch pattern body ->
                                pad (indent + 4)
                                    ++ patternText pattern
                                    ++ " ->\n"
                                    ++ pad (indent + 8)
                                    ++ expressionText (indent + 8) body
                    )
                |> join "\n"
           )
        ++ "\n"
        ++ pad indent
        ++ ")"


operationText : Int -> Operation -> String
operationText indent operation =
    case operation of
        Operation operator operand ->
            " " ++ content operator ++ " " ++ expressionText indent operand


conditionalText : Int -> Located Expression -> String
conditionalText indent synthesized =
    case content synthesized of
        IfExpression condition whenTrue whenFalse ->
            "("
                ++ "if "
                ++ expressionText indent condition
                ++ " then "
                ++ expressionText indent whenTrue
                ++ " else "
                ++ String.dropLeft 1 (conditionalText indent whenFalse)

        _ ->
            "(" ++ expressionText indent synthesized ++ ")"


recordFieldsText : Int -> List (Located RecordField) -> String
recordFieldsText indent fields =
    fields
        |> List.map
            (\field ->
                case content field of
                    RecordField name value ->
                        content name ++ " = " ++ expressionText indent value
            )
        |> join ", "


declarationText : Int -> Located Declaration -> String
declarationText indent synthesized =
    let
        value =
            case content synthesized of
                ValueDeclaration head body ->
                    bindingHeadText head
                        ++ " =\n"
                        ++ pad (indent + 4)
                        ++ expressionText (indent + 4) body

                ConditionedValue head conditions body ->
                    conditionedValueText indent head conditions body

                ForeignValue name lines ->
                    let
                        line entry =
                            "\n" ++ pad (indent + 4) ++ ForeignSyntax.lineText (content entry)
                    in
                    content name ++ " =" ++ String.concat (List.map line lines)

                InvariantDeclaration _ argument body ->
                    "invariant " ++ patternText argument ++ " -> " ++ expressionText (indent + 4) body

                Deriving _ modules ->
                    "deriving " ++ join ", " (List.map content modules)

                TypeAnnotation name kind ->
                    content name ++ " : " ++ typeText kind

                TypeAlias name variables kind ->
                    "type alias "
                        ++ join " " (content name :: List.map content variables)
                        ++ " = "
                        ++ typeText kind

                CustomType name variables [] ->
                    "type " ++ join " " (content name :: List.map content variables)

                CustomType name variables constructors ->
                    "type "
                        ++ join " " (content name :: List.map content variables)
                        ++ " = "
                        ++ (constructors |> List.map constructorText |> join " | ")

                PortDeclaration name kind ->
                    "port " ++ content name ++ " : " ++ typeText kind

                InfixDeclaration associativity precedence operator function ->
                    "infix "
                        ++ associativityText associativity
                        ++ " "
                        ++ String.fromInt precedence
                        ++ " ("
                        ++ content operator
                        ++ ") = "
                        ++ content function
    in
    pad indent ++ value


conditionedValueText :
    Int
    -> BindingHead
    -> List (Located Condition)
    -> Located Expression
    -> String
conditionedValueText indent head conditions body =
    bindingHeadText head
        ++ " =\n"
        ++ (conditions
                |> List.map (\condition -> pad (indent + 4) ++ conditionText (indent + 8) (content condition))
                |> join "\n"
           )
        ++ "\n"
        ++ pad (indent + 4)
        ++ expressionText (indent + 4) body


conditionText : Int -> Condition -> String
conditionText indent condition =
    case condition of
        Condition Requires body ->
            "requires " ++ expressionText indent body

        Condition Ensures body ->
            "ensures " ++ expressionText indent body

        Needs names ->
            "needs " ++ (names |> List.map content |> join ", ")

        Returns pattern ->
            "returns " ++ patternText pattern

        Naming declarations ->
            "let\n" ++ (declarations |> List.map (declarationText indent) |> join "\n")


bindingHeadText : BindingHead -> String
bindingHeadText head =
    case head of
        Named name arguments ->
            join " " (content name :: List.map patternText arguments)

        Destructuring pattern ->
            patternText pattern


constructorText : Located Constructor -> String
constructorText synthesized =
    case content synthesized of
        Constructor name arguments ->
            join " " (content name :: List.map typeText arguments)


associativityText : Associativity -> String
associativityText associativity =
    case associativity of
        LeftFirst ->
            "left"

        RightFirst ->
            "right"

        NoneFirst ->
            "non"


{-| One expression on one line, for showing a change.
-}
printExpression : Located Expression -> String
printExpression synthesized =
    expressionText 0 synthesized
        |> String.replace "\u{000D}" "\n"
        |> String.split "\n"
        |> List.filter (\line -> line /= "")
        |> List.map String.trim
        |> String.join " "
