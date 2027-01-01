module Parsing exposing (Damage, Error, Report, parse, parseApplication)

{-| Reads a source text into its tree. A mistake costs only the declaration that it is in: reading goes on at the next
one, and `damage` says what the lost one may have defined.
-}

import Dict exposing (Dict)
import Lexing exposing (Comment, Kind(..), Problem, Token(..))
import Reading exposing (..)
import RuleWords
import Syntax exposing (..)


type alias Error =
    { problem : Problem, range : Range }


type alias Damage =
    { range : Range
    , errorIndex : Int
    , values : List String
    , types : List String
    , operators : List String
    , unknownBindings : Bool
    , unknownCases : Bool
    , imports : Bool
    }


type alias Report =
    { header : Maybe (Located Header)
    , imports : List (Located Import)
    , foreignImports : List (Located ForeignImport)
    , declarations : List (Located Declaration)
    , comments : List Comment
    , end : Range
    , errors : List Error
    , damage : List Damage
    }


{-| Where something is read: how deep, the column that it must stay to the right of, and the words that end it.
-}
type alias Place =
    { deep : Int, baseline : Int, steps : Int, stops : List String }


commaOrRound : List String
commaOrRound =
    [ ",", ")" ]


commaOrSquare : List String
commaOrSquare =
    [ ",", "]" ]


commaOrCurly : List String
commaOrCurly =
    [ ",", "}" ]


until : List String -> Place -> Place
until stops place =
    { place | stops = stops }


orUntil : String -> Place -> Place
orUntil stop place =
    if isOneOf stop place.stops then
        place

    else
        { place | stops = stop :: place.stops }


{-| One level further down. The text of a program must not decide how deep the parser calls itself.
-}
deeper : Place -> State -> (Place -> Parsed a) -> Parsed a
deeper place state read =
    if place.deep >= 128 then
        fail "nesting at most 128 levels" "Split the expression into smaller definitions." state

    else
        read (below place)


below : Place -> Place
below place =
    { place | deep = place.deep + 1 }



-- TYPES


typeExpression : Place -> State -> Parsed (Located TypeSyntax)
typeExpression outer state =
    deeper outer state <|
        \place ->
            indented place.baseline state
                |> andThen (\_ -> typeAtom place)
                |> andThen
                    (\first after ->
                        typeArguments place (line state) [] after |> andThen (applyType state first)
                    )
                |> andThen (functionType place state)


applyType : State -> Located TypeSyntax -> List (Located TypeSyntax) -> State -> Parsed (Located TypeSyntax)
applyType from first arguments state =
    if List.isEmpty arguments then
        Done first state

    else
        located from (TypeApplication first arguments) state


functionType : Place -> State -> Located TypeSyntax -> State -> Parsed (Located TypeSyntax)
functionType place from argument state =
    if is "->" state && not (isOneOf "->" place.stops) then
        skipAt place.baseline "->" state
            |> andThen (\_ -> typeExpression place)
            |> andThen (\result -> located from (FunctionType argument result))

    else
        Done argument state


startsType : State -> Bool
startsType state =
    isLowerName state || isUpperName state || is "(" state || is "{" state


typeArguments : Place -> Int -> List (Located TypeSyntax) -> State -> Parsed (List (Located TypeSyntax))
typeArguments place from found state =
    if startsType state && not (boundary place.baseline from place.stops state) then
        case typeAtom place state of
            Done argument after ->
                typeArguments place from (argument :: found) after

            Failed problem range after ->
                Failed problem range after

    else
        Done (List.reverse found) state


typeAtom : Place -> State -> Parsed (Located TypeSyntax)
typeAtom place state =
    indented place.baseline state |> andThen (\_ -> typeAtomHere place)


typeAtomHere : Place -> State -> Parsed (Located TypeSyntax)
typeAtomHere place state =
    let
        from =
            state
    in
    if isLowerName state then
        lowerName state |> andThen (\name -> located from (TypeVariable name))

    else if isUpperName state then
        qualified False state |> andThen (\name -> located from (TypeName name))

    else if is "(" state then
        skipAt place.baseline "(" state
            |> andThen
                (\_ inside ->
                    if is ")" inside then
                        Done [] inside

                    else
                        several place.baseline (typeExpression (until commaOrRound place)) inside
                )
            |> andThen (\items inside -> skipAt place.baseline ")" inside |> andThen (\_ -> groupedType from items))

    else if is "{" state then
        skipAt place.baseline "{" state
            |> andThen (\_ -> extension place)
            |> andThen (typeFields place)
            |> andThen (located from)

    else
        fail "type" "Use a type name, tuple or record type." state


groupedType : State -> List (Located TypeSyntax) -> State -> Parsed (Located TypeSyntax)
groupedType from items =
    case items of
        [] ->
            located from UnitType

        [ At _ item ] ->
            located from item

        _ ->
            located from (TupleType items)


{-| The name in `{ name | ...`.
-}
extension : Place -> State -> Parsed (Maybe Name)
extension place state =
    if isLowerName state && nextText state == "|" then
        lowerName state
            |> andThen
                (\name after ->
                    skipAt place.baseline "|" after
                        |> andThen
                            (\_ next ->
                                if is "}" next then
                                    fail "record field" "Add at least one field after '|'." next

                                else
                                    Done (Just name) next
                            )
                )

    else
        Done Nothing state


typeFields : Place -> Maybe Name -> State -> Parsed TypeSyntax
typeFields place extended state =
    fields place typeField state |> map (RecordType extended)


fields : Place -> (Place -> State -> Parsed a) -> State -> Parsed (List a)
fields place field state =
    if is "}" state then
        skipAt place.baseline "}" state |> map (\_ -> [])

    else
        several place.baseline (field place) state
            |> andThen (\found after -> skipAt place.baseline "}" after |> map (\_ -> found))


typeField : Place -> State -> Parsed (Located TypeField)
typeField place state =
    nameAt place.baseline lowerName state
        |> andThen
            (\name after ->
                skipAt place.baseline ":" after
                    |> andThen (\_ -> typeExpression (until commaOrCurly place))
                    |> andThen (\kind -> located state (TypeField name kind))
            )



-- PATTERNS


pattern : Place -> State -> Parsed (Located Pattern)
pattern outer state =
    deeper outer state <|
        \place ->
            patternAtom place state
                |> andThen (constructorArguments place (line state) state)
                |> andThen (consPattern place state)
                |> andThen (aliasPattern place state)


constructorArguments : Place -> Int -> State -> Located Pattern -> State -> Parsed (Located Pattern)
constructorArguments place onLine from first state =
    case first of
        At _ (ConstructorPattern name []) ->
            patternArguments place onLine [] state
                |> andThen (\arguments -> located from (ConstructorPattern name arguments))

        _ ->
            Done first state


patternArguments : Place -> Int -> List (Located Pattern) -> State -> Parsed (List (Located Pattern))
patternArguments place from found state =
    if startsPattern state && not (boundary place.baseline from place.stops state) then
        case patternAtom place state of
            Done argument after ->
                patternArguments place from (argument :: found) after

            Failed problem range after ->
                Failed problem range after

    else
        Done (List.reverse found) state


consPattern : Place -> State -> Located Pattern -> State -> Parsed (Located Pattern)
consPattern place from first state =
    if is "::" state && not (isOneOf "::" place.stops) then
        skipAt place.baseline "::" state
            |> andThen (\_ -> indented place.baseline)
            |> andThen (\_ -> pattern (orUntil "as" place))
            |> andThen (\rest -> located from (ConsPattern first rest))

    else
        Done first state


aliasPattern : Place -> State -> Located Pattern -> State -> Parsed (Located Pattern)
aliasPattern place from inner state =
    if is "as" state && not (isOneOf "as" place.stops) then
        skipAt place.baseline "as" state
            |> andThen (\_ -> nameAt place.baseline lowerName)
            |> andThen (\name -> located from (AliasPattern inner name))

    else
        Done inner state


startsPattern : State -> Bool
startsPattern state =
    case kind state of
        LowerName ->
            isLowerName state

        UpperName ->
            True

        Wildcard ->
            True

        Number ->
            True

        Text_ ->
            True

        Character ->
            True

        Symbol ->
            is "(" state || is "[" state || is "{" state

        Operator ->
            is "-" state

        _ ->
            False


{-| A caller may start a sibling at the column of its block. Only what comes after the first token of a pattern is a
continuation of it.
-}
patternAtom : Place -> State -> Parsed (Located Pattern)
patternAtom place state =
    patternValue place state |> andThen (located state)


patternValue : Place -> State -> Parsed Pattern
patternValue place state =
    case kind state of
        LowerName ->
            if isLowerName state then
                lowerName state |> map VariablePattern

            else
                notPattern state

        UpperName ->
            qualified False state |> map (\name -> ConstructorPattern name [])

        Wildcard ->
            take state |> map (\_ -> WildcardPattern)

        Number ->
            if isFraction (text state) then
                Failed
                    { expected = "integer pattern"
                    , found = "'" ++ text state ++ "'"
                    , hint = "Only integer numbers are allowed in patterns."
                    }
                    (start state)
                    (afterToken state)

            else
                take state |> map NumberPattern

        Text_ ->
            take state |> map (\found -> StringPattern (literal found))

        Character ->
            take state |> map (\found -> CharacterPattern (literal found))

        _ ->
            case text state of
                "-" ->
                    fail "pattern" "A pattern cannot be a negative number. Compare with == instead." state

                "(" ->
                    groupedPattern place ")" commaOrRound state |> map tuplePattern

                "[" ->
                    groupedPattern place "]" commaOrSquare state |> map ListPattern

                "{" ->
                    take state
                        |> andThen (\_ -> grouped place "}" (nameAt place.baseline lowerName))
                        |> map RecordPattern

                _ ->
                    notPattern state


notPattern : State -> Parsed a
notPattern =
    fail "pattern" "Use a name, literal, constructor, tuple, list or record pattern."


afterToken : State -> State
afterToken state =
    case take state of
        Done _ after ->
            after

        Failed _ _ after ->
            after


tuplePattern : List (Located Pattern) -> Pattern
tuplePattern items =
    case items of
        [] ->
            UnitPattern

        [ At _ item ] ->
            item

        _ ->
            TuplePattern items


groupedPattern : Place -> String -> List String -> State -> Parsed (List (Located Pattern))
groupedPattern place close stops state =
    let
        item inside =
            indented place.baseline inside |> andThen (\_ -> pattern (until stops place))
    in
    take state |> andThen (\_ -> grouped place close item)


{-| What stands between brackets of which the first has been read.
-}
grouped : Place -> String -> (State -> Parsed a) -> State -> Parsed (List a)
grouped place close item state =
    if is close state then
        skipAt place.baseline close state |> map (\_ -> [])

    else
        several place.baseline item state
            |> andThen (\items after -> skipAt place.baseline close after |> map (\_ -> items))



-- LITERALS


isFraction : String -> Bool
isFraction number =
    not (String.startsWith "0x" number)
        && (String.contains "." number || String.contains "e" number || String.contains "E" number)


{-| What a literal stands for, without its quotes. The lexer has checked it.
-}
literal : String -> String
literal written =
    let
        width =
            if String.startsWith "\"\"\"" written then
                3

            else
                1

        inside =
            String.slice width (String.length written - width) written
    in
    if String.contains "\\" inside then
        String.split "\\" inside |> unescape True [] |> String.concat

    else
        inside


{-| Each part but the first comes after a backslash. An empty one comes before a second backslash, which it escapes.
-}
unescape : Bool -> List String -> List String -> List String
unescape isPlain done parts =
    case parts of
        [] ->
            List.reverse done

        part :: rest ->
            if isPlain then
                unescape False (part :: done) rest

            else if part == "" then
                unescape True ("\\" :: done) rest

            else
                unescape False (escaped part :: done) rest


escaped : String -> String
escaped part =
    case String.uncons part of
        Just ( 'n', rest ) ->
            "\n" ++ rest

        Just ( 'r', rest ) ->
            "\u{000D}" ++ rest

        Just ( 't', rest ) ->
            "\t" ++ rest

        Just ( 'u', rest ) ->
            case String.indexes "}" rest of
                close :: _ ->
                    String.dropLeft (close + 1) rest
                        |> String.cons (Char.fromCode (hexadecimal (String.slice 1 close rest)))

                [] ->
                    part

        _ ->
            part


hexadecimal : String -> Int
hexadecimal digits =
    digits |> String.foldl (\digit sum -> sum * 16 + hexDigit (Char.toCode digit)) 0


hexDigit : Int -> Int
hexDigit code =
    if code >= 97 then
        code - 87

    else if code >= 65 then
        code - 55

    else
        code - 48



-- EXPRESSIONS


expression : Place -> State -> Parsed (Located Expression)
expression outer state =
    deeper outer state <|
        \place ->
            indented (leftmost place) state
                |> andThen
                    (\_ here ->
                        if boundary place.baseline (line here) place.stops here then
                            fail "expression" "Add an expression indented beyond its declaration." here

                        else
                            operated place here
                    )


{-| The column that a new line of an expression must be beyond. In a `do` that is where its steps begin.
-}
leftmost : Place -> Int
leftmost place =
    max place.baseline place.steps


operated : Place -> State -> Parsed (Located Expression)
operated place state =
    application place state
        |> andThen
            (\first after ->
                operations place (line state) [] after |> andThen (chain state first)
            )


operations : Place -> Int -> List Operation -> State -> Parsed (List Operation)
operations place from found state =
    if isOperator state && not (boundary (leftmost place) from place.stops state) then
        case identifier state |> andThen (\name after -> application place after |> map (Operation name)) of
            Done operation after ->
                operations place from (operation :: found) after

            Failed problem range after ->
                Failed problem range after

    else
        Done (List.reverse found) state


chain : State -> Located Expression -> List Operation -> State -> Parsed (Located Expression)
chain from first rest state =
    if is "=" state then
        fail "operator such as ==" "Use == for equality; = only introduces a definition." state

    else if is "<-" state then
        fail "operator such as ==" nameFirst state

    else if List.isEmpty rest then
        Done first state

    else
        located from (OperatorChain first rest) state


nameFirst : String
nameFirst =
    "A step with a name begins a line, NAME <- STEP, and the line above the steps ends with do."


application : Place -> State -> Parsed (Located Expression)
application place state =
    term place state
        |> andThen
            (\first after ->
                applied place (line state) [] after
                    |> andThen
                        (\found next ->
                            if List.isEmpty found then
                                Done first next

                            else
                                located state (Application first found) next
                        )
            )


applied : Place -> Int -> List (Located Expression) -> State -> Parsed (List (Located Expression))
applied place from found state =
    if startsDo place state then
        fail "end of the arguments" "Write <| before this do, or put it and its steps in round brackets." state

    else if startsArgument state && not (boundary (leftmost place) from place.stops state) then
        case term place state of
            Done argument after ->
                applied place from (argument :: found) after

            Failed problem range after ->
                Failed problem range after

    else
        Done (List.reverse found) state


startsArgument : State -> Bool
startsArgument state =
    case kind state of
        Piece ->
            String.startsWith "$" (text state)

        LowerName ->
            isLowerName state

        Wildcard ->
            True

        UpperName ->
            True

        Number ->
            True

        Text_ ->
            True

        Character ->
            True

        Symbol ->
            is "(" state || is "[" state || is "{" state

        Operator ->
            is "." state || (is "-" state && not (adjacent state) && nextIsAdjacent state)

        _ ->
            False


term : Place -> State -> Parsed (Located Expression)
term outer state =
    deeper outer state <|
        \place ->
            indented place.baseline state
                |> andThen (\_ -> termValue place)
                |> andThen (located state)
                |> accesses state


accesses : State -> Parsed (Located Expression) -> Parsed (Located Expression)
accesses from parsed =
    case parsed of
        Done target state ->
            if is "." state && adjacent state then
                accesses from
                    (take state
                        |> andThen (\_ -> fieldName)
                        |> andThen (\name -> located from (FieldAccess target name))
                    )

            else
                parsed

        Failed _ _ _ ->
            parsed


fieldName : State -> Parsed Name
fieldName state =
    if adjacent state then
        lowerName state

    else
        fail "field name immediately after '.'" "Remove whitespace or comments between the dot and field name." state


termValue : Place -> State -> Parsed Expression
termValue place state =
    case kind state of
        LowerName ->
            case text state of
                "if" ->
                    conditional place [] state

                "let" ->
                    letExpression place state

                "case" ->
                    caseExpression place state

                word ->
                    if startsDo place state then
                        take state |> andThen (\_ inside -> doSteps (stepsAt (column inside) place) [] inside)

                    else if isKeyword word then
                        notExpression state

                    else
                        qualified False state |> map Reference

        UpperName ->
            qualified False state |> map Reference

        Wildcard ->
            identifier state |> map (\(At range name) -> Reference (At range [ name ]))

        Number ->
            take state |> map NumberLiteral

        Text_ ->
            take state |> map (\found -> StringLiteral (literal found))

        Piece ->
            if String.startsWith "$" (text state) then
                pieces place [] state

            else
                fail "value" "Write a value between the braces, or {{ for a brace in the text." state

        Character ->
            take state |> map (\found -> CharacterLiteral (literal found))

        _ ->
            case text state of
                "\\" ->
                    lambda place state

                "-" ->
                    skipAt place.baseline "-" state |> andThen (\_ -> term place) |> map Negation

                "." ->
                    skipAt place.baseline "." state |> andThen (\_ -> fieldName) |> map Accessor

                "(" ->
                    take state |> andThen (\_ -> roundExpression place)

                "[" ->
                    take state
                        |> andThen (\_ -> grouped place "]" (expression (until commaOrSquare place)))
                        |> map ListExpression

                "{" ->
                    skipAt place.baseline "{" state
                        |> andThen (\_ -> extension place)
                        |> andThen (recordExpression place)

                _ ->
                    notExpression state


{-| A text with values in it. Its parts are the texts between the values, as literals, and the values.
-}
pieces : Place -> List (Located Expression) -> State -> Parsed Expression
pieces place found state =
    let
        written =
            text state

        isLast =
            String.endsWith "\"" written

        add part =
            case part of
                At _ (StringLiteral "") ->
                    found

                _ ->
                    part :: found
    in
    take state
        |> andThen (\_ -> located state (StringLiteral (pieceText written)))
        |> andThen
            (\part after ->
                if isLast then
                    Done (TextWith (List.reverse (add part))) after

                else
                    expression place after
                        |> andThen
                            (\value next ->
                                if kind next == Piece && String.startsWith "}" (text next) then
                                    pieces place (value :: add part) next

                                else
                                    fail "}" "Close the value with a brace: $\"Order {number}\"." next
                            )
            )


{-| What a piece stands for, without the quotes or braces around it. The lexer has checked it.
-}
pieceText : String -> String
pieceText written =
    let
        inside =
            written
                |> String.dropRight 1
                |> String.dropLeft
                    (if String.startsWith "$" written then
                        2

                     else
                        1
                    )
    in
    literal ("\"" ++ (inside |> String.replace "{{" "{" |> String.replace "}}" "}") ++ "\"")


notExpression : State -> Parsed a
notExpression =
    fail "expression" "Add a literal, name or compound expression."


roundExpression : Place -> State -> Parsed Expression
roundExpression place state =
    if isOperator state && nextText state == ")" then
        identifier state
            |> andThen (\name after -> skipAt place.baseline ")" after |> map (\_ -> OperatorFunction name))

    else
        grouped place ")" (expression (until commaOrRound place)) state |> map tupleExpression


tupleExpression : List (Located Expression) -> Expression
tupleExpression items =
    case items of
        [] ->
            UnitExpression

        [ At _ item ] ->
            item

        _ ->
            TupleExpression items


lambda : Place -> State -> Parsed Expression
lambda place state =
    skipAt place.baseline "\\" state
        |> andThen (\_ -> indented place.baseline)
        |> andThen (\_ -> patternAtom place)
        |> andThen (\first after -> patternArguments place (line state) [ first ] after)
        |> andThen
            (\parameters after ->
                skipAt place.baseline "->" after
                    |> andThen (\_ -> expression place)
                    |> map (Lambda parameters)
            )


type Alternative
    = Alternative Range (Located Expression) (Located Expression)


{-| Only real nesting goes deeper: `else if` goes round here, however many there are.
-}
conditional : Place -> List Alternative -> State -> Parsed Expression
conditional place found state =
    if is "if" state then
        case alternative place state of
            Done next after ->
                conditional place (next :: found) after

            Failed problem range after ->
                Failed problem range after

    else
        expression place state |> map (\(At range last) -> List.foldl otherwise (At range last) found |> valueOf)


valueOf : Located a -> a
valueOf (At _ value) =
    value


otherwise : Alternative -> Located Expression -> Located Expression
otherwise (Alternative (Range a b c _ _ _) condition whenTrue) whenFalse =
    case whenFalse of
        At (Range _ _ _ d e f) _ ->
            At (Range a b c d e f) (IfExpression condition whenTrue whenFalse)


alternative : Place -> State -> Parsed Alternative
alternative place state =
    skipAt place.baseline "if" state
        |> andThen (\_ -> expression (orUntil "then" place))
        |> andThen
            (\condition after ->
                skipAt place.baseline "then" after
                    |> andThen (\_ -> expression (orUntil "else" place))
                    |> andThen
                        (\whenTrue next ->
                            skipAt place.baseline "else" next
                                |> map (\_ -> Alternative (start state) condition whenTrue)
                        )
            )


recordExpression : Place -> Maybe Name -> State -> Parsed Expression
recordExpression place extended state =
    fields place recordField state
        |> map
            (case extended of
                Just name ->
                    RecordUpdate name

                Nothing ->
                    RecordExpression
            )


recordField : Place -> State -> Parsed (Located RecordField)
recordField place state =
    nameAt place.baseline lowerName state
        |> andThen
            (\name after ->
                skipAt place.baseline "=" after
                    |> andThen (\_ -> expression (until commaOrCurly place))
                    |> andThen (\value -> located state (RecordField name value))
            )


letExpression : Place -> State -> Parsed Expression
letExpression place state =
    letBlock place state |> andThen (letBody place)


letBlock : Place -> State -> Parsed (List (Located Declaration))
letBlock place state =
    skipAt place.baseline "let" state
        |> andThen
            (\_ inside ->
                if is "!" inside && adjacent inside then
                    fail "definition" "Write NAME <- STEP, without let, for what a step gives." inside

                else if column inside <= place.baseline then
                    fail "indented let declaration" "Indent declarations beyond the enclosing definition." inside

                else if column inside <= column state then
                    fail "indented let declaration" "Indent declarations further than 'let'." inside

                else
                    letDeclarations { place | baseline = column inside } [] inside
            )


letBody : Place -> List (Located Declaration) -> State -> Parsed Expression
letBody place found state =
    skipAt place.baseline "in" state
        |> andThen (\_ -> expression place)
        |> map (LetExpression found)


letDeclarations : Place -> List (Located Declaration) -> State -> Parsed (List (Located Declaration))
letDeclarations place found state =
    case valueDeclaration False place state of
        Done declared after ->
            if not (is "in" after) && not (ended after) && column after == place.baseline then
                letDeclarations place (declared :: found) after

            else
                Done (List.reverse (declared :: found)) after

        Failed problem range after ->
            Failed problem range after


{-| `do` is a word of the language only at the end of a line with something further in below it. Elsewhere it is a name.
-}
startsDo : Place -> State -> Bool
startsDo place state =
    if is "do" state then
        case take state of
            Done _ after ->
                not (ended after) && line after > line state && column after > leftmost place

            Failed _ _ _ ->
                False

    else
        False


{-| A step begins in this column, and so can the `else` of an `if` that is a step.
-}
stepsAt : Int -> Place -> Place
stepsAt at place =
    { place | baseline = at - 1, steps = at }


doSteps : Place -> List (Located DoStep) -> State -> Parsed Expression
doSteps place found state =
    case doStep place state of
        Done made after ->
            if not (ended after) && column after == place.steps && not (isOneOf (text after) place.stops) then
                doSteps place (made :: found) after

            else
                case made of
                    At _ (PlainStep last) ->
                        Done (DoExpression (List.reverse found) last) after

                    _ ->
                        fail "last step of the do"
                            "The last line gives the value of the whole, without a name: Task.succeed total."
                            after

        Failed problem range after ->
            Failed problem range after


doStep : Place -> State -> Parsed (Located DoStep)
doStep place state =
    if is "let" state then
        letStep place state |> andThen (located state)

    else
        case namedStep place state of
            Just named ->
                named |> andThen (located state)

            Nothing ->
                operated place state |> map PlainStep |> andThen (located state)


{-| Only a pattern with an arrow after it names what a step gives. The next step begins in the same column, and is no
part of the pattern: `Shop.open 5` with `total <- Shop.total` below it is a call.
-}
namedStep : Place -> State -> Maybe (Parsed DoStep)
namedStep place state =
    if startsPattern state then
        case pattern ({ place | baseline = place.steps } |> orUntil "<-" |> orUntil "=") state of
            Done name after ->
                if is "=" after then
                    fail "step of the do" letOrArrow after
                        |> Just

                else if is "<-" after then
                    skipAt place.baseline "<-" after
                        |> andThen (\_ -> expression place)
                        |> map (NamedStep name)
                        |> Just

                else
                    Nothing

            Failed _ _ _ ->
                Nothing

    else
        Nothing


letOrArrow : String
letOrArrow =
    "Write let NAME = VALUE for a value, or NAME <- STEP for what a step gives."


{-| With an `in` after it, a `let` is an ordinary expression.
-}
letStep : Place -> State -> Parsed DoStep
letStep place state =
    letBlock place state
        |> andThen
            (\found after ->
                if is "in" after then
                    letBody place found after |> andThen (located state) |> map PlainStep

                else
                    Done (LetStep found) after
            )


caseExpression : Place -> State -> Parsed Expression
caseExpression place state =
    skipAt place.baseline "case" state
        |> andThen (\_ -> expression (orUntil "of" place))
        |> andThen
            (\subject after ->
                skipAt place.baseline "of" after
                    |> andThen
                        (\_ inside ->
                            if column inside <= place.baseline then
                                fail "indented case branch" "Indent branches beyond the enclosing definition." inside

                            else
                                branches { place | baseline = column inside } [] inside
                        )
                    |> map (CaseExpression subject)
            )


branches : Place -> List (Located CaseBranch) -> State -> Parsed (List (Located CaseBranch))
branches place found state =
    case branch place state of
        Done next after ->
            if not (ended after) && column after == place.baseline && not (isOneOf (text after) place.stops) then
                branches place (next :: found) after

            else
                Done (List.reverse (next :: found)) after

        Failed problem range after ->
            Failed problem range after


branch : Place -> State -> Parsed (Located CaseBranch)
branch place state =
    pattern (orUntil "->" place) state
        |> andThen
            (\matched after ->
                skipAt place.baseline "->" after
                    |> andThen (\_ -> expression place)
                    |> andThen (\body -> located state (CaseBranch matched body))
            )



-- VALUES


{-| A definition or an annotation. The baseline is the column where it starts.
-}
valueDeclaration : Bool -> Place -> State -> Parsed (Located Declaration)
valueDeclaration allowsForeign place state =
    if isLowerName state then
        lowerName state
            |> andThen
                (\name after ->
                    if is ":" after then
                        skipAt place.baseline ":" after
                            |> andThen (\_ -> typeExpression (until [] place))
                            |> map (TypeAnnotation name)

                    else
                        patternArguments (until [ "=" ] place) (line state) [] after
                            |> andThen (\parameters -> definition allowsForeign place (Named name parameters))
                )
            |> andThen (located state)

    else if place.baseline == 1 && startsPattern state then
        fail "name of a declaration"
            "A pattern can only take a value apart inside a 'let'. Name the whole value here."
            state

    else
        pattern (until [ "=" ] place) state
            |> andThen (\taken -> definition False place (Destructuring taken))
            |> andThen (located state)


definition : Bool -> Place -> BindingHead -> State -> Parsed Declaration
definition allowsForeign place head state =
    skipAt place.baseline "=" state
        |> andThen
            (\_ after ->
                let
                    ordinary =
                        definitionBody (until [ "in" ] place) head
                in
                case head of
                    Named name [] ->
                        if allowsForeign && List.member (text after) [ "pure", "dotnet", "native" ] then
                            case foreignBody name after of
                                Just found ->
                                    found

                                Nothing ->
                                    ordinary after

                        else
                            ordinary after

                    _ ->
                        ordinary after
            )


foreignBody : Name -> State -> Maybe (Parsed Declaration)
foreignBody name state =
    case foreignLines [] state of
        Done found after ->
            if (ended after || column after == 1) && List.any isPlatform found then
                Just (Done (ForeignValue name found) after)

            else
                Nothing

        Failed problem range after ->
            if namesPlatform state then
                Just (Failed problem range after)

            else
                Nothing


{-| Whether this can only be meant as a line for a platform: the word, and a class on the same line.
-}
namesPlatform : State -> Bool
namesPlatform state =
    case ( text state, take state ) of
        ( "dotnet", Done _ after ) ->
            line after == line state && (isUpperName after || text after == "new")

        ( "pure", Done _ after ) ->
            case reasonOn (line state) after of
                Done _ next ->
                    line next > line state && column next > 1 && text next == "dotnet" && sharesLine next

                Failed _ _ _ ->
                    False

        _ ->
            False


{-| Whether something follows this word on its line.
-}
sharesLine : State -> Bool
sharesLine state =
    case take state of
        Done _ after ->
            line after == line state

        Failed _ _ _ ->
            False


isPlatform : Located ForeignLine -> Bool
isPlatform (At _ entry) =
    case entry of
        PureClaim _ ->
            False

        _ ->
            True


foreignLines : List (Located ForeignLine) -> State -> Parsed (List (Located ForeignLine))
foreignLines found state =
    case foreignLine (List.isEmpty found) state |> andThen (located state) of
        Done entry after ->
            if line after > line state && column after > 1 && List.member (text after) [ "dotnet", "native" ] then
                foreignLines (entry :: found) after

            else
                Done (List.reverse (entry :: found)) after

        Failed problem range after ->
            Failed problem range after


foreignLine : Bool -> State -> Parsed ForeignLine
foreignLine first state =
    indented 1 state
        |> andThen
            (\_ here ->
                case text here of
                    "pure" ->
                        if first then
                            take here |> andThen (\_ -> reasonOn (line here)) |> map PureClaim

                        else
                            fail "platform binding" "Put pure before the platform lines." here

                    "dotnet" ->
                        take here |> andThen (\_ -> dotnetMember (line here))

                    _ ->
                        take here |> andThen (\_ -> memberOn (line here) 2) |> map NativeMember
            )


{-| The text behind `pure`, on the same line.
-}
reasonOn : Int -> State -> Parsed (Maybe String)
reasonOn onLine state =
    if kind state == Text_ && line state == onLine then
        take state |> map (literal >> Just)

    else
        Done Nothing state


dotnetMember : Int -> State -> Parsed ForeignLine
dotnetMember onLine state =
    case text state of
        "new" ->
            take state |> andThen (\_ -> memberOn onLine 1) |> map (DotnetMember New)

        _ ->
            memberOn onLine 2 state |> map (DotnetMember Member)


memberOn : Int -> Int -> State -> Parsed QualifiedName
memberOn onLine least state =
    if line state == onLine && isUpperName state then
        qualified False state
            |> andThen
                (\((At _ parts) as name) after ->
                    if List.length parts >= least then
                        Done name after

                    else
                        fail "qualified foreign name" "Give the owner and the member, separated by a dot." state
                )

    else
        fail "foreign name on the same line" "Put the name after the platform word." state


definitionBody : Place -> BindingHead -> State -> Parsed Declaration
definitionBody place head state =
    if place.baseline == 1 && is "let" state then
        case letBlock place state of
            Done found after ->
                if goesOnWithRules place after then
                    withConditions place head state

                else
                    letBody place found after |> andThen (located state) |> map (ValueDeclaration head)

            Failed problem range after ->
                Failed problem range after

    else
        withConditions place head state


withConditions : Place -> BindingHead -> State -> Parsed Declaration
withConditions place head state =
    if isClause place state then
        case conditions place [] state of
            Done [] _ ->
                plainBody place head state

            Done found after ->
                if ended after || column after <= place.baseline then
                    plainBody place head state

                else
                    conditionedBody place head found after

            Failed problem range after ->
                Failed problem range after

    else
        plainBody place head state


plainBody : Place -> BindingHead -> State -> Parsed Declaration
plainBody place head state =
    topBody place state |> map (ValueDeclaration head)


conditionedBody : Place -> BindingHead -> List (Located Condition) -> State -> Parsed Declaration
conditionedBody place head found state =
    if place.baseline /= 1 then
        fail "conditions at the start of a top-level definition"
            "Move needs, requires and ensures out of this local definition."
            state

    else if List.any isNaming found && not (List.any isRule found) then
        fail "requires or ensures below these names" "The names beside returns and let are only for rules." state

    else if takesNothing head && List.any isRequires found then
        fail "requires on a function with arguments" "Use ensures for a value without arguments." state

    else
        topBody place state |> map (ConditionedValue head found)


{-| What is left over after the body of a top-level definition is always wrong. Where the body begins with a word that
is nearly one of a rule, that word is the reason: `require level >= 0` takes the next lines for arguments.
-}
topBody : Place -> State -> Parsed (Located Expression)
topBody place state =
    case expression place state of
        (Done _ after) as read ->
            if place.baseline == 1 && not (ended after) && column after > 1 then
                case take state of
                    Done word _ ->
                        case RuleWords.meant word of
                            Just hint ->
                                fail "requires, ensures, returns, needs or the body" hint state

                            Nothing ->
                                read

                    Failed _ _ _ ->
                        read

            else
                read

        failed ->
            failed


takesNothing : BindingHead -> Bool
takesNothing head =
    case head of
        Named _ parameters ->
            List.isEmpty parameters

        Destructuring _ ->
            False


isRequires : Located Condition -> Bool
isRequires (At _ condition) =
    case condition of
        Condition asked _ ->
            asked == Requires

        _ ->
            False


isRule : Located Condition -> Bool
isRule (At _ condition) =
    case condition of
        Condition _ _ ->
            True

        _ ->
            False


isNaming : Located Condition -> Bool
isNaming (At _ condition) =
    case condition of
        Returns _ ->
            True

        Naming _ ->
            True

        _ ->
            False


isCondition : State -> Bool
isCondition state =
    is "requires" state || is "ensures" state || is "needs" state || is "returns" state


isClause : Place -> State -> Bool
isClause place state =
    isCondition state || startsNames place state


{-| Whether this is a `let` for the rules: they follow it, where that of a body has an `in`.
-}
startsNames : Place -> State -> Bool
startsNames place state =
    if place.baseline == 1 && is "let" state then
        case letBlock place state of
            Done _ after ->
                goesOnWithRules place after

            Failed _ _ _ ->
                False

    else
        False


goesOnWithRules : Place -> State -> Bool
goesOnWithRules place state =
    isClause place state && column state > place.baseline


{-| None when a keyword stands alone: then it is an ordinary name, and so is everything before it.
-}
conditions : Place -> List (Located Condition) -> State -> Parsed (List (Located Condition))
conditions place found state =
    case take state of
        Done word after ->
            if ended after || column after <= column state then
                Done [] after

            else if word == "needs" && not (listsNames (column state) after) then
                Done [] after

            else if word == "returns" && not (isOnePattern (column state) after) then
                case commaAfterPattern (column state) after of
                    Just comma ->
                        fail "round brackets around the parts" "Write returns ( first, second )." comma

                    Nothing ->
                        Done [] after

            else
                case oneCondition place word state (column state) after of
                    Done next rest ->
                        if column rest > place.baseline && not (ended rest) && isClause place rest then
                            conditions place (next :: found) rest

                        else
                            Done (List.reverse (next :: found)) rest

                    Failed problem range rest ->
                        Failed problem range rest

        Failed problem range after ->
            Failed problem range after


{-| Whether these are names with commas between them, and the next line begins no further in. A function of the project
that is called `needs` can be given a case, as in `needs Water plant`.
-}
listsNames : Int -> State -> Bool
listsNames baseline state =
    case several baseline (nameAt baseline upperName) state of
        Done _ after ->
            ended after || column after <= baseline

        Failed _ _ _ ->
            False


{-| Whether this is a pattern, and the next line begins no further in. A function of the project can be
called `returns`.
-}
isOnePattern : Int -> State -> Bool
isOnePattern baseline state =
    case pattern { deep = 0, baseline = baseline, steps = 0, stops = [] } state of
        Done _ after ->
            ended after || column after <= baseline

        Failed _ _ _ ->
            False


{-| The comma in `returns taken, left`, which can't be anything else in Elm.
-}
commaAfterPattern : Int -> State -> Maybe State
commaAfterPattern baseline state =
    case pattern { deep = 0, baseline = baseline, steps = 0, stops = [] } state of
        Done _ after ->
            if is "," after then
                Just after

            else
                Nothing

        Failed _ _ _ ->
            Nothing


oneCondition : Place -> String -> State -> Int -> State -> Parsed (Located Condition)
oneCondition place word from baseline state =
    if word == "needs" then
        several baseline (nameAt baseline upperName) state |> andThen (Needs >> located from)

    else if word == "returns" then
        pattern { place | baseline = baseline } state |> andThen (Returns >> located from)

    else if word == "let" then
        letBlock place from |> andThen (Naming >> located from)

    else
        expression { place | baseline = baseline } state
            |> andThen
                (\body ->
                    located from
                        (Condition
                            (if word == "requires" then
                                Requires

                             else
                                Ensures
                            )
                            body
                        )
                )



-- THE HEADER AND THE IMPORTS


exposing_ : State -> Parsed (Located Exposing)
exposing_ state =
    skipAt 1 "exposing" state
        |> andThen (\_ -> skipAt 1 "(")
        |> andThen
            (\_ inside ->
                if is ".." inside then
                    skipAt 1 ".." inside |> map (\_ -> ExposeAll)

                else
                    several 1 exposed inside |> map Explicit
            )
        |> andThen (\what after -> skipAt 1 ")" after |> andThen (\_ -> located state what))


exposed : State -> Parsed (Located Exposed)
exposed state =
    indented 1 state |> andThen (\_ -> exposedItem) |> andThen (located state)


exposedItem : State -> Parsed Exposed
exposedItem state =
    if is "(" state then
        skipAt 1 "(" state
            |> andThen (\_ -> operatorName "operator" "Put an operator in parentheses.")
            |> andThen (\name after -> skipAt 1 ")" after |> map (\_ -> ExposedOperator name))

    else if isUpperName state then
        upperName state
            |> andThen
                (\name after ->
                    if is "(" after then
                        skipAt 1 "(" after
                            |> andThen (\_ -> skipAt 1 "..")
                            |> andThen (\_ -> skipAt 1 ")")
                            |> map (\_ -> ExposedType name True)

                    else
                        Done (ExposedType name False) after
                )

    else
        lowerName state |> map ExposedValue


operatorName : String -> String -> State -> Parsed Name
operatorName expected hint state =
    indented 1 state
        |> andThen
            (\_ here ->
                if isOperator here then
                    identifier here

                else
                    fail expected hint here
            )


moduleName : State -> Parsed QualifiedName
moduleName state =
    indented 1 state
        |> andThen
            (\_ here ->
                if isUpperName here then
                    qualified True here

                else
                    fail "module name" "Use an uppercase module name." here
            )


{-| The part of a header that says which kind of module this is.
-}
headerName : State -> Parsed QualifiedName
headerName state =
    if column state /= 1 then
        fail "module header in column 1" "Remove indentation before the module header." state

    else if is "module" state then
        skipAt 1 "module" state |> andThen (\_ -> moduleName)

    else
        take state |> andThen (\_ -> skipAt 1 "module") |> andThen (\_ -> moduleName)


headerRest : State -> String -> QualifiedName -> State -> Parsed (Located Header)
headerRest from prefix name state =
    moduleKind prefix state
        |> andThen (\found after -> exposing_ after |> andThen (\exports -> located from (Header found name exports)))


moduleKind : String -> State -> Parsed ModuleKind
moduleKind prefix state =
    case prefix of
        "effect" ->
            skipAt 1 "where" state
                |> andThen (\_ -> skipAt 1 "{")
                |> andThen (\_ -> several 1 managerEntry)
                |> andThen (\entries after -> skipAt 1 "}" after |> map (\_ -> Effect entries))

        "port" ->
            Done Port state

        "foreign" ->
            Done Foreign state

        _ ->
            Done Ordinary state


managerEntry : State -> Parsed (Located ManagerEntry)
managerEntry state =
    nameAt 1 lowerName state
        |> andThen
            (\name after ->
                skipAt 1 "=" after
                    |> andThen (\_ -> nameAt 1 upperName)
                    |> andThen (\kind -> located state (ManagerEntry name kind))
            )


importDeclaration : State -> Parsed (Located Import)
importDeclaration state =
    take state
        |> andThen (\_ -> moduleName)
        |> andThen
            (\name after ->
                importAlias after
                    |> andThen
                        (\alias_ next ->
                            if is "exposing" next then
                                exposing_ next |> map (\exports -> Import name alias_ (Just exports))

                            else
                                Done (Import name alias_ Nothing) next
                        )
            )
        |> andThen (located state)


foreignImport : State -> Parsed (Located ForeignImport)
foreignImport state =
    let
        target platform after =
            if platform == "dotnet" then
                moduleName after |> map DotnetImport

            else
                indented 1 after
                    |> andThen
                        (\_ here ->
                            if kind here == Text_ then
                                take here |> map (literal >> NativeImport)

                            else
                                fail "C header in quotes" "Give the header name, such as \"math.h\"." here
                        )
    in
    take state
        |> andThen (\_ -> take)
        |> andThen target
        |> andThen (\entry after -> skipAt 1 "as" after |> andThen (\_ -> nameAt 1 upperName) |> map entry)
        |> andThen (located state)


importAlias : State -> Parsed (Maybe Name)
importAlias state =
    if is "as" state then
        skipAt 1 "as" state |> andThen (\_ -> nameAt 1 upperName) |> map Just

    else
        Done Nothing state



-- OTHER DECLARATIONS


top : Place
top =
    { deep = 0, baseline = 1, steps = 0, stops = [] }


{-| A type and then its rules, the last first.
-}
typeDeclaration : Bool -> State -> Parsed (List (Located Declaration))
typeDeclaration inForeign state =
    let
        whole ( made, rules ) after =
            located state made after |> map (\found -> rules ++ [ found ])
    in
    take state
        |> andThen
            (\_ after ->
                if is "alias" after then
                    skipAt 1 "alias" after
                        |> andThen (\_ -> nameAt 1 upperName)
                        |> andThen (\name next -> typeVariables inForeign [] next |> andThen (typeAlias name))

                else
                    nameAt 1 upperName after
                        |> andThen
                            (\name next ->
                                typeVariables inForeign [] next |> andThen (customType inForeign name)
                            )
            )
        |> andThen whole


{-| A rule or a line `deriving` after the type itself isn't read as a part of it, unless the type has a variable of this
name.
-}
untilRule : List Name -> Place
untilRule variables =
    let
        isVariable word =
            List.any (\(At _ name) -> name == word) variables
    in
    top |> until (List.filter (not << isVariable) [ "invariant", "deriving" ])


hasInvariant : List Name -> Bool
hasInvariant variables =
    List.any (\(At _ name) -> name == "invariant") variables


type alias Ruled =
    ( Declaration, List (Located Declaration) )


typeAlias : Name -> List Name -> State -> Parsed Ruled
typeAlias name variables state =
    let
        rules after =
            if hasInvariant variables then
                Done [] after

            else if startsInvariant after && not (List.isEmpty variables) then
                fail "invariant of a type without type variables" "Remove the rule or the type variables." after

            else
                typeRules name [] after

        body found =
            typeExpression (untilRule variables)
                >> map (\kind -> ( TypeAlias name variables kind, found ))
    in
    skipAt 1 "=" state |> andThen (\_ -> rules) |> andThen body


customType : Bool -> Name -> List Name -> State -> Parsed Ruled
customType inForeign name variables state =
    if inForeign && (ended state || column state == 1) then
        Done ( CustomType name variables [], [] ) state

    else if startsInvariant state then
        misplacedRule state

    else if startsDeriving state then
        misplacedDeriving state

    else
        skipAt 1 "=" state
            |> andThen (\_ -> typeRules name [])
            |> andThen
                (\rules ->
                    leadingBar rules
                        >> andThen (\_ -> constructors (untilRule variables) [])
                        >> map (\cases -> ( CustomType name variables cases, rules ))
                )


{-| The first case can have a `|` too, so that adding one before it changes no other line. Below a rule it must, because
it ends the rule.
-}
leadingBar : List (Located Declaration) -> State -> Parsed ()
leadingBar rules state =
    if is "|" state then
        skipAt 1 "|" state |> map (\_ -> ())

    else if not (List.isEmpty rules) then
        fail "| before the first case" "Where a type has rules, begin each of its cases with |, also the first." state

    else
        Done () state


typeRules : Name -> List (Located Declaration) -> State -> Parsed (List (Located Declaration))
typeRules name found state =
    if startsInvariant state then
        case typeRule name state of
            Done rule after ->
                typeRules name (rule :: found) after

            Failed problem range after ->
                Failed problem range after

    else if startsDeriving state then
        case derivingLine name state of
            Done line after ->
                typeRules name (line :: found) after

            Failed problem range after ->
                Failed problem range after

    else
        Done found state


{-| A lower name before one with a capital is no type and no case, so `deriving` stays an ordinary name elsewhere.
-}
startsDeriving : State -> Bool
startsDeriving state =
    is "deriving" state && isUpperName (dropToken state)


derivingLine : Name -> State -> Parsed (Located Declaration)
derivingLine name state =
    skipAt 1 "deriving" state
        |> andThen (\_ -> several 1 (nameAt 1 upperName))
        |> map (Deriving name)
        |> andThen (located state)


typeRule : Name -> State -> Parsed (Located Declaration)
typeRule name state =
    let
        place =
            { top | baseline = column state }
    in
    skipAt 1 "invariant" state
        |> andThen (\_ -> pattern { place | stops = [ "->" ] })
        |> andThen
            (\argument after ->
                skipAt place.baseline "->" after
                    |> andThen (\_ -> expression place)
                    |> map (InvariantDeclaration name argument)
            )
        |> andThen (located state)


typeVariables : Bool -> List Name -> State -> Parsed (List Name)
typeVariables inForeign found state =
    let
        beginsRule =
            startsInvariant state || startsDeriving state
    in
    if isLowerName state && not beginsRule && not (inForeign && column state == 1) then
        case nameAt 1 lowerName state of
            Done name after ->
                typeVariables inForeign (name :: found) after

            Failed problem range after ->
                Failed problem range after

    else
        Done (List.reverse found) state


constructors : Place -> List (Located Constructor) -> State -> Parsed (List (Located Constructor))
constructors place found state =
    case constructor place state of
        Done next after ->
            if is "|" after then
                case skipAt 1 "|" after of
                    Done _ rest ->
                        constructors place (next :: found) rest

                    Failed problem range rest ->
                        Failed problem range rest

            else
                Done (List.reverse (next :: found)) after

        Failed problem range after ->
            Failed problem range after


constructor : Place -> State -> Parsed (Located Constructor)
constructor place state =
    nameAt 1 upperName state
        |> andThen
            (\name after ->
                constructorTypes place [] after |> andThen (\found -> located state (Constructor name found))
            )


constructorTypes : Place -> List (Located TypeSyntax) -> State -> Parsed (List (Located TypeSyntax))
constructorTypes place found state =
    if column state > 1 && startsType state && not (isOneOf (text state) place.stops) then
        case typeAtom place state of
            Done argument after ->
                constructorTypes place (argument :: found) after

            Failed problem range after ->
                Failed problem range after

    else
        Done (List.reverse found) state


infixDeclaration : State -> Parsed (Located Declaration)
infixDeclaration state =
    take state
        |> andThen (\_ -> indented 1)
        |> andThen (\_ -> associativity)
        |> andThen
            (\groups after ->
                precedence after
                    |> andThen
                        (\level next ->
                            skipAt 1 "(" next
                                |> andThen (\_ -> operatorName "operator" "Put an operator symbol in parentheses.")
                                |> andThen (infixTarget groups level)
                        )
            )
        |> andThen (located state)


infixTarget : Associativity -> Int -> Name -> State -> Parsed Declaration
infixTarget groups level name state =
    skipAt 1 ")" state
        |> andThen (\_ -> skipAt 1 "=")
        |> andThen (\_ -> nameAt 1 lowerName)
        |> map (InfixDeclaration groups level name)


associativity : State -> Parsed Associativity
associativity state =
    case text state of
        "left" ->
            take state |> map (\_ -> LeftFirst)

        "right" ->
            take state |> map (\_ -> RightFirst)

        "non" ->
            take state |> map (\_ -> NoneFirst)

        _ ->
            fail "left, right or non" "Choose an operator associativity." state


precedence : State -> Parsed Int
precedence state =
    indented 1 state
        |> andThen
            (\_ here ->
                case ( kind here, String.toList (text here) ) of
                    ( Number, [ digit ] ) ->
                        take here |> map (\_ -> Char.toCode digit - 48)

                    _ ->
                        fail "precedence from 0 to 9" "Use a single digit." here
            )


portDeclaration : State -> Parsed (Located Declaration)
portDeclaration state =
    skip "port" state
        |> andThen (\_ -> nameAt 1 lowerName)
        |> andThen
            (\name after ->
                skipAt 1 ":" after |> andThen (\_ -> typeExpression top) |> map (PortDeclaration name)
            )
        |> andThen (located state)


{-| `invariant` can also be the name of a value or a type variable. Then a `=` or `:` comes before any `->`.
-}
startsInvariant : State -> Bool
startsInvariant ((State tokens _ _ _) as state) =
    is "invariant" state && arrowComesFirst (line state) (List.drop 1 tokens)


arrowComesFirst : Int -> List Token -> Bool
arrowComesFirst from tokens =
    case tokens of
        [] ->
            False

        (Token found word _ onLine at _ _ _) :: rest ->
            if found == End || (onLine /= from && at <= 1) || word == "=" || word == ":" then
                False

            else
                word == "->" || arrowComesFirst from rest


{-| What is declared here: one thing, or a type and its rules, the last first.
-}
declaration : Bool -> Bool -> State -> Parsed (List (Located Declaration))
declaration allowsForeign inForeign state =
    case text state of
        "type" ->
            typeDeclaration inForeign state

        "infix" ->
            if isAssociativity (nextText state) && nextText (dropToken state) /= "=" then
                infixDeclaration state |> map List.singleton

            else
                valueDeclaration allowsForeign top state |> map List.singleton

        "port" ->
            portDeclaration state |> map List.singleton

        _ ->
            if startsInvariant state then
                misplacedRule state

            else
                valueDeclaration allowsForeign top state |> map List.singleton


misplacedRule : State -> Parsed value
misplacedRule =
    fail "invariant inside its type"
        "Write the rule on a line of its own right below the = of the type."


misplacedDeriving : State -> Parsed value
misplacedDeriving =
    fail "deriving inside its type"
        ("Write this line right below the = of the type. "
            ++ "A type with cases then begins each of them with |, also the first."
        )



-- GOING ON AFTER A MISTAKE


{-| Where each bracket and each `let` ends, by the offset where it starts. Only a text with a mistake needs this.
-}
type alias Closers =
    { brackets : Dict Int Int, lets : Dict Int Int }


closers : List Token -> Closers
closers tokens =
    findClosers tokens [] [] { brackets = Dict.empty, lets = Dict.empty }


findClosers : List Token -> List ( String, Int ) -> List Int -> Closers -> Closers
findClosers tokens brackets lets found =
    case tokens of
        [] ->
            found

        (Token _ word offset _ _ _ _ _) :: rest ->
            case ( word, lets ) of
                ( "let", _ ) ->
                    findClosers rest brackets (offset :: lets) found

                ( "in", open :: outer ) ->
                    findClosers rest brackets outer { found | lets = Dict.insert open offset found.lets }

                _ ->
                    case ( closing word, brackets ) of
                        ( Just close, _ ) ->
                            findClosers rest (( close, offset ) :: brackets) lets found

                        ( Nothing, ( close, open ) :: outer ) ->
                            if word == close then
                                findClosers rest
                                    outer
                                    lets
                                    { found | brackets = Dict.insert open offset found.brackets }

                            else
                                findClosers rest brackets lets found

                        _ ->
                            findClosers rest brackets lets found


closing : String -> Maybe String
closing word =
    case word of
        "(" ->
            Just ")"

        "[" ->
            Just "]"

        "{" ->
            Just "}"

        _ ->
            Nothing


offsetOf : State -> Int
offsetOf state =
    case start state of
        Range offset _ _ _ _ _ ->
            offset


{-| The tokens of a declaration up to where reading stopped.
-}
tokensUntil : Int -> List Token -> List Token -> List Token
tokensUntil offset found tokens =
    case tokens of
        ((Token word _ from _ _ _ _ _) as token) :: rest ->
            if from >= offset || word == End then
                List.reverse found

            else
                tokensUntil offset (token :: found) rest

        [] ->
            List.reverse found


{-| Where the next declaration starts. Neither a branch that isn't indented nor what a damaged `let` defines is taken
for one, and a bracket without an end does not hide the rest.
-}
recover : Closers -> State -> State -> State
recover ends first stopped =
    let
        read =
            tokensOf first |> tokensUntil (offsetOf stopped) []

        groupEnd =
            read |> List.foldl (\token most -> max most (closerOf ends.brackets token)) -1

        open =
            read |> List.foldl openLets []

        lets =
            case List.reverse open of
                outermost :: _ ->
                    if (Dict.get outermost ends.lets |> Maybe.withDefault -1) >= offsetOf stopped then
                        List.length open

                    else
                        0

                [] ->
                    0

        infixLine =
            if is "infix" first && isAssociativity (text stopped) && nextIsNumber stopped then
                line stopped

            else
                -1
    in
    findDeclaration { from = line first, groupEnd = groupEnd, infixLine = infixLine }
        lets
        (if offsetOf stopped <= offsetOf first && not (ended stopped) then
            dropToken stopped

         else
            stopped
        )


tokensOf : State -> List Token
tokensOf (State tokens _ _ _) =
    tokens


closerOf : Dict Int Int -> Token -> Int
closerOf ends (Token _ _ offset _ _ _ _ _) =
    Dict.get offset ends |> Maybe.withDefault -1


openLets : Token -> List Int -> List Int
openLets (Token _ word offset _ _ _ _ _) open =
    if word == "let" then
        offset :: open

    else if word == "in" then
        List.drop 1 open

    else
        open


isAssociativity : String -> Bool
isAssociativity word =
    word == "left" || word == "right" || word == "non"


nextIsNumber : State -> Bool
nextIsNumber state =
    case tokensOf state of
        _ :: (Token Number _ _ _ _ _ _ _) :: _ ->
            True

        _ ->
            False


dropToken : State -> State
dropToken ((State tokens _ _ _) as state) =
    case tokens of
        (Token _ _ _ _ _ d e f) :: rest ->
            State rest d e f

        [] ->
            state


type alias Search =
    { from : Int, groupEnd : Int, infixLine : Int }


findDeclaration : Search -> Int -> State -> State
findDeclaration search lets state =
    if ended state then
        state

    else if
        (column state == 1)
            && (line state > search.from)
            && (lets == 0)
            && (offsetOf state > search.groupEnd)
            && (line state /= search.infixLine)
            && startsDeclaration state
    then
        state

    else
        findDeclaration search
            (if is "in" state then
                max 0 (lets - 1)

             else if is "let" state && lets > 0 then
                lets + 1

             else
                lets
            )
            (dropToken state)


startsDeclaration : State -> Bool
startsDeclaration state =
    case text state of
        "type" ->
            True

        "port" ->
            True

        "infix" ->
            True

        "import" ->
            True

        _ ->
            isLowerName state && not (arrowComesBeforeDefinition (line state) (tokensOf state))


arrowComesBeforeDefinition : Int -> List Token -> Bool
arrowComesBeforeDefinition from tokens =
    case tokens of
        (Token _ word _ onLine _ _ _ _) :: rest ->
            if onLine /= from || word == "=" || word == ":" then
                False

            else
                word == "->" || arrowComesBeforeDefinition from rest

        [] ->
            False


{-| What the tokens that were skipped would have defined, as far as their first few words prove it.
-}
describe : Int -> State -> State -> Damage
describe errorIndex first after =
    let
        nothing =
            { range = damagedRange first after
            , errorIndex = errorIndex
            , values = []
            , types = []
            , operators = []
            , unknownBindings = False
            , unknownCases = False
            , imports = False
            }

        found =
            if column first /= 1 then
                { nothing | unknownBindings = True }

            else
                describeWords nothing (tokensOf first)

        hidesMore =
            tokensOf first
                |> tokensUntil (offsetOf after) []
                |> List.drop 1
                |> List.any (\(Token _ _ _ onLine at _ _ _) -> at == 1 && onLine > line first)
    in
    if hidesMore then
        { found | unknownBindings = True }

    else
        found


damagedRange : State -> State -> Range
damagedRange first (State _ d e f) =
    case start first of
        Range a b c g h i ->
            if ended first then
                Range a b c g h i

            else
                Range a b c d e f


describeWords : Damage -> List Token -> Damage
describeWords nothing tokens =
    case tokens of
        (Token _ "import" _ _ _ _ _ _) :: _ ->
            { nothing | imports = True }

        (Token _ "type" _ _ _ _ _ _) :: (Token _ "alias" _ _ _ _ _ _) :: (Token UpperName name _ _ _ _ _ _) :: _ ->
            { nothing | types = [ name ], values = [ name ] }

        (Token _ "type" _ _ _ _ _ _) :: (Token UpperName name _ _ _ _ _ _) :: _ ->
            { nothing | types = [ name ], unknownCases = True }

        (Token _ "infix" _ _ _ _ _ _) :: _ :: _ :: (Token _ "(" _ _ _ _ _ _) :: rest ->
            case rest of
                (Token Operator name _ _ _ _ _ _) :: _ ->
                    { nothing | operators = [ name ] }

                _ ->
                    describeValue nothing "infix"

        (Token _ "port" _ _ _ _ _ _) :: (Token LowerName name _ _ _ _ _ _) :: _ ->
            describeValue nothing name

        (Token LowerName name _ _ _ _ _ _) :: _ ->
            describeValue nothing name

        _ ->
            { nothing | unknownBindings = True }


describeValue : Damage -> String -> Damage
describeValue nothing name =
    if isKeyword name then
        { nothing | unknownBindings = True }

    else
        { nothing | values = [ name ] }



-- A WHOLE MODULE


{-| What was read so far, the last first.
-}
type alias Progress =
    { header : Maybe (Located Header)
    , inForeign : Bool
    , allowsForeign : Bool
    , allowsImports : Bool
    , imports : List (Located Import)
    , foreignImports : List (Located ForeignImport)
    , declarations : List (Located Declaration)
    , errors : List Error
    , damage : List Damage
    , closers : Maybe Closers
    }


parse : String -> Report
parse =
    parseWith True


{-| `dotnet`, `native` and `pure` are ordinary names in an application. When it has no such names, a line for a platform
is read as one all the same, so that a single error says that it belongs in a library.
-}
parseApplication : String -> Report
parseApplication source =
    let
        ordinary =
            parseWith False source
    in
    if String.contains "dotnet" source && not (mayDefineDotnet ordinary) then
        parse source

    else
        ordinary


mayDefineDotnet : Report -> Bool
mayDefineDotnet { imports, declarations } =
    let
        exposesIt (At _ (Import _ _ names)) =
            case names of
                Just (At _ ExposeAll) ->
                    True

                Just (At _ (Explicit some)) ->
                    List.any exposesDotnet some

                Nothing ->
                    False

        exposesDotnet (At _ one) =
            case one of
                ExposedValue (At _ name) ->
                    name == "dotnet"

                _ ->
                    False

        definesIt (At _ one) =
            case one of
                ValueDeclaration (Named (At _ name) _) _ ->
                    name == "dotnet"

                ConditionedValue (Named (At _ name) _) _ _ ->
                    name == "dotnet"

                _ ->
                    False
    in
    List.any exposesIt imports || List.any definesIt declarations


parseWith : Bool -> String -> Report
parseWith allowsForeign source =
    let
        ( tokens, comments ) =
            Lexing.scan source

        -- Before the first token, no line is a continuation of another.
        first =
            State tokens -1 1000000000 0
    in
    readHeader allowsForeign tokens first |> readDeclarations tokens comments


readHeader : Bool -> List Token -> State -> ( Progress, State )
readHeader allowsForeign tokens state =
    let
        nothing =
            { header = Nothing
            , inForeign = False
            , allowsForeign = allowsForeign
            , allowsImports = True
            , imports = []
            , foreignImports = []
            , declarations = []
            , errors = []
            , damage = []
            , closers = Nothing
            }

        prefix =
            text state

        hasPrefix =
            prefix == "port" || prefix == "effect" || prefix == "foreign"
    in
    if prefix == "module" || (hasPrefix && nextText state == "module") then
        case headerName state of
            Done name after ->
                let
                    named =
                        { nothing | inForeign = prefix == "foreign" }
                in
                case headerRest state prefix name after of
                    Done header rest ->
                        ( { named | header = Just header }, rest )

                    Failed problem range stopped ->
                        goOn tokens named state problem range stopped

            Failed problem range stopped ->
                goOn tokens nothing state problem range stopped

    else
        let
            origin =
                Range 0 1 1 0 1 1

            header =
                Header Ordinary (At origin [ "Main" ]) (At origin ExposeAll)
        in
        ( { nothing | header = Just (At origin header) }, state )


goOn : List Token -> Progress -> State -> Problem -> Range -> State -> ( Progress, State )
goOn tokens progress first problem range stopped =
    let
        ends =
            progress.closers |> Maybe.withDefault (closers tokens)

        after =
            recover ends first stopped
    in
    ( { progress
        | errors = { problem = problem, range = range } :: progress.errors
        , damage = describe (List.length progress.errors) first after :: progress.damage
        , closers = Just ends
      }
    , after
    )


readDeclarations : List Token -> List Comment -> ( Progress, State ) -> Report
readDeclarations tokens comments ( progress, state ) =
    if ended state then
        report tokens comments progress state

    else if column state /= 1 then
        case
            if startsInvariant state then
                misplacedRule state

            else if startsDeriving state then
                misplacedDeriving state

            else
                fail "declaration in column 1"
                    "Align top-level declarations at column 1; indent continuation lines."
                    state
        of
            Failed problem range stopped ->
                goOn tokens progress state problem range stopped |> readDeclarations tokens comments

            Done () _ ->
                report tokens comments progress state

    else if progress.allowsImports && is "import" state then
        readImport tokens comments progress state

    else
        case declaration progress.allowsForeign progress.inForeign state of
            Done found after ->
                readDeclarations tokens
                    comments
                    ( { progress | allowsImports = False, declarations = found ++ progress.declarations }, after )

            Failed problem range stopped ->
                goOn tokens { progress | allowsImports = False } state problem range stopped
                    |> readDeclarations tokens comments


readImport : List Token -> List Comment -> Progress -> State -> Report
readImport tokens comments progress state =
    if List.member (nextText state) [ "dotnet", "native" ] then
        case foreignImport state of
            Done found after ->
                readDeclarations tokens
                    comments
                    ( { progress | foreignImports = found :: progress.foreignImports }, after )

            Failed problem range stopped ->
                goOn tokens progress state problem range stopped |> readDeclarations tokens comments

    else
        case importDeclaration state of
            Done found after ->
                readDeclarations tokens comments ( { progress | imports = found :: progress.imports }, after )

            Failed problem range stopped ->
                goOn tokens progress state problem range stopped |> readDeclarations tokens comments


report : List Token -> List Comment -> Progress -> State -> Report
report tokens comments progress state =
    let
        finished =
            if List.isEmpty progress.errors && List.isEmpty progress.declarations && not progress.inForeign then
                case fail "declaration" "Add a type or a value. A module cannot be empty." state of
                    Failed problem range stopped ->
                        goOn tokens progress state problem range stopped |> Tuple.first

                    Done () _ ->
                        progress

            else
                progress
    in
    { header = finished.header
    , imports = List.reverse finished.imports
    , foreignImports = List.reverse finished.foreignImports
    , declarations = List.reverse finished.declarations
    , comments = comments
    , end = start state
    , errors = List.reverse finished.errors
    , damage = List.reverse finished.damage
    }
