module Changes exposing (Change, Edit, declarationChildren, edit, expressionChildren, lines, possible)

{-| Every small change that could be made in the project's modules, as source edits.
-}

import Dict exposing (Dict)
import Fingerprint exposing (fingerprint)
import Numbers
import Parsing
import Printing
import Set exposing (Set)
import Syntax exposing (..)


{-| What could be put at a place. Its text is not here yet: a large program has many thousands of changes, and few are
tried.
-}
type alias Change =
    { kind : String
    , range : Range
    , part : String
    , context : Context
    , replacement : Located Expression
    }


type alias Edit =
    { before : String
    , after : String
    , changed : String
    }


type alias Env =
    { source : String
    , originals : Dict ( Int, Int ) (Located Expression)
    }


type Context
    = Free
    | OperandSlot
    | TermSlot


lines : List ( String, String ) -> String
lines files =
    let
        ofFile ( path, source ) =
            case readable source of
                Just env ->
                    possible path source |> List.filterMap (told env) |> unique

                Nothing ->
                    []

        -- The whole file with the change in it is left out, for there can be thousands of changes.
        told env change =
            editIn env change
                |> Maybe.map (\{ before, after } -> ( change, { before = before, after = after } ))
    in
    files
        |> List.concatMap ofFile
        |> List.map lineOf
        |> String.concat


lineOf : ( Change, { before : String, after : String } ) -> String
lineOf ( change, { before, after } ) =
    let
        (Range start line column finish _ _) =
            change.range
    in
    [ change.kind
    , String.fromInt start
    , String.fromInt line
    , String.fromInt column
    , String.fromInt finish
    , change.part
    , escaped before
    , escaped after
    ]
        |> String.join "\t"
        |> (\text -> text ++ "\n")


{-| Every change that a module may get, in the order of the module. Some give the same text, or one that is no Elm.
-}
possible : String -> String -> List Change
possible path source =
    let
        report =
            Parsing.parse source
    in
    if List.isEmpty report.errors then
        report.declarations |> List.concatMap (declarationChanges path source)

    else
        []


readable : String -> Maybe Env
readable source =
    let
        report =
            Parsing.parse source
    in
    if List.isEmpty report.errors then
        Just { source = source, originals = originalsOf report.declarations }

    else
        Nothing


{-| The text of a change of this module, or nothing when the module can't be read with it.
-}
edit : String -> Change -> Maybe Edit
edit source change =
    readable source |> Maybe.andThen (\env -> editIn env change)


editIn : Env -> Change -> Maybe Edit
editIn env { range, context, replacement } =
    let
        with after =
            { before = sourceSlice env range, after = after, changed = splice env range after }

        isValid { changed } =
            List.isEmpty (Parsing.parse changed).errors

        first =
            with (renderLocated env context replacement)
    in
    if isValid first then
        Just first

    else
        with (Printing.printExpression replacement) |> whenValid isValid


whenValid : (value -> Bool) -> value -> Maybe value
whenValid isValid value =
    if isValid value then
        Just value

    else
        Nothing


escaped : String -> String
escaped text =
    text
        |> String.replace "\\" "\\\\"
        |> String.replace "\t" "\\t"
        |> String.replace "\n" "\\n"
        |> String.replace "\u{000D}" "\\r"


unique :
    List ( Change, { before : String, after : String } )
    -> List ( Change, { before : String, after : String } )
unique changes =
    let
        step (( { range }, { after } ) as change) ( seen, kept ) =
            let
                (Range start _ _ finish _ _) =
                    range

                key =
                    ( start, finish, after )
            in
            if Set.member key seen then
                ( seen, kept )

            else
                ( Set.insert key seen, change :: kept )
    in
    changes
        |> List.foldl step ( Set.empty, [] )
        |> Tuple.second
        |> List.reverse


rangeOf : Located item -> Range
rangeOf (At range _) =
    range


content : Located item -> item
content (At _ found) =
    found



-- THE EXPRESSIONS A CHANGE CAN BE IN


originalsOf : List (Located Declaration) -> Dict ( Int, Int ) (Located Expression)
originalsOf declarations =
    declarations
        |> List.foldl
            (\declaration found -> declarationOriginals declaration found)
            Dict.empty


declarationOriginals :
    Located Declaration
    -> Dict ( Int, Int ) (Located Expression)
    -> Dict ( Int, Int ) (Located Expression)
declarationOriginals declaration found =
    let
        visit =
            expressionOriginals
    in
    case content declaration of
        ValueDeclaration _ body ->
            visit body found

        ConditionedValue _ conditions body ->
            conditions
                |> List.foldl
                    (\condition inner ->
                        case content condition of
                            Condition _ expression ->
                                visit expression inner

                            Naming declarations ->
                                declarations |> List.foldl declarationOriginals inner

                            _ ->
                                inner
                    )
                    (visit body found)

        ForeignValue _ _ ->
            found

        InvariantDeclaration _ _ body ->
            visit body found

        Deriving _ _ ->
            found

        TypeAnnotation _ _ ->
            found

        TypeAlias _ _ _ ->
            found

        CustomType _ _ _ ->
            found

        PortDeclaration _ _ ->
            found

        InfixDeclaration _ _ _ _ ->
            found


expressionOriginals :
    Located Expression
    -> Dict ( Int, Int ) (Located Expression)
    -> Dict ( Int, Int ) (Located Expression)
expressionOriginals expression found =
    let
        withChildren =
            expressionChildren expression
                |> List.foldl (\child inner -> expressionOriginals child inner) found
    in
    Dict.insert (offsetsOf (rangeOf expression)) expression withChildren


expressionChildren : Located Expression -> List (Located Expression)
expressionChildren expression =
    case content expression of
        Reference _ ->
            []

        NumberLiteral _ ->
            []

        StringLiteral _ ->
            []

        TextWith parts ->
            parts

        CharacterLiteral _ ->
            []

        UnitExpression ->
            []

        Accessor _ ->
            []

        OperatorFunction _ ->
            []

        TupleExpression items ->
            items

        ListExpression items ->
            items

        RecordExpression fields ->
            fields |> List.map fieldExpression

        RecordUpdate _ fields ->
            fields |> List.map fieldExpression

        FieldAccess record _ ->
            [ record ]

        Application head arguments ->
            head :: arguments

        OperatorChain first rest ->
            first
                :: (rest
                        |> List.filterMap
                            (\operation ->
                                case operation of
                                    Operation _ operand ->
                                        Just operand
                            )
                   )

        Negation value ->
            [ value ]

        IfExpression condition whenTrue whenFalse ->
            [ condition, whenTrue, whenFalse ]

        Lambda _ body ->
            [ body ]

        LetExpression declarations body ->
            List.concatMap declarationChildren declarations ++ [ body ]

        CaseExpression subject branches ->
            subject :: List.map branchBody branches

        DoExpression steps last ->
            List.concatMap stepChildren steps ++ [ last ]


stepChildren : Located DoStep -> List (Located Expression)
stepChildren step =
    case content step of
        NamedStep _ value ->
            [ value ]

        PlainStep value ->
            [ value ]

        LetStep declarations ->
            List.concatMap declarationChildren declarations


declarationChildren : Located Declaration -> List (Located Expression)
declarationChildren declaration =
    case content declaration of
        ValueDeclaration _ body ->
            [ body ]

        ConditionedValue _ conditions body ->
            (conditions
                |> List.concatMap
                    (\condition ->
                        case content condition of
                            Condition _ expression ->
                                [ expression ]

                            Naming declarations ->
                                declarations |> List.concatMap declarationChildren

                            _ ->
                                []
                    )
            )
                ++ [ body ]

        ForeignValue _ _ ->
            []

        InvariantDeclaration _ _ body ->
            [ body ]

        Deriving _ _ ->
            []

        TypeAnnotation _ _ ->
            []

        TypeAlias _ _ _ ->
            []

        CustomType _ _ _ ->
            []

        PortDeclaration _ _ ->
            []

        InfixDeclaration _ _ _ _ ->
            []


offsetsOf : Range -> ( Int, Int )
offsetsOf (Range start _ _ finish _ _) =
    ( start, finish )



-- VISITING IN THE SAME ORDER AS THE F# COMPILER


declarationChanges : String -> String -> Located Declaration -> List Change
declarationChanges path source declaration =
    let
        range =
            rangeOf declaration

        (Range start _ _ finish _ _) =
            range

        part =
            fingerprint (path ++ "\n" ++ String.slice start finish source)
    in
    case content declaration of
        ValueDeclaration _ body ->
            visitChanges part Free body

        ConditionedValue _ conditions body ->
            let
                inConditions =
                    conditions
                        |> List.concatMap
                            (\condition ->
                                case content condition of
                                    Condition _ expression ->
                                        visitChanges part Free expression

                                    Naming declarations ->
                                        declarations
                                            |> List.concatMap declarationChildren
                                            |> List.concatMap (visitChanges part Free)

                                    _ ->
                                        []
                            )
            in
            inConditions ++ visitChanges part Free body

        ForeignValue _ _ ->
            []

        InvariantDeclaration _ _ body ->
            visitChanges part Free body

        Deriving _ _ ->
            []

        TypeAnnotation _ _ ->
            []

        TypeAlias _ _ _ ->
            []

        CustomType _ _ _ ->
            []

        PortDeclaration _ _ ->
            []

        InfixDeclaration _ _ _ _ ->
            []


visitChanges : String -> Context -> Located Expression -> List Change
visitChanges part context expression =
    let
        before =
            changesAt part context expression

        children =
            childChanges part expression
    in
    children ++ before


childChanges : String -> Located Expression -> List Change
childChanges part expression =
    expressionChildContexts expression
        |> List.concatMap
            (\( context, child ) -> visitChanges part context child)


expressionChildContexts : Located Expression -> List ( Context, Located Expression )
expressionChildContexts expression =
    case content expression of
        Reference _ ->
            []

        NumberLiteral _ ->
            []

        StringLiteral _ ->
            []

        TextWith parts ->
            parts |> List.map (\part -> ( Free, part ))

        CharacterLiteral _ ->
            []

        UnitExpression ->
            []

        Accessor _ ->
            []

        OperatorFunction _ ->
            []

        TupleExpression items ->
            items |> List.map (\item -> ( Free, item ))

        ListExpression items ->
            items |> List.map (\item -> ( Free, item ))

        RecordExpression fields ->
            fields |> List.concatMap recordFieldContexts

        RecordUpdate _ fields ->
            fields |> List.concatMap recordFieldContexts

        FieldAccess record _ ->
            [ ( TermSlot, record ) ]

        Application head arguments ->
            ( TermSlot, head ) :: (arguments |> List.map (\argument -> ( TermSlot, argument )))

        OperatorChain first rest ->
            ( OperandSlot, first )
                :: (rest
                        |> List.filterMap
                            (\operation ->
                                case operation of
                                    Operation _ operand ->
                                        Just ( OperandSlot, operand )
                            )
                   )

        Negation value ->
            [ ( TermSlot, value ) ]

        IfExpression condition whenTrue whenFalse ->
            [ ( Free, condition ), ( Free, whenTrue ), ( Free, whenFalse ) ]

        Lambda _ body ->
            [ ( Free, body ) ]

        LetExpression declarations body ->
            (declarations |> List.concatMap declarationContexts) ++ [ ( Free, body ) ]

        CaseExpression subject branches ->
            ( Free, subject )
                :: (branches
                        |> List.map (\branch -> ( Free, branchBody branch ))
                   )

        DoExpression _ _ ->
            expressionChildren expression |> List.map (\child -> ( Free, child ))


recordFieldContexts : Located RecordField -> List ( Context, Located Expression )
recordFieldContexts field =
    case content field of
        RecordField _ value ->
            [ ( Free, value ) ]


declarationContexts : Located Declaration -> List ( Context, Located Expression )
declarationContexts declaration =
    declarationChildren declaration |> List.map (\child -> ( Free, child ))


changesAt : String -> Context -> Located Expression -> List Change
changesAt part context expression =
    let
        one ( kind, replacement ) =
            { kind = kind
            , range = rangeOf expression
            , part = part
            , context = context
            , replacement = replacement
            }
    in
    changesOf expression |> List.map one


splice : Env -> Range -> String -> String
splice env (Range start _ _ finish _ _) replacement =
    String.left start env.source ++ replacement ++ String.dropLeft finish env.source


sourceSlice : Env -> Range -> String
sourceSlice env (Range start _ _ finish _ _) =
    String.slice start finish env.source


changesOf : Located Expression -> List ( String, Located Expression )
changesOf expression =
    operatorChanges expression
        ++ literalBounds expression
        ++ branchChanges expression
        ++ argumentSwaps expression
        ++ caseChanges expression
        ++ fieldChanges expression


comparisons : List String
comparisons =
    [ "<", "<=", ">", ">=", "==", "/=" ]


atIndex : Int -> List item -> Maybe item
atIndex index items =
    List.head (List.drop index items)


operatorChanges : Located Expression -> List ( String, Located Expression )
operatorChanges expression =
    case content expression of
        OperatorChain first rest ->
            let
                each =
                    List.length rest
                        |> (\count ->
                                if count == 0 then
                                    []

                                else
                                    List.range 0 (count - 1)
                                        |> List.concatMap
                                            (\index ->
                                                operatorSwaps expression first rest index
                                                    ++ operatorDrops expression first rest index
                                            )
                           )

                extra =
                    case rest of
                        [ Operation operatorName _ ] ->
                            if List.member (content operatorName) comparisons then
                                [ ( "add-conjunct"
                                  , At (rangeOf expression)
                                        (OperatorChain expression
                                            [ Operation (At (rangeOf operatorName) "&&")
                                                (At (rangeOf expression)
                                                    (Reference (At (rangeOf expression) [ "False" ]))
                                                )
                                            ]
                                        )
                                  )
                                ]

                            else
                                []

                        _ ->
                            []
            in
            each ++ extra

        _ ->
            []


operatorSwaps : Located Expression -> Located Expression -> List Operation -> Int -> List ( String, Located Expression )
operatorSwaps expression first rest index =
    case atIndex index rest of
        Nothing ->
            []

        Just (Operation operatorName operand) ->
            let
                ( kind, alternatives ) =
                    alternativesOf (content operatorName)
            in
            alternatives
                |> List.map
                    (\alternative ->
                        let
                            swapped =
                                rest
                                    |> List.indexedMap
                                        (\position operation ->
                                            if position == index then
                                                Operation (At (rangeOf operatorName) alternative) operand

                                            else
                                                operation
                                        )
                        in
                        ( kind
                        , At (rangeOf expression) (OperatorChain first swapped)
                        )
                    )


alternativesOf : String -> ( String, List String )
alternativesOf operator =
    if operator == "&&" then
        ( "boolean-swap", [ "||" ] )

    else if operator == "||" then
        ( "boolean-swap", [ "&&" ] )

    else if operator == "+" then
        ( "arithmetic-swap", [ "-" ] )

    else if operator == "-" then
        ( "arithmetic-swap", [ "+" ] )

    else if List.member operator comparisons then
        ( "comparison", comparisons |> List.filter (\other -> other /= operator) )

    else
        ( "", [] )


operatorDrops : Located Expression -> Located Expression -> List Operation -> Int -> List ( String, Located Expression )
operatorDrops expression first rest index =
    case atIndex index rest of
        Nothing ->
            []

        Just (Operation operatorName operand) ->
            case content operatorName of
                "&&" ->
                    let
                        left =
                            if index == 0 then
                                first

                            else
                                At (rangeOf expression) (OperatorChain first (List.take index rest))

                        right =
                            if index == List.length rest - 1 then
                                operand

                            else
                                At (rangeOf expression) (OperatorChain operand (List.drop (index + 1) rest))
                    in
                    [ ( "drop-conjunct", left )
                    , ( "drop-conjunct", right )
                    ]

                "+" ->
                    arithmeticBounds expression operatorName operand

                "-" ->
                    arithmeticBounds expression operatorName operand

                _ ->
                    []


arithmeticBounds : Located Expression -> Name -> Located Expression -> List ( String, Located Expression )
arithmeticBounds expression operatorName operand =
    let
        bound difference =
            ( "arithmetic-bound"
            , At (rangeOf expression)
                (OperatorChain expression
                    [ Operation (At (rangeOf operatorName) "+")
                        (At (rangeOf operand) (NumberLiteral difference))
                    ]
                )
            )
    in
    [ bound "-1", bound "1" ]


literalBounds : Located Expression -> List ( String, Located Expression )
literalBounds expression =
    case content expression of
        NumberLiteral written ->
            if Numbers.isWhole written then
                let
                    value =
                        Numbers.decimal written
                in
                [ ( "literal-bound", At (rangeOf expression) (NumberLiteral (minusOne value)) )
                , ( "literal-bound", At (rangeOf expression) (NumberLiteral (plusOne value)) )
                ]

            else
                []

        _ ->
            []


minusOne : String -> String
minusOne digits =
    if digits == "0" then
        "-1"

    else
        digits
            |> String.toList
            |> List.reverse
            |> decrementDigits
            |> List.reverse
            |> String.fromList
            |> dropLeadingZeros


decrementDigits : List Char -> List Char
decrementDigits digits =
    case digits of
        [] ->
            []

        digit :: rest ->
            let
                value =
                    Char.toCode digit - 48 - 1
            in
            if value < 0 then
                '9' :: decrementDigits rest

            else
                Char.fromCode (48 + value) :: rest


plusOne : String -> String
plusOne digits =
    digits
        |> String.toList
        |> List.reverse
        |> incrementDigits
        |> List.reverse
        |> String.fromList


incrementDigits : List Char -> List Char
incrementDigits digits =
    case digits of
        [] ->
            [ '1' ]

        digit :: rest ->
            let
                value =
                    Char.toCode digit - 48 + 1
            in
            if value == 10 then
                '0' :: incrementDigits rest

            else
                Char.fromCode (48 + value) :: rest


dropLeadingZeros : String -> String
dropLeadingZeros digits =
    case String.uncons digits of
        Just ( '0', rest ) ->
            if rest == "" then
                "0"

            else
                dropLeadingZeros rest

        Just _ ->
            digits

        Nothing ->
            "0"


branchChanges : Located Expression -> List ( String, Located Expression )
branchChanges expression =
    case content expression of
        IfExpression condition whenTrue whenFalse ->
            [ ( "branch-swap", At (rangeOf expression) (IfExpression condition whenFalse whenTrue) )
            , ( "remove-guard", whenTrue )
            ]

        _ ->
            []


pairs : Int -> List ( Int, Int )
pairs count =
    List.range 0 (count - 1)
        |> List.concatMap
            (\first ->
                List.range 0 (count - 1)
                    |> List.filterMap
                        (\second ->
                            if first /= second then
                                Just ( first, second )

                            else
                                Nothing
                        )
            )


swappedItems : List item -> Int -> Int -> List item
swappedItems items first second =
    items
        |> List.indexedMap
            (\index item ->
                if index == first then
                    atIndex second items |> Maybe.withDefault item

                else if index == second then
                    atIndex first items |> Maybe.withDefault item

                else
                    item
            )


argumentSwaps : Located Expression -> List ( String, Located Expression )
argumentSwaps expression =
    case content expression of
        Application head arguments ->
            pairs (List.length arguments)
                |> List.filter (\( first, second ) -> first < second)
                |> List.map
                    (\pair ->
                        case pair of
                            ( first, second ) ->
                                ( "argument-swap"
                                , At (rangeOf expression) (Application head (swappedItems arguments first second))
                                )
                    )

        _ ->
            []


handlesFailure : Located CaseBranch -> Bool
handlesFailure branch =
    case content branch of
        CaseBranch pattern _ ->
            case content pattern of
                ConstructorPattern name _ ->
                    name
                        |> content
                        |> List.reverse
                        |> List.head
                        |> Maybe.map (\last -> last == "Nothing" || last == "Err")
                        |> Maybe.withDefault False

                VariablePattern _ ->
                    False

                WildcardPattern ->
                    False

                NumberPattern _ ->
                    False

                StringPattern _ ->
                    False

                CharacterPattern _ ->
                    False

                UnitPattern ->
                    False

                TuplePattern _ ->
                    False

                ListPattern _ ->
                    False

                RecordPattern _ ->
                    False

                ConsPattern _ _ ->
                    False

                AliasPattern _ _ ->
                    False


branchBody : Located CaseBranch -> Located Expression
branchBody branch =
    case content branch of
        CaseBranch _ body ->
            body


replaceBranchBody : Located CaseBranch -> Located Expression -> Located CaseBranch
replaceBranchBody branch newBody =
    case content branch of
        CaseBranch pattern _ ->
            At (rangeOf branch) (CaseBranch pattern newBody)


caseChanges : Located Expression -> List ( String, Located Expression )
caseChanges expression =
    case content expression of
        CaseExpression subject branches ->
            let
                results =
                    pairs (List.length branches)
                        |> List.map
                            (\pair ->
                                case pair of
                                    ( index, other ) ->
                                        let
                                            otherBody =
                                                atIndex other branches
                                                    |> Maybe.map branchBody
                                                    |> Maybe.withDefault
                                                        (atIndex index branches
                                                            |> Maybe.map branchBody
                                                            |> Maybe.withDefault
                                                                (At (rangeOf expression) UnitExpression)
                                                        )

                                            replaced =
                                                branches
                                                    |> List.indexedMap
                                                        (\position branch ->
                                                            if position == index then
                                                                replaceBranchBody branch otherBody

                                                            else
                                                                branch
                                                        )
                                        in
                                        ( "case-result"
                                        , At (rangeOf expression) (CaseExpression subject replaced)
                                        )
                            )

                removed =
                    if List.any handlesFailure branches then
                        branches |> List.map (\branch -> ( "remove-error-check", branchBody branch ))

                    else
                        []
            in
            results ++ removed

        _ ->
            []


fieldExpression : Located RecordField -> Located Expression
fieldExpression field =
    case content field of
        RecordField _ value ->
            value


replaceFieldExpression : Located RecordField -> Located Expression -> Located RecordField
replaceFieldExpression field expression =
    case content field of
        RecordField name _ ->
            At (rangeOf field) (RecordField name expression)


fieldChanges : Located Expression -> List ( String, Located Expression )
fieldChanges expression =
    case content expression of
        RecordUpdate name fields ->
            pairs (List.length fields)
                |> List.map
                    (\pair ->
                        case pair of
                            ( index, other ) ->
                                let
                                    otherValue =
                                        atIndex other fields
                                            |> Maybe.map fieldExpression
                                            |> Maybe.withDefault
                                                (atIndex index fields
                                                    |> Maybe.map fieldExpression
                                                    |> Maybe.withDefault (At (rangeOf expression) UnitExpression)
                                                )

                                    replaced =
                                        fields
                                            |> List.indexedMap
                                                (\position field ->
                                                    if position == index then
                                                        replaceFieldExpression field otherValue

                                                    else
                                                        field
                                                )
                                in
                                ( "record-field"
                                , At (rangeOf expression) (RecordUpdate name replaced)
                                )
                    )

        _ ->
            []



-- WRITING ONLY WHAT IS NEW


renderLocated : Env -> Context -> Located Expression -> String
renderLocated env context expression =
    let
        isSource =
            unchanged env expression

        text =
            if isSource then
                sourceSlice env (rangeOf expression)

            else
                renderChanged env expression

        already =
            isSource && parenthesizedSlice env (rangeOf expression)
    in
    if needsParens context (content expression) && not already then
        "(" ++ text ++ ")"

    else
        text


unchanged : Env -> Located Expression -> Bool
unchanged env expression =
    Dict.get (offsetsOf (rangeOf expression)) env.originals == Just expression


parenthesizedSlice : Env -> Range -> Bool
parenthesizedSlice env (Range start _ _ finish _ _) =
    finish
        - start
        >= 2
        && String.slice start (start + 1) env.source
        == "("
        && String.slice (finish - 1) finish env.source
        == ")"


needsParens : Context -> Expression -> Bool
needsParens context expression =
    case ( context, expression ) of
        ( Free, _ ) ->
            False

        ( OperandSlot, OperatorChain _ _ ) ->
            True

        ( OperandSlot, IfExpression _ _ _ ) ->
            True

        ( OperandSlot, Lambda _ _ ) ->
            True

        ( OperandSlot, LetExpression _ _ ) ->
            True

        ( OperandSlot, CaseExpression _ _ ) ->
            True

        ( OperandSlot, DoExpression _ _ ) ->
            True

        ( OperandSlot, Application _ _ ) ->
            False

        ( OperandSlot, _ ) ->
            False

        ( TermSlot, Application _ _ ) ->
            True

        ( TermSlot, OperatorChain _ _ ) ->
            True

        ( TermSlot, IfExpression _ _ _ ) ->
            True

        ( TermSlot, Lambda _ _ ) ->
            True

        ( TermSlot, LetExpression _ _ ) ->
            True

        ( TermSlot, CaseExpression _ _ ) ->
            True

        ( TermSlot, DoExpression _ _ ) ->
            True

        ( TermSlot, _ ) ->
            False


renderChanged : Env -> Located Expression -> String
renderChanged env expression =
    let
        render =
            renderLocated env
    in
    case content expression of
        Reference name ->
            String.join "." (content name)

        NumberLiteral _ ->
            Printing.printExpression expression

        StringLiteral _ ->
            Printing.printExpression expression

        TextWith parts ->
            Printing.textWith (render Free) parts

        CharacterLiteral _ ->
            Printing.printExpression expression

        UnitExpression ->
            "()"

        TupleExpression items ->
            "(" ++ (items |> List.map (render Free) |> String.join ", ") ++ ")"

        ListExpression items ->
            "[" ++ (items |> List.map (render Free) |> String.join ", ") ++ "]"

        RecordExpression fields ->
            "{ " ++ renderFields env fields ++ " }"

        RecordUpdate name fields ->
            "{ " ++ content name ++ " | " ++ renderFields env fields ++ " }"

        FieldAccess record field ->
            render TermSlot record ++ "." ++ content field

        Accessor field ->
            "." ++ content field

        OperatorFunction symbol ->
            "(" ++ content symbol ++ ")"

        Application _ _ ->
            renderCompound env expression

        OperatorChain _ _ ->
            renderCompound env expression

        Negation _ ->
            renderCompound env expression

        IfExpression _ _ _ ->
            renderCompound env expression

        Lambda _ _ ->
            Printing.printExpression expression

        LetExpression _ _ ->
            Printing.printExpression expression

        CaseExpression subject branches ->
            renderCase env expression subject branches

        DoExpression _ _ ->
            Printing.printExpression expression


renderCompound : Env -> Located Expression -> String
renderCompound env expression =
    let
        render =
            renderLocated env
    in
    case content expression of
        Application head arguments ->
            (head :: arguments)
                |> List.map (render TermSlot)
                |> String.join " "

        OperatorChain first rest ->
            render OperandSlot first
                ++ (rest |> List.map (renderOperation env) |> String.join "")

        Negation value ->
            "-" ++ render TermSlot value

        IfExpression condition whenTrue whenFalse ->
            "if "
                ++ render Free condition
                ++ " then "
                ++ render Free whenTrue
                ++ " else "
                ++ render Free whenFalse

        _ ->
            Printing.printExpression expression


renderOperation : Env -> Operation -> String
renderOperation env operation =
    case operation of
        Operation operator operand ->
            " " ++ content operator ++ " " ++ renderLocated env OperandSlot operand


renderFields : Env -> List (Located RecordField) -> String
renderFields env fields =
    fields
        |> List.map
            (\field ->
                case content field of
                    RecordField name value ->
                        content name ++ " = " ++ renderLocated env Free value
            )
        |> String.join ", "


renderCase : Env -> Located Expression -> Located Expression -> List (Located CaseBranch) -> String
renderCase env expression subject branches =
    let
        (Range _ _ column _ _ _) =
            rangeOf expression

        indentation =
            String.repeat (column + 3) " "

        renderBranch branch =
            case content branch of
                CaseBranch pattern body ->
                    indentation
                        ++ sourceSlice env (rangeOf pattern)
                        ++ " -> "
                        ++ renderLocated env Free body
    in
    "case "
        ++ renderLocated env Free subject
        ++ " of\n"
        ++ (branches |> List.map renderBranch |> String.join "\n")
