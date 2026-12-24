module Reading exposing
    ( Parsed(..)
    , State(..)
    , adjacent
    , andThen
    , boundary
    , column
    , ended
    , fail
    , identifier
    , indented
    , is
    , isInvalid
    , isKeyword
    , isLowerName
    , isOneOf
    , isOperator
    , isUpperName
    , kind
    , line
    , located
    , lowerName
    , map
    , nameAt
    , nextIsAdjacent
    , nextText
    , qualified
    , several
    , skip
    , skipAt
    , start
    , take
    , text
    , upperName
    )

{-| Where the parser is, and the steps from which it is made.

The state is the tokens that are still to be read, and where the last one that was read ended. A step gives what it read
and the state after it, or what is wrong and the state where that was found.

-}

import Lexing exposing (Kind(..), Problem, Token(..))
import Syntax exposing (Located(..), Name, QualifiedName, Range(..))


type State
    = State (List Token) Int Int Int


type Parsed a
    = Done a State
    | Failed Problem Range State


andThen : (a -> State -> Parsed b) -> Parsed a -> Parsed b
andThen next parsed =
    case parsed of
        Done value state ->
            next value state

        Failed problem range state ->
            Failed problem range state


map : (a -> b) -> Parsed a -> Parsed b
map change parsed =
    case parsed of
        Done value state ->
            Done (change value) state

        Failed problem range state ->
            Failed problem range state



-- THE NEXT TOKEN


text : State -> String
text (State tokens _ _ _) =
    case tokens of
        (Token _ found _ _ _ _ _ _) :: _ ->
            found

        [] ->
            ""


kind : State -> Kind
kind (State tokens _ _ _) =
    case tokens of
        (Token found _ _ _ _ _ _ _) :: _ ->
            found

        [] ->
            End


line : State -> Int
line (State tokens _ _ _) =
    case tokens of
        (Token _ _ _ found _ _ _ _) :: _ ->
            found

        [] ->
            0


column : State -> Int
column (State tokens _ _ _) =
    case tokens of
        (Token _ _ _ _ found _ _ _) :: _ ->
            found

        [] ->
            0


{-| The range of the next token.
-}
start : State -> Range
start (State tokens _ _ _) =
    case tokens of
        (Token _ _ a b c d e f) :: _ ->
            Range a b c d e f

        [] ->
            Range 0 0 0 0 0 0


nextText : State -> String
nextText (State tokens _ _ _) =
    case tokens of
        _ :: (Token _ found _ _ _ _ _ _) :: _ ->
            found

        _ ->
            ""


is : String -> State -> Bool
is wanted state =
    text state == wanted


ended : State -> Bool
ended state =
    case kind state of
        End ->
            True

        _ ->
            False


isInvalid : State -> Bool
isInvalid state =
    case kind state of
        Invalid _ ->
            True

        _ ->
            False


isKeyword : String -> Bool
isKeyword word =
    case word of
        "module" ->
            True

        "port" ->
            True

        "effect" ->
            True

        "where" ->
            True

        "exposing" ->
            True

        "import" ->
            True

        "as" ->
            True

        "type" ->
            True

        "alias" ->
            True

        "infix" ->
            True

        "if" ->
            True

        "then" ->
            True

        "else" ->
            True

        "let" ->
            True

        "in" ->
            True

        "case" ->
            True

        "of" ->
            True

        _ ->
            False


isLowerName : State -> Bool
isLowerName state =
    case kind state of
        LowerName ->
            not (isKeyword (text state))

        _ ->
            False


isUpperName : State -> Bool
isUpperName state =
    case kind state of
        UpperName ->
            True

        _ ->
            False


isOperator : State -> Bool
isOperator state =
    case kind state of
        Operator ->
            not (isReserved (text state))

        _ ->
            False


isReserved : String -> Bool
isReserved symbol =
    case symbol of
        "=" ->
            True

        ":" ->
            True

        "->" ->
            True

        "|" ->
            True

        "." ->
            True

        ".." ->
            True

        _ ->
            False


{-| Whether nothing stands between the last token and the next.
-}
adjacent : State -> Bool
adjacent (State tokens offset _ _) =
    case tokens of
        (Token _ _ from _ _ _ _ _) :: _ ->
            from == offset

        [] ->
            False


{-| Whether nothing stands between the next token and the one after it.
-}
nextIsAdjacent : State -> Bool
nextIsAdjacent (State tokens _ _ _) =
    case tokens of
        (Token _ _ _ _ _ to _ _) :: (Token _ _ from _ _ _ _ _) :: _ ->
            from == to

        _ ->
            False


{-| Whether what began on `from` ends before the next token.
-}
boundary : Int -> Int -> List String -> State -> Bool
boundary baseline from stops state =
    ended state
        || (line state > from && column state <= baseline)
        || isOneOf (text state) stops


isOneOf : String -> List String -> Bool
isOneOf word words =
    case words of
        first :: rest ->
            word == first || isOneOf word rest

        [] ->
            False



-- STEPS


{-| A mistake that the lexer found comes before anything that is said of the token here.
-}
fail : String -> String -> State -> Parsed a
fail expected hint state =
    case kind state of
        Invalid problem ->
            Failed problem (start state) state

        End ->
            Failed { expected = expected, found = "end of input", hint = hint } (start state) state

        _ ->
            Failed { expected = expected, found = "'" ++ text state ++ "'", hint = hint } (start state) state


{-| What was read from one state to a later one. A range takes more room than a state that is there already, so it is
made only here.
-}
located : State -> a -> State -> Parsed (Located a)
located from value ((State _ d e f) as state) =
    case from of
        State ((Token _ _ a b c _ _ _) :: _) _ _ _ ->
            Done (At (Range a b c d e f) value) state

        _ ->
            Done (At (Range d e f d e f) value) state


take : State -> Parsed String
take state =
    case state of
        State ((Token (Invalid problem) _ a b c d e f) :: _) _ _ _ ->
            Failed problem (Range a b c d e f) state

        State ((Token End _ _ _ _ _ _ _) :: _) _ _ _ ->
            fail "syntax" "Complete the declaration." state

        State ((Token _ found _ _ _ d e f) :: rest) _ _ _ ->
            Done found (State rest d e f)

        State [] _ _ _ ->
            fail "syntax" "Complete the declaration." state


skip : String -> State -> Parsed String
skip wanted state =
    if is wanted state then
        take state

    else
        fail wanted ("Insert " ++ wanted ++ " here.") state


{-| A token that goes on with something must stand to the right of its declaration when it is on a line of its own.
-}
indented : Int -> State -> Parsed ()
indented baseline state =
    case state of
        State ((Token _ _ _ at from _ _ _) :: _) _ last _ ->
            if at > last && from <= baseline then
                fail "indented continuation" "Indent this line beyond its enclosing declaration." state

            else
                Done () state

        _ ->
            Done () state


skipAt : Int -> String -> State -> Parsed String
skipAt baseline wanted state =
    if is wanted state then
        case indented baseline state of
            Done () _ ->
                take state

            Failed problem at after ->
                Failed problem at after

    else
        skip wanted state


identifier : State -> Parsed Name
identifier state =
    case take state of
        Done found after ->
            Done (At (start state) found) after

        Failed problem at after ->
            Failed problem at after


lowerName : State -> Parsed Name
lowerName state =
    if isLowerName state then
        identifier state

    else
        fail "lowercase name" "Use an Elm identifier with the expected casing." state


upperName : State -> Parsed Name
upperName state =
    if isUpperName state then
        identifier state

    else
        fail "uppercase name" "Use an Elm identifier with the expected casing." state


nameAt : Int -> (State -> Parsed Name) -> State -> Parsed Name
nameAt baseline name state =
    indented baseline state |> andThen (\_ -> name)


{-| Names with dots between them. Only the last can be lowercase, and not even that in the name of a module.
-}
qualified : Bool -> State -> Parsed QualifiedName
qualified isModule state =
    if isUpperName state then
        case identifier state of
            Done (At _ first) after ->
                moreNames isModule state [ first ] after

            Failed problem at after ->
                Failed problem at after

    else
        lowerName state |> andThen (\(At _ only) -> located state [ only ])


moreNames : Bool -> State -> List String -> State -> Parsed QualifiedName
moreNames isModule from found state =
    if is "." state && adjacent state && nextIsAdjacent state then
        case take state of
            Done _ after ->
                if isUpperName after then
                    case identifier after of
                        Done (At _ name) next ->
                            moreNames isModule from (name :: found) next

                        Failed problem at next ->
                            Failed problem at next

                else if isModule then
                    fail "uppercase module name" "Capitalize each segment of a module name." after

                else
                    lowerName after |> andThen (\(At _ name) -> located from (List.reverse (name :: found)))

            Failed problem at after ->
                Failed problem at after

    else
        located from (List.reverse found) state


{-| One or more, with commas between them.
-}
several : Int -> (State -> Parsed a) -> State -> Parsed (List a)
several baseline item state =
    more baseline item [] (item state)


more : Int -> (State -> Parsed a) -> List a -> Parsed a -> Parsed (List a)
more baseline item found parsed =
    case parsed of
        Done value state ->
            if is "," state then
                case skipAt baseline "," state of
                    Done _ after ->
                        more baseline item (value :: found) (item after)

                    Failed problem at after ->
                        Failed problem at after

            else
                Done (List.reverse (value :: found)) state

        Failed problem at state ->
            Failed problem at state
