module Evaluator exposing (Program, Value(..), call, limit, program)

{-| Runs a function of a library while a project is compiled, for `deriving`.

It works on checked code and has no effects. It stops with a reason at a limit of steps, at a depth, at a number too
large and at a built-in function that is not here, so a library can't stop or break the compiler.

-}

import Bitwise
import Checked exposing (GlobalName, Type, TypeName, typeName)
import Core exposing (..)
import Dict exposing (Dict)


type Value
    = Whole Int
    | Fraction Float
    | Letter Char
    | Words String
    | Truth Bool
    | Nought
    | Items (List Value)
    | Several (List Value)
    | Fields (Dict String Value)
    | Made Case (List Value)
    | Doing Doing (List Value)


{-| What can be called. It waits until it has all its arguments.
-}
type Doing
    = Written Locals (List Parameter) Expr
    | BuiltIn String Int
    | Making Case


{-| `Again` is a function that can refer to itself and to the others that were defined with it.
-}
type Bound
    = Known Value
    | Again Locals (List Binding)


type alias Locals =
    Dict Int Bound


type alias Program =
    Dict TypeName Definition


{-| The steps that are left go in, and come out with the answer.
-}
type alias Work answer =
    Int -> Result String ( answer, Int )


program : List Module -> Program
program modules =
    modules
        |> List.concatMap .definitions
        |> List.concatMap Tuple.second
        |> List.map (\definition -> ( typeName definition.name, definition ))
        |> Dict.fromList


{-| Enough for a type of hundreds of fields, and over in a moment when a function never ends.
-}
limit : Int
limit =
    2000000


deepest : Int
deepest =
    10000


call : Program -> GlobalName -> List Value -> Result String Value
call known name arguments =
    (global known 0 name |> andThen (\function -> apply known 0 function arguments)) limit
        |> Result.map Tuple.first


andThen : (first -> Work second) -> Work first -> Work second
andThen follow work left =
    case work left of
        Ok ( found, rest ) ->
            follow found rest

        Err reason ->
            Err reason


done : answer -> Work answer
done answer left =
    Ok ( answer, left )


stop : String -> Work answer
stop reason _ =
    Err reason


map : (first -> second) -> Work first -> Work second
map change work left =
    case work left of
        Ok ( found, rest ) ->
            Ok ( change found, rest )

        Err reason ->
            Err reason


{-| Each in turn, the first to the last.
-}
each : (item -> Work answer) -> List item -> Work (List answer)
each work items left =
    let
        go waiting found steps =
            case waiting of
                [] ->
                    Ok ( List.reverse found, steps )

                item :: rest ->
                    case work item steps of
                        Ok ( answer, after ) ->
                            go rest (answer :: found) after

                        Err reason ->
                            Err reason
    in
    go items [] left


global : Program -> Int -> GlobalName -> Work Value
global known depth name =
    case Dict.get (typeName name) known of
        Just definition ->
            evaluate known depth Dict.empty definition.body

        Nothing ->
            stop ("the function " ++ String.join "." (name.home.name ++ [ name.name ]) ++ " is not there")


{-| What stands last in a function goes on in this loop, as it does in a finished program. So a function that calls
itself last can do so any number of times.
-}
evaluate : Program -> Int -> Locals -> Expr -> Work Value
evaluate known depth locals (Expr kind _ form) left =
    if left <= 0 then
        Err "it takes too many steps"

    else if depth > deepest then
        Err "it calls itself too deeply"

    else
        case next known (depth + 1) locals kind form (left - 1) of
            Ok ( Found value, rest ) ->
                Ok ( value, rest )

            Ok ( GoesOn inner expression, rest ) ->
                evaluate known depth inner expression rest

            Err reason ->
                Err reason


type Next
    = Found Value
    | GoesOn Locals Expr


next : Program -> Int -> Locals -> Type -> Form -> Work Next
next known depth locals kind form =
    case form of
        If condition yes no ->
            evaluate known depth locals condition
                |> map
                    (\value ->
                        if value == Truth True then
                            GoesOn locals yes

                        else
                            GoesOn locals no
                    )

        Let group body ->
            withGroup known depth locals group |> map (\inner -> GoesOn inner body)

        Match subject tree branches ->
            evaluate known depth locals subject |> andThen (matched locals tree branches)

        Apply function arguments ->
            evaluate known depth locals function
                |> andThen
                    (\doing ->
                        each (evaluate known depth locals) arguments |> andThen (applied known depth doing)
                    )

        _ ->
            valueOf known depth locals kind form |> map Found


applied : Program -> Int -> Value -> List Value -> Work Next
applied known depth function arguments =
    case function of
        Doing (Written locals parameters body) before ->
            let
                all =
                    before ++ arguments
            in
            if List.length all == List.length parameters then
                done (GoesOn (bind parameters all locals) body)

            else
                apply known depth function arguments |> map Found

        _ ->
            apply known depth function arguments |> map Found


valueOf : Program -> Int -> Locals -> Type -> Form -> Work Value
valueOf known depth locals kind form =
    case form of
        Constant constant ->
            constantOf kind constant

        Local id _ ->
            local known depth locals id

        Global name _ ->
            global known depth name

        External name _ ->
            builtIn known depth name

        Constructor item _ ->
            if item.arity == 0 then
                done (Made item [])

            else
                done (Doing (Making item) [])

        Tuple parts ->
            each (evaluate known depth locals) parts |> map Several

        ListOf items ->
            each (evaluate known depth locals) items |> map Items

        Record fields ->
            fieldsOf known depth locals fields |> map Fields

        Update target fields ->
            evaluate known depth locals target
                |> andThen
                    (\before ->
                        case before of
                            Fields present ->
                                fieldsOf known depth locals fields |> map (\new -> Fields (Dict.union new present))

                            _ ->
                                stop "an update of something else than a record"
                    )

        Part target step ->
            evaluate known depth locals target |> andThen (partOf step)

        Lambda parameters body ->
            done (Doing (Written locals parameters body) [])

        Negate item ->
            evaluate known depth locals item |> andThen negated

        Impossible reason ->
            stop reason

        _ ->
            stop "a form that goes on"


constantOf : Type -> Constant -> Work Value
constantOf kind constant =
    case constant of
        Number digits ->
            case ( isFloat kind, String.toInt digits ) of
                ( False, Just whole ) ->
                    done (Whole whole)

                _ ->
                    case String.toFloat digits of
                        Just fraction ->
                            done (Fraction fraction)

                        Nothing ->
                            stop ("the number " ++ digits)

        Bool truth ->
            done (Truth truth)

        Char letter ->
            case String.uncons letter of
                Just ( one, _ ) ->
                    done (Letter one)

                Nothing ->
                    stop "a character without a letter"

        Text text ->
            done (Words text)

        Unit ->
            done Nought


isFloat : Type -> Bool
isFloat kind =
    case kind of
        Checked.Named name [] ->
            name.name == "Float" && name.home.name == [ "Basics" ]

        _ ->
            False


local : Program -> Int -> Locals -> Int -> Work Value
local known depth locals id =
    case Dict.get id locals of
        Just (Known value) ->
            done value

        Just (Again outside bindings) ->
            let
                inside =
                    List.foldl (\(Binding one _ _ _) -> Dict.insert one (Again outside bindings)) outside bindings
            in
            case List.filter (\(Binding one _ _ _) -> one == id) bindings of
                (Binding _ _ _ body) :: _ ->
                    evaluate known depth inside body

                [] ->
                    stop "a name that is not there"

        Nothing ->
            stop "a name that is not there"


withGroup : Program -> Int -> Locals -> Group -> Work Locals
withGroup known depth locals (Group isRecursive bindings) =
    if isRecursive then
        bindings
            |> List.foldl (\(Binding id _ _ _) -> Dict.insert id (Again locals bindings)) locals
            |> done

    else
        each (\(Binding id _ _ body) -> evaluate known depth locals body |> map (Tuple.pair id)) bindings
            |> map (List.foldl (\( id, value ) -> Dict.insert id (Known value)) locals)


fieldsOf : Program -> Int -> Locals -> List ( String, Expr ) -> Work (Dict String Value)
fieldsOf known depth locals fields =
    each (\( label, item ) -> evaluate known depth locals item |> map (Tuple.pair label)) fields |> map Dict.fromList


partOf : Step -> Value -> Work Value
partOf step value =
    let
        nth index items =
            case List.drop index items of
                item :: _ ->
                    done item

                [] ->
                    stop "a part that is not there"
    in
    case ( step, value ) of
        ( Item index, Several items ) ->
            nth index items

        ( Head, Items (first :: _) ) ->
            done first

        ( Tail, Items (_ :: rest) ) ->
            done (Items rest)

        ( Argument _ index, Made _ items ) ->
            nth index items

        ( Label label, Fields fields ) ->
            case Dict.get label fields of
                Just item ->
                    done item

                Nothing ->
                    stop ("the field " ++ label ++ " is not there")

        _ ->
            stop "a part that is not there"


matched : Locals -> Tree -> List Branch -> Value -> Work Next
matched locals tree branches subject =
    case tree of
        Stuck reason ->
            stop reason

        Leaf index places ->
            case List.drop index branches of
                (Branch parameters body) :: _ ->
                    each (at subject) places
                        |> map (\values -> GoesOn (bind parameters values locals) body)

                [] ->
                    stop "a branch that is not there"

        Switch place cases otherwise ->
            at subject place
                |> andThen
                    (\value ->
                        case ( cases |> List.filter (\( test, _ ) -> passes test value), otherwise ) of
                            ( ( _, inside ) :: _, _ ) ->
                                matched locals inside branches subject

                            ( [], Just inside ) ->
                                matched locals inside branches subject

                            ( [], Nothing ) ->
                                stop "no branch for a value"
                    )


at : Value -> Place -> Work Value
at subject place =
    case place of
        SubjectPlace ->
            done subject

        PartPlace outer step _ ->
            at subject outer |> andThen (partOf step)


passes : Test -> Value -> Bool
passes test value =
    case ( test, value ) of
        ( CaseTest item, Made made _ ) ->
            item.index == made.index

        ( NilTest, Items items ) ->
            List.isEmpty items

        ( ConsTest, Items items ) ->
            not (List.isEmpty items)

        ( ConstantTest (Bool truth), Truth found ) ->
            truth == found

        ( ConstantTest (Text text), Words found ) ->
            text == found

        ( ConstantTest (Char letter), Letter found ) ->
            letter == String.fromChar found

        ( ConstantTest (Number digits), Whole found ) ->
            String.toInt digits == Just found

        ( ConstantTest (Number digits), Fraction found ) ->
            String.toFloat digits == Just found

        ( ConstantTest Unit, Nought ) ->
            True

        _ ->
            False


bind : List Parameter -> List Value -> Locals -> Locals
bind parameters values locals =
    List.map2 Tuple.pair parameters values
        |> List.foldl (\( parameter, value ) -> Dict.insert parameter.local (Known value)) locals


apply : Program -> Int -> Value -> List Value -> Work Value
apply known depth function arguments =
    case ( function, arguments ) of
        ( _, [] ) ->
            done function

        ( Doing doing before, _ ) ->
            let
                all =
                    before ++ arguments

                needed =
                    argumentsOf doing
            in
            if List.length all < needed then
                done (Doing doing all)

            else
                run known depth doing (List.take needed all)
                    |> andThen (\answer -> apply known depth answer (List.drop needed all))

        _ ->
            stop "a call of something else than a function"


argumentsOf : Doing -> Int
argumentsOf doing =
    case doing of
        Written _ parameters _ ->
            List.length parameters

        BuiltIn _ needed ->
            needed

        Making item ->
            item.arity


run : Program -> Int -> Doing -> List Value -> Work Value
run known depth doing arguments left =
    if left <= 0 then
        Err "it takes too many steps"

    else
        case doing of
            Written locals parameters body ->
                evaluate known depth (bind parameters arguments locals) body left

            BuiltIn name _ ->
                carryOut known (depth + 1) name arguments (left - 1)

            Making item ->
                Ok ( Made item arguments, left )


negated : Value -> Work Value
negated value =
    case value of
        Whole number ->
            done (Whole -number)

        Fraction number ->
            done (Fraction -number)

        _ ->
            stop "the negative of something else than a number"



-- WHAT ELM/CORE HAS FROM OUTSIDE


{-| With how many arguments each takes. One without any is a value.
-}
builtIns : Dict String Int
builtIns =
    let
        having count names =
            String.words names |> List.map (\name -> ( name, count ))
    in
    [ having 1 "Basics.not Basics.toFloat Basics.round Basics.floor Basics.ceiling Basics.truncate Basics.isNaN"
    , having 1 "Basics.isInfinite Basics.sqrt Char.toCode Char.fromCode Char.toUpper Char.toLower List.length List.reverse"
    , having 1 "List.fromArray List.toArray String.length String.reverse String.words String.lines String.toUpper"
    , having 1 "String.toLower String.trim String.trimLeft String.trimRight String.toInt String.toFloat"
    , having 1 "String.fromNumber String.fromList String.toList String.uncons"
    , having 2 "Basics.add Basics.sub Basics.mul Basics.fdiv Basics.idiv Basics.modBy Basics.remainderBy Basics.and"
    , having 2 "Basics.or Basics.xor Utils.append Utils.compare Utils.equal Utils.notEqual Utils.lt Utils.le Utils.gt"
    , having 2 "Utils.ge List.cons List.map List.filter List.sortBy List.sortWith String.append String.split"
    , having 2 "String.join String.contains String.startsWith String.endsWith String.indexes String.cons String.map"
    , having 2 "String.filter String.any String.all"
    , having 1 "Bitwise.complement"
    , having 2 "Bitwise.and Bitwise.or Bitwise.xor Bitwise.shiftLeftBy Bitwise.shiftRightBy Bitwise.shiftRightZfBy"
    , having 2 "Basics.pow"
    , having 3 "List.map2 List.foldl List.foldr String.slice String.foldl String.foldr"
    ]
        |> List.concat
        |> Dict.fromList


builtIn : Program -> Int -> String -> Work Value
builtIn _ _ full =
    let
        -- One that is written for some kind of number has that after its name, as in `fromNumber#int`.
        plain =
            String.split "#" full |> List.head |> Maybe.withDefault full

        name =
            if String.startsWith "Elm.Kernel." plain then
                String.dropLeft 11 plain

            else
                plain
    in
    case Dict.get name builtIns of
        Just needed ->
            done (Doing (BuiltIn name needed) [])

        Nothing ->
            stop (name ++ " can't be used while a project is compiled")


carryOut : Program -> Int -> String -> List Value -> Work Value
carryOut known depth name arguments =
    case arguments of
        [ one ] ->
            fromOne name one

        [ Doing doing before, second ] ->
            withFunction known depth name (\given -> apply known depth (Doing doing before) given) second

        [ one, two ] ->
            fromTwo name one two

        [ Doing doing before, second, third ] ->
            fromThree name (\given -> apply known depth (Doing doing before) given) second third

        [ Whole from, Whole to, Words text ] ->
            done (Words (String.slice from to text))

        _ ->
            stop (name ++ " got something that it does not take")


fromOne : String -> Value -> Work Value
fromOne name value =
    case value of
        Words text ->
            fromText name text

        Items items ->
            fromItems name items

        Whole number ->
            fromWhole name number

        Fraction number ->
            fromFraction name number

        Letter letter ->
            fromLetter name letter

        Truth truth ->
            if name == "Basics.not" then
                done (Truth (not truth))

            else
                wrong name

        _ ->
            wrong name


wrong : String -> Work Value
wrong name =
    stop (name ++ " got something that it does not take")


fromText : String -> String -> Work Value
fromText name text =
    case name of
        "String.length" ->
            done (Whole (String.length text))

        "String.reverse" ->
            done (Words (String.reverse text))

        "String.words" ->
            done (Items (List.map Words (String.words text)))

        "String.lines" ->
            done (Items (List.map Words (String.lines text)))

        "String.toUpper" ->
            done (Words (String.toUpper text))

        "String.toLower" ->
            done (Words (String.toLower text))

        "String.trim" ->
            done (Words (String.trim text))

        "String.trimLeft" ->
            done (Words (String.trimLeft text))

        "String.trimRight" ->
            done (Words (String.trimRight text))

        "String.toInt" ->
            done (perhaps (String.toInt text |> Maybe.map Whole))

        "String.toFloat" ->
            done (perhaps (String.toFloat text |> Maybe.map Fraction))

        "String.toList" ->
            done (Items (List.map Letter (String.toList text)))

        "String.uncons" ->
            String.uncons text
                |> Maybe.map (\( first, rest ) -> Several [ Letter first, Words rest ])
                |> perhaps
                |> done

        _ ->
            wrong name


fromItems : String -> List Value -> Work Value
fromItems name items =
    case name of
        "List.length" ->
            done (Whole (List.length items))

        "List.reverse" ->
            done (Items (List.reverse items))

        "List.fromArray" ->
            done (Items items)

        "List.toArray" ->
            done (Items items)

        "String.fromList" ->
            done (Words (String.fromList (List.filterMap letterOf items)))

        _ ->
            wrong name


fromWhole : String -> Int -> Work Value
fromWhole name number =
    case name of
        "String.fromNumber" ->
            done (Words (String.fromInt number))

        "Basics.toFloat" ->
            done (Fraction (toFloat number))

        "Char.fromCode" ->
            done (Letter (Char.fromCode number))

        "Bitwise.complement" ->
            done (Whole (Bitwise.complement number))

        _ ->
            wrong name


fromFraction : String -> Float -> Work Value
fromFraction name number =
    let
        whole change =
            if abs number < largest then
                done (Whole (change number))

            else
                tooLarge
    in
    case name of
        "String.fromNumber" ->
            done (Words (String.fromFloat number))

        "Basics.round" ->
            whole round

        "Basics.floor" ->
            whole floor

        "Basics.ceiling" ->
            whole ceiling

        "Basics.truncate" ->
            whole truncate

        "Basics.isNaN" ->
            done (Truth (isNaN number))

        "Basics.isInfinite" ->
            done (Truth (isInfinite number))

        "Basics.sqrt" ->
            done (Fraction (sqrt number))

        _ ->
            wrong name


fromLetter : String -> Char -> Work Value
fromLetter name letter =
    case name of
        "Char.toCode" ->
            done (Whole (Char.toCode letter))

        "Char.toUpper" ->
            done (Letter (Char.toUpper letter))

        "Char.toLower" ->
            done (Letter (Char.toLower letter))

        _ ->
            wrong name


letterOf : Value -> Maybe Char
letterOf value =
    case value of
        Letter letter ->
            Just letter

        _ ->
            Nothing


textOf : Value -> Maybe String
textOf value =
    case value of
        Words text ->
            Just text

        _ ->
            Nothing


coreCase : String -> String -> Int -> String -> Int -> Case
coreCase home owner index name arity =
    { owner = { home = { package = "elm/core@1.0.5", name = [ home ] }, name = owner }
    , index = index
    , name = name
    , arity = arity
    }


perhaps : Maybe Value -> Value
perhaps found =
    case found of
        Just value ->
            Made (coreCase "Maybe" "Maybe" 0 "Just" 1) [ value ]

        Nothing ->
            Made (coreCase "Maybe" "Maybe" 1 "Nothing" 0) []


orderOf : Order -> Value
orderOf found =
    case found of
        LT ->
            Made (coreCase "Basics" "Order" 0 "LT" 0) []

        EQ ->
            Made (coreCase "Basics" "Order" 1 "EQ" 0) []

        GT ->
            Made (coreCase "Basics" "Order" 2 "GT" 0) []


{-| Every whole number below it can be a `Float` too. No calculation here comes near the end of an `Int`.
-}
largest : Float
largest =
    9007199254740992


tooLarge : Work Value
tooLarge =
    stop "a number is too large"


fromTwo : String -> Value -> Value -> Work Value
fromTwo name one two =
    case ( one, two ) of
        ( Whole first, Whole second ) ->
            wholes name first second

        ( Fraction first, Fraction second ) ->
            fractions name first second

        ( Fraction _, Whole second ) ->
            fromTwo name one (Fraction (toFloat second))

        ( Whole first, Fraction _ ) ->
            fromTwo name (Fraction (toFloat first)) two

        ( Truth first, Truth second ) ->
            truths name first second

        ( Words first, Words second ) ->
            texts name first second

        ( Letter first, Words second ) ->
            if name == "String.cons" then
                done (Words (String.cons first second))

            else
                wrong name

        ( Words first, Items second ) ->
            if name == "String.join" then
                done (Words (String.join first (List.filterMap textOf second)))

            else if name == "List.cons" then
                done (Items (one :: second))

            else
                compared name one two

        ( _, Items second ) ->
            case ( name, one ) of
                ( "List.cons", _ ) ->
                    done (Items (one :: second))

                ( "Utils.append", Items first ) ->
                    done (Items (first ++ second))

                _ ->
                    compared name one two

        _ ->
            compared name one two


wholes : String -> Int -> Int -> Work Value
wholes name first second =
    let
        safe result =
            if abs result < largest then
                \make -> done (Whole (make ()))

            else
                \_ -> tooLarge
    in
    case name of
        "Basics.add" ->
            safe (toFloat first + toFloat second) (\_ -> first + second)

        "Basics.sub" ->
            safe (toFloat first - toFloat second) (\_ -> first - second)

        "Basics.mul" ->
            safe (toFloat first * toFloat second) (\_ -> first * second)

        "Basics.fdiv" ->
            done (Fraction (toFloat first / toFloat second))

        "Basics.idiv" ->
            done
                (Whole
                    (if second == 0 then
                        0

                     else
                        first // second
                    )
                )

        "Basics.modBy" ->
            if first == 0 then
                stop "modBy 0"

            else
                done (Whole (modBy first second))

        "Basics.remainderBy" ->
            if first == 0 then
                stop "remainderBy 0"

            else
                done (Whole (remainderBy first second))

        "Basics.pow" ->
            if second >= 0 then
                safe (toFloat first ^ toFloat second) (\_ -> first ^ second)

            else
                stop "a negative power of a whole number"

        _ ->
            bits name first second


bits : String -> Int -> Int -> Work Value
bits name first second =
    case name of
        "Bitwise.and" ->
            done (Whole (Bitwise.and first second))

        "Bitwise.or" ->
            done (Whole (Bitwise.or first second))

        "Bitwise.xor" ->
            done (Whole (Bitwise.xor first second))

        "Bitwise.shiftLeftBy" ->
            done (Whole (Bitwise.shiftLeftBy first second))

        "Bitwise.shiftRightBy" ->
            done (Whole (Bitwise.shiftRightBy first second))

        "Bitwise.shiftRightZfBy" ->
            done (Whole (Bitwise.shiftRightZfBy first second))

        _ ->
            compared name (Whole first) (Whole second)


fractions : String -> Float -> Float -> Work Value
fractions name first second =
    case name of
        "Basics.add" ->
            done (Fraction (first + second))

        "Basics.sub" ->
            done (Fraction (first - second))

        "Basics.mul" ->
            done (Fraction (first * second))

        "Basics.fdiv" ->
            done (Fraction (first / second))

        "Basics.pow" ->
            done (Fraction (first ^ second))

        _ ->
            compared name (Fraction first) (Fraction second)


truths : String -> Bool -> Bool -> Work Value
truths name first second =
    case name of
        "Basics.and" ->
            done (Truth (first && second))

        "Basics.or" ->
            done (Truth (first || second))

        "Basics.xor" ->
            done (Truth (xor first second))

        _ ->
            compared name (Truth first) (Truth second)


texts : String -> String -> String -> Work Value
texts name first second =
    let
        joined =
            if String.length first + String.length second > 1000000 then
                stop "its text is too long"

            else
                done (Words (first ++ second))
    in
    case name of
        "Utils.append" ->
            joined

        "String.append" ->
            joined

        "String.split" ->
            done (Items (List.map Words (String.split first second)))

        "String.contains" ->
            done (Truth (String.contains first second))

        "String.startsWith" ->
            done (Truth (String.startsWith first second))

        "String.endsWith" ->
            done (Truth (String.endsWith first second))

        "String.indexes" ->
            done (Items (List.map Whole (String.indexes first second)))

        _ ->
            compared name (Words first) (Words second)


compared : String -> Value -> Value -> Work Value
compared name one two =
    let
        found test =
            order one two |> map (test >> Truth)
    in
    case name of
        "Utils.equal" ->
            same one two |> map Truth

        "Utils.notEqual" ->
            same one two |> map (not >> Truth)

        "Utils.compare" ->
            order one two |> map orderOf

        "Utils.lt" ->
            found ((==) LT)

        "Utils.le" ->
            found ((/=) GT)

        "Utils.gt" ->
            found ((==) GT)

        "Utils.ge" ->
            found ((/=) LT)

        _ ->
            wrong name


same : Value -> Value -> Work Bool
same one two left =
    let
        all first second =
            if List.length first /= List.length second then
                Ok ( False, left )

            else
                each (\( a, b ) -> same a b) (List.map2 Tuple.pair first second) left
                    |> Result.map (Tuple.mapFirst (List.all identity))
    in
    if left <= 0 then
        Err "it takes too many steps"

    else
        case ( one, two ) of
            ( Items first, Items second ) ->
                all first second

            ( Several first, Several second ) ->
                all first second

            ( Fields first, Fields second ) ->
                all (Dict.values first) (Dict.values second)

            ( Made first firsts, Made second seconds ) ->
                if first.index == second.index then
                    all firsts seconds

                else
                    Ok ( False, left )

            ( Doing _ _, _ ) ->
                Err "functions can't be compared"

            _ ->
                order one two (left - 1) |> Result.map (Tuple.mapFirst ((==) EQ))


order : Value -> Value -> Work Order
order one two left =
    if left <= 0 then
        Err "it takes too many steps"

    else
        case ( one, two ) of
            ( Whole first, Whole second ) ->
                Ok ( compare first second, left - 1 )

            ( Fraction first, Fraction second ) ->
                Ok ( compare first second, left - 1 )

            ( Letter first, Letter second ) ->
                Ok ( compare first second, left - 1 )

            ( Words first, Words second ) ->
                Ok ( compare first second, left - 1 )

            ( Truth first, Truth second ) ->
                Ok
                    ( if first == second then
                        EQ

                      else
                        LT
                    , left - 1
                    )

            ( Nought, Nought ) ->
                Ok ( EQ, left - 1 )

            ( Items first, Items second ) ->
                inTurn first second (left - 1)

            ( Several first, Several second ) ->
                inTurn first second (left - 1)

            _ ->
                Err "values that can't be compared"


inTurn : List Value -> List Value -> Work Order
inTurn first second left =
    case ( first, second ) of
        ( [], [] ) ->
            Ok ( EQ, left )

        ( [], _ ) ->
            Ok ( LT, left )

        ( _, [] ) ->
            Ok ( GT, left )

        ( one :: firsts, two :: seconds ) ->
            case order one two left of
                Ok ( EQ, after ) ->
                    inTurn firsts seconds after

                other ->
                    other


withFunction : Program -> Int -> String -> (List Value -> Work Value) -> Value -> Work Value
withFunction _ _ name given value =
    let
        letters text =
            String.toList text |> List.map Letter

        truth item =
            given [ item ] |> map ((==) (Truth True))

        kept items =
            each (\item -> truth item |> map (Tuple.pair item)) items
                |> map (List.filter Tuple.second >> List.map Tuple.first)
    in
    case ( name, value ) of
        ( "List.map", Items items ) ->
            each (List.singleton >> given) items |> map Items

        ( "List.filter", Items items ) ->
            kept items |> map Items

        ( "List.cons", Items _ ) ->
            stop "a list of functions"

        ( "List.sortBy", Items items ) ->
            each (\item -> given [ item ] |> map (Tuple.pair item)) items
                |> andThen (sorted (\( _, first ) ( _, second ) -> order first second))
                |> map (List.map Tuple.first >> Items)

        ( "List.sortWith", Items items ) ->
            sorted (\first second -> given [ first, second ] |> andThen orderIn) items |> map Items

        ( "String.map", Words text ) ->
            each (List.singleton >> given) (letters text)
                |> map (List.filterMap letterOf >> String.fromList >> Words)

        ( "String.filter", Words text ) ->
            kept (letters text) |> map (List.filterMap letterOf >> String.fromList >> Words)

        ( "String.any", Words text ) ->
            each truth (letters text) |> map (List.any identity >> Truth)

        ( "String.all", Words text ) ->
            each truth (letters text) |> map (List.all identity >> Truth)

        _ ->
            wrong name


orderIn : Value -> Work Order
orderIn value =
    case value of
        Made { index } _ ->
            done
                (if index == 0 then
                    LT

                 else if index == 1 then
                    EQ

                 else
                    GT
                )

        _ ->
            stop "a comparison that gives no Order"


{-| Those that are equal keep their places.
-}
sorted : (item -> item -> Work Order) -> List item -> Work (List item)
sorted compareTwo items =
    case items of
        [] ->
            done []

        [ one ] ->
            done [ one ]

        _ ->
            let
                half =
                    List.length items // 2
            in
            sorted compareTwo (List.take half items)
                |> andThen
                    (\first ->
                        sorted compareTwo (List.drop half items) |> andThen (merged compareTwo [] first)
                    )


merged : (item -> item -> Work Order) -> List item -> List item -> List item -> Work (List item)
merged compareTwo found first second left =
    case ( first, second ) of
        ( [], _ ) ->
            Ok ( List.reverse found ++ second, left )

        ( _, [] ) ->
            Ok ( List.reverse found ++ first, left )

        ( one :: firsts, two :: seconds ) ->
            case compareTwo one two left of
                Err reason ->
                    Err reason

                Ok ( GT, after ) ->
                    merged compareTwo (two :: found) first seconds after

                Ok ( _, after ) ->
                    merged compareTwo (one :: found) firsts second after


fromThree : String -> (List Value -> Work Value) -> Value -> Value -> Work Value
fromThree name given second third =
    let
        folded items start left =
            case items of
                [] ->
                    Ok ( start, left )

                item :: rest ->
                    case given [ item, start ] left of
                        Ok ( sum, after ) ->
                            folded rest sum after

                        Err reason ->
                            Err reason

        letters text =
            String.toList text |> List.map Letter
    in
    case ( name, second, third ) of
        ( "List.map2", Items first, Items other ) ->
            each (\( one, two ) -> given [ one, two ]) (List.map2 Tuple.pair first other) |> map Items

        ( "List.foldl", _, Items items ) ->
            folded items second

        ( "List.foldr", _, Items items ) ->
            folded (List.reverse items) second

        ( "String.foldl", _, Words text ) ->
            folded (letters text) second

        ( "String.foldr", _, Words text ) ->
            folded (List.reverse (letters text)) second

        _ ->
            wrong name
