module Proof.Readable exposing (Names, Way, namesOf, waysTo)

{-| What the prover works on, written as Elm for people. It is not a source text: long values are cut short, and a value
that the compiler made has no name of its own.
-}

import Checked exposing (GlobalName, Type, TypeName, typeName)
import Core
    exposing
        ( Binding(..)
        , Branch(..)
        , Constant(..)
        , Expr(..)
        , Form(..)
        , Group(..)
        , Place(..)
        , Step(..)
        , Test(..)
        , Tree(..)
        )
import Dict exposing (Dict)
import Printing


{-| The names of the locals, the text of each rule of a type, and what the prover's own conditions stand for.
-}
type alias Names =
    { locals : Dict Int String, rules : Dict TypeName String, conditions : GlobalName -> Maybe Expr }


{-| One way through a condition: what is known at its end, and what is asked there.
-}
type alias Way =
    { known : List String, asked : String }


naming : List { parameter | local : Int, name : String } -> Names -> Names
naming parameters names =
    let
        named =
            List.map2 (\{ local } name -> ( local, name )) parameters (namesOf parameters) |> Dict.fromList
    in
    { names | locals = Dict.union named names.locals }


{-| An argument that the source takes apart has no name, so it is said which one it is.
-}
namesOf : List { parameter | name : String } -> List String
namesOf =
    List.indexedMap
        (\index { name } ->
            if name == "_" then
                "argument" ++ String.fromInt (index + 1)

            else
                name
        )


{-| How long a written value may get.
-}
longest : Int
longest =
    160


write : Names -> Expr -> String
write names value =
    short (written names 0 value)


short : String -> String
short text =
    if String.length text > longest then
        String.left longest text ++ " ..."

    else
        text



-- WAYS THROUGH A CONDITION


{-| A condition is made of tests and names around what is asked. Each of its ends that is not simply `True` is a
question.
-}
waysTo : Names -> Expr -> List Way
waysTo names condition =
    walked names [] (simpler names.conditions Dict.empty condition)
        |> List.map (\way -> { way | known = List.reverse way.known })


walked : Names -> List String -> Expr -> List Way
walked names known ((Expr _ _ form) as value) =
    let
        say =
            write names

        asked item =
            [ { known = known, asked = say item } ]
    in
    case form of
        Constant (Bool True) ->
            []

        If test yes no ->
            if isTruth False no then
                walked names known test ++ walked names (List.reverse (heldParts names test) ++ known) yes

            else
                walked names (List.reverse (heldParts names test) ++ known) yes
                    ++ walked names (opposite names test :: known) no

        Let (Group False bindings) body ->
            let
                named =
                    naming (List.map (\(Binding local name _ _) -> { local = local, name = name }) bindings) names

                meaning (Binding _ name _ bound) =
                    name ++ " = " ++ write named bound
            in
            walked named (List.reverse (List.map meaning bindings) ++ known) body

        Match ((Expr kind _ _) as subject) tree branches ->
            branches
                |> List.indexedMap
                    (\index (Branch parameters body) ->
                        let
                            inside =
                                naming parameters names
                        in
                        walked inside ((say subject ++ " is " ++ patternOf kind parameters index tree) :: known) body
                    )
                |> List.concat

        Lambda parameters body ->
            walked (naming parameters names) known body

        Apply (Expr _ _ (Lambda parameters body)) items ->
            if List.length parameters == List.length items then
                let
                    meaning { name } item =
                        if say item == name then
                            Nothing

                        else
                            Just (name ++ " = " ++ say item)
                in
                walked (naming parameters names)
                    (List.reverse (List.filterMap identity (List.map2 meaning parameters items)) ++ known)
                    body

            else
                asked value

        _ ->
            asked value


{-| What is known when this holds, one line for each part of an `&&`.
-}
heldParts : Names -> Expr -> List String
heldParts names ((Expr _ _ form) as test) =
    case form of
        If first second third ->
            if isTruth False third then
                heldParts names first ++ heldParts names second

            else
                [ write names test ]

        _ ->
            [ write names test ]


isTruth : Bool -> Expr -> Bool
isTruth wanted (Expr _ _ form) =
    form == Constant (Bool wanted)


opposite : Names -> Expr -> String
opposite names test =
    "not (" ++ write names test ++ ")"



-- SIMPLER


{-| Without what only the prover needs: its own conditions are written out, a name for another name goes, and so does
`True` where it changes nothing. `around` has what stands for a local.
-}
simpler : (GlobalName -> Maybe Expr) -> Dict Int Expr -> Expr -> Expr
simpler conditions around ((Expr kind site form) as value) =
    let
        inside =
            simpler conditions around

        called parameters body items =
            let
                ( plain, others ) =
                    List.map2 Tuple.pair parameters (List.map inside items)
                        |> List.partition (Tuple.second >> isPlain)

                known =
                    plain |> List.foldl (\( { local }, item ) -> Dict.insert local item) around

                rest =
                    simpler conditions known body

                ( names, values ) =
                    List.unzip others
            in
            if List.isEmpty others then
                rest

            else
                Expr kind site (Apply (Expr kind site (Lambda names rest)) values)
    in
    case form of
        Local local _ ->
            Dict.get local around |> Maybe.withDefault value

        Apply ((Expr _ _ headForm) as head) items ->
            case ( headForm, conditionOf conditions headForm ) of
                ( _, Just (Expr _ _ (Lambda parameters body)) ) ->
                    if List.length parameters == List.length items then
                        called parameters (simpler conditions Dict.empty body) items

                    else
                        Expr kind site (Apply head (List.map inside items))

                ( Lambda parameters body, _ ) ->
                    if List.length parameters == List.length items then
                        called parameters body items

                    else
                        Expr kind site (Core.mapChildren inside form)

                _ ->
                    Expr kind site (Core.mapChildren inside form)

        If test yes no ->
            case ( inside test, inside yes, inside no ) of
                ( Expr _ _ (Constant (Bool True)), first, _ ) ->
                    first

                ( Expr _ _ (Constant (Bool False)), _, second ) ->
                    second

                ( condition, first, second ) ->
                    if isTruth True first && (isTruth False second || isTruth True second) then
                        if isTruth True second then
                            first

                        else
                            condition

                    else
                        Expr kind site (If condition first second)

        Match subject tree branches ->
            let
                simplerBranches =
                    List.map (\(Branch parameters body) -> Branch parameters (inside body)) branches
            in
            if List.all (\(Branch _ body) -> isTruth True body) simplerBranches then
                Expr kind site (Constant (Bool True))

            else
                Expr kind site (Match (inside subject) tree simplerBranches)

        _ ->
            Expr kind site (Core.mapChildren inside form)


conditionOf : (GlobalName -> Maybe Expr) -> Form -> Maybe Expr
conditionOf conditions form =
    case form of
        Global name _ ->
            conditions name

        _ ->
            Nothing


{-| A value that is as short as a name for it.
-}
isPlain : Expr -> Bool
isPlain (Expr _ _ form) =
    case form of
        Local _ _ ->
            True

        Global _ _ ->
            True

        Constant _ ->
            True

        Part target _ ->
            isPlain target

        _ ->
            False



-- VALUES


{-| `around` says how tightly what is around it holds: 0 for nothing, 1 to 9 for an operator, 10 for a function.
-}
written : Names -> Int -> Expr -> String
written names around (Expr _ _ form) =
    let
        plain =
            written names 0

        tight =
            written names 10

        within strength text =
            if around > strength then
                "(" ++ text ++ ")"

            else
                text

        fields =
            List.map (\( label, item ) -> label ++ " = " ++ plain item) >> String.join ", "
    in
    case form of
        Constant constant ->
            constantText constant

        Local local _ ->
            Dict.get local names.locals |> Maybe.withDefault "it"

        Global name _ ->
            nameOf name

        External view _ ->
            view

        Constructor { name } _ ->
            name

        Tuple items ->
            "( " ++ String.join ", " (List.map plain items) ++ " )"

        ListOf [] ->
            "[]"

        ListOf items ->
            "[ " ++ String.join ", " (List.map plain items) ++ " ]"

        Record [] ->
            "{}"

        Record parts ->
            "{ " ++ fields parts ++ " }"

        Update target parts ->
            "{ " ++ plain target ++ " | " ++ fields parts ++ " }"

        Part target step ->
            partText (tight target) step

        Lambda parameters body ->
            within 0
                ("\\"
                    ++ String.join " " (List.map .name parameters)
                    ++ " -> "
                    ++ written (naming parameters names) 0 body
                )

        Negate item ->
            within 6 ("-" ++ tight item)

        If test yes no ->
            if isTruth False no then
                within 3 (written names 4 test ++ " && " ++ written names 3 yes)

            else if isTruth True yes then
                within 2 (written names 3 test ++ " || " ++ written names 2 no)

            else if isTruth False yes && isTruth True no then
                within 9 ("not " ++ tight test)

            else
                within 0 ("if " ++ plain test ++ " then " ++ plain yes ++ " else " ++ plain no)

        Let (Group _ bindings) body ->
            let
                named =
                    naming (List.map (\(Binding local name _ _) -> { local = local, name = name }) bindings) names

                meaning (Binding _ name _ bound) =
                    name ++ " = " ++ written named 0 bound
            in
            within 0 ("let " ++ String.join "; " (List.map meaning bindings) ++ " in " ++ written named 0 body)

        Match ((Expr kind _ _) as subject) tree branches ->
            let
                branch index (Branch parameters body) =
                    patternOf kind parameters index tree ++ " -> " ++ written (naming parameters names) 0 body
            in
            within 0 ("case " ++ plain subject ++ " of " ++ String.join "; " (List.indexedMap branch branches))

        Impossible _ ->
            "..."

        Apply function items ->
            applied names around function items


applied : Names -> Int -> Expr -> List Expr -> String
applied names around ((Expr _ _ form) as function) items =
    let
        within strength text =
            if around > strength then
                "(" ++ text ++ ")"

            else
                text

        call =
            within 9 (String.join " " (written names 10 function :: List.map (written names 10) items))

        operatorText ( symbol, strength ) first second =
            [ written names (strength + 1) first, symbol, written names strength second ]
                |> String.join " "
                |> within strength
    in
    case ( form, items ) of
        ( Global name _, [ first, second ] ) ->
            operatorOf name |> Maybe.map (\found -> operatorText found first second) |> Maybe.withDefault call

        ( Global name _, [ item ] ) ->
            case Dict.get (typeName name) names.rules of
                Just text ->
                    within 9 ("`" ++ text ++ "` of " ++ written names 10 item)

                Nothing ->
                    if String.startsWith "$rule/" name.name && String.endsWith ".parts" name.name then
                        within 9 ("the rules inside " ++ written names 10 item)

                    else
                        call

        _ ->
            call


operatorOf : GlobalName -> Maybe ( String, Int )
operatorOf { home, name } =
    if home.name == [ "Basics" ] || home.name == [ "List" ] then
        Dict.get name operators

    else
        Nothing


operators : Dict String ( String, Int )
operators =
    Dict.fromList
        [ ( "eq", ( "==", 4 ) )
        , ( "neq", ( "/=", 4 ) )
        , ( "lt", ( "<", 4 ) )
        , ( "gt", ( ">", 4 ) )
        , ( "le", ( "<=", 4 ) )
        , ( "ge", ( ">=", 4 ) )
        , ( "add", ( "+", 6 ) )
        , ( "sub", ( "-", 6 ) )
        , ( "mul", ( "*", 7 ) )
        , ( "idiv", ( "//", 7 ) )
        , ( "fdiv", ( "/", 7 ) )
        , ( "and", ( "&&", 3 ) )
        , ( "or", ( "||", 2 ) )
        , ( "append", ( "++", 5 ) )
        , ( "cons", ( "::", 5 ) )
        ]


{-| Names of Basics stand alone in a source, and others have the last part of their module in front.
-}
nameOf : GlobalName -> String
nameOf { home, name } =
    case List.reverse home.name of
        last :: _ ->
            if last == "Basics" then
                name

            else
                last ++ "." ++ name

        [] ->
            name


partText : String -> Step -> String
partText target step =
    case step of
        Label label ->
            target ++ "." ++ label

        Item index ->
            "item " ++ String.fromInt (index + 1) ++ " of " ++ target

        Head ->
            "the first of " ++ target

        Tail ->
            "the rest of " ++ target

        Argument { name } index ->
            "part " ++ String.fromInt (index + 1) ++ " of the " ++ name ++ " in " ++ target


constantText : Constant -> String
constantText constant =
    case constant of
        Number text ->
            text

        Bool True ->
            "True"

        Bool False ->
            "False"

        Char text ->
            "'" ++ text ++ "'"

        Text text ->
            "\"" ++ Printing.escaped text ++ "\""

        Unit ->
            "()"



-- PATTERNS


{-| The pattern that leads to a branch, as it can be read from the tests on the way there.
-}
patternOf : Type -> List Core.Parameter -> Int -> Tree -> String
patternOf kind parameters index tree =
    case leavesOf index [] tree of
        ( tests, places ) :: _ ->
            let
                named =
                    List.map2 (\place { name } -> ( stepsOf place, name )) places parameters
            in
            pattern (sizeOf kind) (List.map (Tuple.mapFirst stepsOf) tests) named [] False

        [] ->
            "something else"


leavesOf : Int -> List ( Place, Test ) -> Tree -> List ( List ( Place, Test ), List Place )
leavesOf wanted before tree =
    case tree of
        Leaf index places ->
            if index == wanted then
                [ ( before, places ) ]

            else
                []

        Switch place cases other ->
            List.concatMap (\( test, inside ) -> leavesOf wanted (( place, test ) :: before) inside) cases
                ++ (other |> Maybe.map (leavesOf wanted before) |> Maybe.withDefault [])

        Stuck _ ->
            []


{-| A place without the types on the way, from the outside in.
-}
stepsOf : Place -> List Step
stepsOf =
    let
        go found place =
            case place of
                SubjectPlace ->
                    found

                PartPlace inner step _ ->
                    go (step :: found) inner
    in
    go []


{-| How many items a tuple has.
-}
sizeOf : Type -> Int
sizeOf kind =
    case kind of
        Checked.Tuple items ->
            List.length items

        _ ->
            0


pattern : Int -> List ( List Step, Test ) -> List ( List Step, String ) -> List Step -> Bool -> String
pattern size tests named at isInside =
    let
        below step =
            pattern 0 tests named (at ++ [ step ]) True

        find items =
            items |> List.filter (\( place, _ ) -> place == at) |> List.head |> Maybe.map Tuple.second

        next =
            (List.map Tuple.first tests ++ List.map Tuple.first named)
                |> List.filter (\place -> List.take (List.length at) place == at)
                |> List.filterMap (List.drop (List.length at) >> List.head)

        itemsOf step =
            case step of
                Item index ->
                    Just index

                _ ->
                    Nothing
    in
    case ( find tests, find named ) of
        ( Just (CaseTest case_), _ ) ->
            let
                arguments =
                    List.range 0 (case_.arity - 1) |> List.map (Argument case_ >> below)
            in
            if isInside && case_.arity > 0 then
                "(" ++ String.join " " (case_.name :: arguments) ++ ")"

            else
                String.join " " (case_.name :: arguments)

        ( Just NilTest, _ ) ->
            "[]"

        ( Just ConsTest, _ ) ->
            "(" ++ below Head ++ " :: " ++ below Tail ++ ")"

        ( Just (ConstantTest constant), _ ) ->
            constantText constant

        ( Nothing, Just name ) ->
            name

        ( Nothing, Nothing ) ->
            case List.filterMap itemsOf next |> List.maximum of
                Just last ->
                    "( " ++ (List.range 0 (max last (size - 1)) |> List.map (Item >> below) |> String.join ", ") ++ " )"

                Nothing ->
                    "_"
