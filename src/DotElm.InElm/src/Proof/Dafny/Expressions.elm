module Proof.Dafny.Expressions exposing (World, expression, localName, prelude, variables)

{-| Expressions of Core as Dafny has them. Each comes with what has to be true so that working it out never faults,
which only a function that may fault needs.

A function value takes one argument at a time, as in Elm. A function of the program takes all of them at once.

-}

import Checked exposing (GlobalName, Rule, Scheme, Signature, Type(..), TypeName, VariableInfo, typeName)
import Core
    exposing
        ( Binding(..)
        , Branch(..)
        , Case
        , Constant(..)
        , Definition
        , Expr(..)
        , Form(..)
        , Group(..)
        , Parameter
        , Place(..)
        , Step(..)
        , Test(..)
        , Tree(..)
        , TypeDefinition
        )
import Dict exposing (Dict)
import Proof.Dafny.Held as Held exposing (Callee, Name(..), Names, Solved)
import Proof.Dafny.Types as Types exposing (Equality(..), Told, both, joined, plain)
import Proof.Opened.PlainLists
import Set exposing (Set)
import Types exposing (instantiate, split)


{-| The functions in `partial` may fault, and are named as Dafny has them. Those in `asking` require something, and
those in `comparing` use `==` for values of any type. `externals` has the types of what is not written in Elm. The last
four are for `Held`.
-}
type alias World =
    { definitions : Dict TypeName Definition
    , known : Types.Known
    , partial : Set String
    , asking : Set TypeName
    , comparing : Set TypeName
    , externals : Dict String Scheme
    , types : Dict TypeName TypeDefinition
    , signatures : Dict TypeName Signature
    , isPlain : Bool

    -- The function that is written.
    , own : Maybe TypeName
    }


type alias Written =
    Result String Told


localName : Parameter -> String
localName { name, local } =
    (if name == "" || String.any (\letter -> not (Char.isAlphaNum letter)) name then
        "it"

     else
        name
    )
        ++ "_"
        ++ String.fromInt local


{-| Type variables that only numbers or comparable values can have stand for one type here.
-}
variables : List VariableInfo -> { limited : List Int, others : List Int }
variables quantified =
    let
        ( free, limited ) =
            quantified |> List.partition (\{ constraint } -> constraint == Checked.Unconstrained)
    in
    { limited = List.map .id limited, others = List.map .id free }



-- PUTTING TOGETHER


all : List (Result String value) -> Result String (List value)
all =
    List.foldr (Result.map2 (::)) (Ok [])


needing : String -> Told -> Told
needing fits told =
    { told | fits = both told.fits fits }


typed : World -> Type -> Result String Told
typed world kind =
    Types.textOf world.known kind


{-| The type of a name that has a value. It is not written for a type with an `invariant` of its own: a part of one
doesn't have to keep it.
-}
annotated : World -> List Rule -> Type -> Result String Told
annotated world rules kind =
    if List.isEmpty (Types.ruledIn world.known kind) then
        Types.textWith world.known rules kind

    else
        Ok (plain "")


withKind : String -> Told -> String
withKind name kind =
    if kind.text == "" then
        name

    else
        name ++ ": " ++ kind.text


{-| The same in the place where a name stands for a value.
-}
binding : String -> Told -> Told -> Told -> Told
binding name kind value body =
    let
        before =
            "var " ++ withKind name kind ++ " := " ++ value.text ++ "; "

        inside =
            if body.fits == "true" then
                "true"

            else
                "(" ++ before ++ body.fits ++ ")"

        whole =
            joined (\_ -> "(" ++ before ++ body.text ++ ")") [ kind, value, body ]
    in
    { whole | fits = both value.fits inside }


chosen : Told -> Told -> Told -> Told
chosen test yes no =
    let
        either first second =
            "(if " ++ test.text ++ " then " ++ first ++ " else " ++ second ++ ")"

        whole =
            joined (\_ -> either yes.text no.text) [ test, yes, no ]
    in
    { whole
        | fits =
            both test.fits
                (if yes.fits == "true" && no.fits == "true" then
                    "true"

                 else
                    either yes.fits no.fits
                )
    }


{-| A function value of these parameters.
-}
function : List ( String, Told ) -> Told -> Told
function parameters body =
    let
        one ( name, kind ) inner =
            joined (\_ -> "((" ++ withKind name kind ++ ") => " ++ inner.text ++ ")") [ kind, inner ]
    in
    List.foldr one { body | fits = "true" } parameters



-- EXPRESSIONS


{-| `wanted` has the named rules that the value has to keep.
-}
expression : World -> Names -> List Rule -> Expr -> Written
expression world names wanted (Expr kind _ form) =
    let
        any =
            expression world names []
    in
    case form of
        Constant constant ->
            constantText world kind constant

        Local local types ->
            case Dict.get local names of
                Just (Value text _) ->
                    Ok (plain text)

                Just (ForEveryType quantified value outside) ->
                    Held.withTypes (instantiate quantified types) value
                        |> expression world outside wanted

                Nothing ->
                    Err "a name that is not known"

        Core.Tuple items ->
            items
                |> List.indexedMap (\index -> expression world names (Held.ofItem index wanted))
                |> all
                |> Result.map (joined (\texts -> "(" ++ String.join ", " texts ++ ")"))

        ListOf items ->
            Result.map2 listed
                (Types.textWith world.known wanted kind)
                (List.map (expression world names (Held.ofArgument 0 wanted)) items |> all)

        Core.Record fields ->
            fields
                |> Dict.fromList
                |> Dict.map (\label -> expression world names (Held.ofField label wanted))
                |> Dict.values
                |> all
                |> Result.map (recordOf (List.map Tuple.first fields |> List.sort))

        Update target fields ->
            Result.map2 (updated (List.map Tuple.first fields))
                (any target)
                (fields
                    |> List.map (\( label, value ) -> expression world names (Held.ofField label wanted) value)
                    |> all
                )

        Lambda parameters body ->
            let
                ( inner, left ) =
                    Held.lambdaNames localName wanted parameters names
            in
            Result.map2 function
                (parameters |> List.map (parameterOf world inner) |> all)
                (expression world inner left body)

        Apply head items ->
            apply world names wanted head items

        Negate item ->
            any item |> Result.andThen (negated world kind)

        If condition yes no ->
            Result.map3 chosen (any condition) (expression world names wanted yes) (expression world names wanted no)

        Let (Group False bindings) body ->
            letIn world names wanted bindings body

        Let (Group True _) _ ->
            Err "a function inside another one that calls itself is not written out"

        Match subject tree branches ->
            matched world names wanted subject tree branches

        Part target step ->
            any target |> Result.map (\told -> { told | text = told.text ++ stepText step })

        Impossible reason ->
            Err reason

        Global _ _ ->
            apply world names wanted (Expr kind 0 form) []

        External _ _ ->
            apply world names wanted (Expr kind 0 form) []

        Constructor _ _ ->
            apply world names wanted (Expr kind 0 form) []


recordOf : List String -> List Told -> Told
recordOf labels values =
    let
        data =
            Types.recordData labels

        whole =
            joined (\texts -> data.text ++ "(" ++ String.join ", " texts ++ ")") values
    in
    { whole | declares = Dict.union data.declares whole.declares }


updated : List String -> Told -> List Told -> Told
updated labels target values =
    let
        change label value =
            Types.fieldName label ++ " := " ++ value
    in
    joined
        (\_ ->
            String.concat
                [ target.text, ".(", List.map2 change labels (List.map .text values) |> String.join ", ", ")" ]
        )
        (target :: values)


negated : World -> Type -> Told -> Written
negated world kind told =
    if isInt world kind then
        joined (\_ -> "(-" ++ told.text ++ ")") [ told ]
            |> needing ("Fits(-(" ++ told.text ++ " as int))")
            |> Ok

    else
        typed world kind
            |> Result.map
                (\float ->
                    joined (\_ -> "FloatNegate(" ++ told.text ++ ")")
                        [ float
                            |> declaring "FloatNegate"
                                ("ghost function FloatNegate(x: " ++ float.text ++ "): " ++ float.text)
                        , told
                        ]
                )


declaring : String -> String -> Told -> Told
declaring name text told =
    { told | declares = Dict.insert name text told.declares }


isInt : World -> Type -> Bool
isInt world kind =
    (typed world kind |> Result.map .text) == Ok "Int"


{-| Whole numbers and characters have an order that Dafny knows.
-}
isOrdered : World -> Type -> Bool
isOrdered world kind =
    List.member (typed world kind |> Result.map .text) [ Ok "Int", Ok "Char" ]


constantText : World -> Type -> Constant -> Written
constantText world kind constant =
    case constant of
        Number text ->
            if isInt world kind then
                if String.startsWith "-" text then
                    Ok (plain ("(" ++ text ++ ")"))

                else
                    Ok (plain text)

            else
                -- Nothing is known of it but that it is the same number each time.
                typed world kind
                    |> Result.map
                        (\float ->
                            let
                                name =
                                    "Float" ++ Types.readable text
                            in
                            declaring name ("ghost function " ++ name ++ "(): " ++ float.text) float
                                |> (\told -> { told | text = name ++ "()" })
                        )

        Bool True ->
            Ok (plain "true")

        Bool False ->
            Ok (plain "false")

        Core.Unit ->
            Ok (plain "()")

        Char text ->
            String.toList text
                |> List.head
                |> Maybe.map (Char.toCode >> String.fromInt >> plain)
                |> Result.fromMaybe "a character that is not there"

        Text "" ->
            Ok (plain "EmptyText()")

        Text text ->
            String.toList text
                |> List.concatMap (Char.toCode >> units)
                |> List.map String.fromInt
                |> String.join ", "
                |> (\numbers -> Ok (plain ("[" ++ numbers ++ "]")))


{-| A character as a text holds it: in two parts when its number is larger than 16 bits.
-}
units : Int -> List Int
units code =
    if code < 0x00010000 then
        [ code ]

    else
        [ 0xD800 + (code - 0x00010000) // 1024, 0xDC00 + modBy 1024 (code - 0x00010000) ]


listed : Told -> List Told -> Told
listed kind items =
    let
        onto item rest =
            "List.Cons(" ++ item.text ++ ", " ++ rest ++ ")"
    in
    joined (\_ -> List.foldr onto (kind.text ++ ".Nil") items) (kind :: items)


parameterOf : World -> Names -> Parameter -> Result String ( String, Told )
parameterOf world names parameter =
    Types.textWith world.known (rulesOf names parameter) parameter.kind |> Result.map (Tuple.pair (localName parameter))


rulesOf : Names -> Parameter -> List Rule
rulesOf names { local } =
    case Dict.get local names of
        Just (Value _ rules) ->
            rules

        _ ->
            []


letIn : World -> Names -> List Rule -> List Binding -> Expr -> Written
letIn world names wanted bindings body =
    case bindings of
        [] ->
            expression world names wanted body

        (Binding local name quantified ((Expr kind _ form) as value)) :: rest ->
            let
                written =
                    localName { local = local, name = name, kind = kind }

                rules =
                    Held.held world names value

                further inner =
                    letIn world (Dict.insert local inner names) wanted rest body
            in
            case ( quantified, form ) of
                ( [], _ ) ->
                    Result.map3 (binding written)
                        (annotated world rules kind)
                        (expression world names rules value)
                        (further (Value written rules))

                -- It is made in each place that uses it, and to make a function never faults.
                ( _, Lambda _ _ ) ->
                    further (ForEveryType quantified value names)

                _ ->
                    Err "a value in a let that works for every type is not written out"



-- CALLS


{-| What is called, with what is found of its type variables and the arguments.
-}
type alias Call =
    { head : Callee, solved : Solved, items : List Told, kind : Type }


apply : World -> Names -> List Rule -> Expr -> List Expr -> Written
apply world names wanted head arguments =
    case inOrder head arguments of
        Just ( last, first ) ->
            apply world names wanted last first

        Nothing ->
            applyTo world names wanted head arguments


{-| `(first >> second) value` is `second (first value)`. So Dafny sees what each of them is given: as a value, a
function has to be one that takes everything.
-}
inOrder : Expr -> List Expr -> Maybe ( Expr, List Expr )
inOrder (Expr _ site form) arguments =
    let
        through first second value rest =
            let
                (Expr kind _ _) =
                    first
            in
            case kind of
                Function _ between ->
                    Just ( second, Expr between site (Apply first [ value ]) :: rest )

                _ ->
                    Nothing

        isOfBasics { home, name } wanted =
            String.startsWith "elm/core@" home.package && home.name == [ "Basics" ] && name == wanted
    in
    case ( form, arguments ) of
        ( Apply inner before, _ ) ->
            inOrder inner (before ++ arguments)

        ( Global name _, first :: second :: value :: rest ) ->
            if isOfBasics name "composeR" then
                through first second value rest

            else if isOfBasics name "composeL" then
                through second first value rest

            else
                Nothing

        _ ->
            Nothing


applyTo : World -> Names -> List Rule -> Expr -> List Expr -> Written
applyTo world names wanted ((Expr kind _ form) as head) arguments =
    let
        withHead found =
            let
                solved =
                    Held.solve world names found wanted arguments
            in
            List.map2 (expression world names)
                (Held.argumentRules found solved ++ List.repeat (List.length arguments) [])
                arguments
                |> all
                |> Result.map (\items -> { head = found, solved = solved, items = items, kind = kind })

        withoutHead () =
            case arguments of
                [] ->
                    expression world names wanted head

                _ ->
                    Result.map2 (\items function_ -> called items function_)
                        (List.map2 (expression world names)
                            (Held.taken (List.length arguments) (Held.held world names head))
                            arguments
                            |> all
                        )
                        (expression world names [] head)
    in
    case ( form, Held.headOf world head |> Maybe.map (Held.stretched (List.length arguments)) ) of
        ( Global name types, Just found ) ->
            case Dict.get (typeName name) world.definitions of
                Nothing ->
                    Err (name.name ++ " is not written in Elm")

                Just { quantified, body } ->
                    withHead found
                        |> Result.andThen (callGlobal world name (List.map2 Tuple.pair quantified types) body)

        ( External view types, Just found ) ->
            withHead found |> Result.andThen (primitive world view types)

        ( Constructor constructor types, Just found ) ->
            withHead found |> Result.andThen (construct world constructor types)

        ( Global name _, Nothing ) ->
            Err (name.name ++ " is not written in Elm")

        ( External view _, Nothing ) ->
            Err (view ++ " is not written in Elm")

        ( Constructor { name } _, Nothing ) ->
            Err (name ++ " is not written out yet")

        _ ->
            withoutHead ()


{-| A call of a function value.
-}
called : List Told -> Told -> Told
called items head =
    joined (\_ -> head.text ++ (items |> List.map (\{ text } -> "(" ++ text ++ ")") |> String.concat)) (head :: items)


{-| `make` has all arguments. With fewer it is a function of those that are missing, and with more what it gives is
called with the rest.
-}
filled : World -> Int -> Call -> (List Told -> Written) -> Written
filled world arity { head, solved, items, kind } make =
    let
        count =
            List.length items

        missing =
            List.map2 Tuple.pair
                (split kind |> Tuple.first |> List.take arity)
                (Held.argumentRules head solved ++ List.repeat arity [])
                |> List.drop count

        name index =
            "more" ++ String.fromInt (index + count)
    in
    if List.isEmpty missing then
        make (List.take arity items) |> Result.map (called (List.drop arity items))

    else
        missing
            |> List.indexedMap
                (\index ( one, rules ) ->
                    Types.textWith world.known rules one |> Result.map (Tuple.pair (name index))
                )
            |> all
            |> Result.andThen
                (\parameters ->
                    make (items ++ List.map (Tuple.first >> plain) parameters) |> Result.map (function parameters)
                )


callGlobal : World -> GlobalName -> List ( VariableInfo, Type ) -> Expr -> Call -> Written
callGlobal world name types ((Expr _ _ form) as body) whole =
    case form of
        External view inner ->
            let
                given =
                    List.map (instantiate (List.map Tuple.first types) (List.map Tuple.second types)) inner

                -- What is outside of Elm has type variables of its own.
                solved =
                    Dict.get view world.externals
                        |> Maybe.map .variables
                        |> Maybe.withDefault []
                        |> List.map2 (\one { id } -> ( id, Held.push whole.solved one )) inner
                        |> Dict.fromList
            in
            primitive world
                view
                given
                { whole | solved = solved, head = Held.headOf world body |> Maybe.withDefault whole.head }

        _ ->
            let
                limited =
                    types
                        |> List.filter (\( { constraint }, _ ) -> constraint /= Checked.Unconstrained)
                        |> List.map (Tuple.second >> typed world >> Result.map .text)

                isForTexts =
                    not (List.isEmpty limited) && List.all ((==) (Ok "Text")) limited

                ( key, ownName ) =
                    if isForTexts then
                        ( Types.forTexts (typeName name), Types.nameOf name ++ "'Text" )

                    else
                        ( typeName name, Types.nameOf name )

                free =
                    types
                        |> List.filter (\( { constraint }, _ ) -> constraint == Checked.Unconstrained)
                        |> List.map (Tuple.mapFirst .id)

                compares =
                    Set.member (typeName name) world.comparing
                        && List.any (\( _, given ) -> Types.equalityOf world.known given /= Same) free

                call given items =
                    let
                        made suffix =
                            joined (\texts -> ownName ++ suffix ++ given.text ++ "(" ++ String.join ", " texts ++ ")")
                                items

                        told =
                            joined (\_ -> (made "").text) [ given, made "" ]

                        duties =
                            if Set.member (typeName name) world.asking then
                                1

                            else
                                0
                    in
                    { told
                        | uses = Set.insert key told.uses
                        , duties = told.duties + duties
                        , fits =
                            if Set.member ownName world.partial then
                                both told.fits (made "_ends").text

                            else
                                told.fits
                    }
            in
            if not (isForTexts || List.all ((==) (Ok "Int")) limited) then
                Err (name.name ++ " is only written out for Int and texts")

            else if compares then
                Err (name.name ++ " compares values, and nothing is known of == for these")

            else if world.own == Just (typeName name) && List.isEmpty types && isDecoder whole.kind then
                later world ownName whole

            else
                typeArguments world whole.solved free
                    |> Result.andThen (\given -> filled world (arityOf body) whole (call given >> Ok))


{-| A decoder that uses itself, as it is where it is used. Each value that it gives was made with fewer steps, so what
the type says of these values holds there too. To Dafny it is another function, as it would ask what gets smaller.
-}
later : World -> String -> Call -> Written
later world ownName { head, solved, kind } =
    Types.textWith world.known (Held.resultAfter 0 head solved) kind
        |> Result.map
            (\told ->
                declaring (ownName ++ "_later") ("ghost function " ++ ownName ++ "_later(): " ++ told.text) told
                    |> (\whole -> { whole | text = ownName ++ "_later()" })
            )


isDecoder : Type -> Bool
isDecoder kind =
    case kind of
        Named { home, name } [ _ ] ->
            String.startsWith "elm/json@" home.package && name == "Decoder"

        _ ->
            False


typeArguments : World -> Solved -> List ( Int, Type ) -> Result String Told
typeArguments world solved types =
    types
        |> List.map (\( id, kind ) -> Types.textWith world.known (Dict.get id solved |> Maybe.withDefault []) kind)
        |> all
        |> Result.map
            (joined
                (\texts ->
                    if List.isEmpty texts then
                        ""

                    else
                        "<" ++ String.join ", " texts ++ ">"
                )
            )


arityOf : Expr -> Int
arityOf (Expr _ _ form) =
    case form of
        Lambda parameters _ ->
            List.length parameters

        _ ->
            0


construct : World -> Case -> List Type -> Call -> Written
construct world { owner, name, arity } types ({ head, solved, kind } as call) =
    let
        written items given =
            joined
                (\_ ->
                    String.concat
                        [ Types.everyOf world.known owner
                        , given.text
                        , "."
                        , name
                        , if arity == 0 then
                            ""

                          else
                            "(" ++ String.join ", " (List.map .text items) ++ ")"
                        ]
                )
                (given :: items)

        -- This says whether the type can be written at all.
        result =
            typed world (Tuple.second (split kind))
    in
    filled world arity call <|
        \items ->
            Result.map2
                (\one given ->
                    { given
                        | uses = Set.union one.uses given.uses
                        , declares = Dict.union one.declares given.declares
                    }
                )
                result
                (typeArguments world solved (List.map2 Tuple.pair head.variables types))
                |> Result.map (written items)



-- WHAT IS NOT WRITTEN IN ELM


primitive : World -> String -> List Type -> Call -> Written
primitive world view types ({ kind } as call) =
    let
        ( kinds, _ ) =
            split kind

        first =
            List.head kinds |> Maybe.withDefault Checked.Unit

        infix sign =
            joined (\texts -> "(" ++ String.join (" " ++ sign ++ " ") texts ++ ")")

        calculated sign whole =
            infix sign whole
                |> needing
                    ("Fits("
                        ++ (whole |> List.map (\{ text } -> text ++ " as int") |> String.join (" " ++ sign ++ " "))
                        ++ ")"
                    )
                |> Ok

        divided name whole =
            let
                texts =
                    "(" ++ String.join ", " (List.map .text whole) ++ ")"
            in
            joined (\_ -> name ++ texts) whole |> needing (name ++ "Ends" ++ texts) |> Ok

        two make =
            filled world 2 call make

        otherwise =
            unknown world view types call
    in
    case Dict.get view operators of
        Just (Calculates sign) ->
            if isInt world first then
                two (calculated sign)

            else
                otherwise

        Just (Divides name) ->
            two (divided name)

        Just (Orders sign) ->
            if isOrdered world first then
                two (infix sign >> Ok)

            else
                otherwise

        Just Differs ->
            two (infix "!=" >> Ok)

        Just (Equals isSame) ->
            case Types.equalityOf world.known first of
                Same ->
                    two
                        (infix
                            (if isSame then
                                "=="

                             else
                                "!="
                            )
                            >> Ok
                        )

                Unknown ->
                    two (sameness isSame >> Ok)

                Fault ->
                    Err "functions can't be compared"

        Just (Stops sign before) ->
            two (stopping sign before >> Ok)

        Nothing ->
            case ( view, first ) of
                ( "Elm.Kernel.Basics.not", _ ) ->
                    filled world 1 call (joined (\texts -> "(!" ++ String.concat texts ++ ")") >> Ok)

                ( "Elm.Kernel.List.cons", _ ) ->
                    two (joined (\texts -> "List.Cons(" ++ String.join ", " texts ++ ")") >> Ok)

                ( "Elm.Kernel.Utils.append", Named _ [ item ] ) ->
                    joinedLists world item call

                ( "Elm.Kernel.Utils.append", _ ) ->
                    two (infix "+" >> Ok)

                ( "Elm.Kernel.String.append", _ ) ->
                    two (infix "+" >> Ok)

                ( "Elm.Kernel.String.length", _ ) ->
                    filled world 1 call (joined (\texts -> "TextLength(" ++ String.concat texts ++ ")") >> Ok)

                ( "Elm.Kernel.Utils.compare", _ ) ->
                    if isOrdered world first then
                        two (ordering world (Tuple.second (split kind)))

                    else
                        otherwise

                _ ->
                    otherwise


joinedLists : World -> Type -> Call -> Written
joinedLists world item ({ kind } as call) =
    let
        append =
            Proof.Opened.PlainLists.append
    in
    case ( Dict.get (typeName append) world.definitions, Held.headOf world (Expr kind 0 (Global append [ item ])) ) of
        ( Just { quantified, body }, Just head ) ->
            callGlobal world
                append
                (List.map (\one -> ( one, item )) quantified)
                body
                { call | head = head, solved = appended call head }

        _ ->
            Err "lists can't be joined here"


{-| A function of which Dafny is only told that it gives the same each time, and doesn't fault.
-}
unknown : World -> String -> List Type -> Call -> Written
unknown world view types call =
    case ( neverFaults view, Dict.get view world.externals ) of
        ( True, Just scheme ) ->
            let
                name =
                    String.split "." view |> List.filter ((/=) "Elm") |> List.map Types.readable |> String.join "_"

                ( takes, gives ) =
                    split scheme.body

                known =
                    world.known

                free =
                    { world | known = { known | limited = Dict.empty, loose = Set.empty } }

                given =
                    if List.isEmpty scheme.variables then
                        ""

                    else
                        "<" ++ String.join ", " (List.map (\{ id } -> "a" ++ String.fromInt id) scheme.variables) ++ ">"

                heading texts =
                    case List.reverse texts of
                        result :: before ->
                            String.concat
                                [ "ghost function "
                                , name
                                , given
                                , "("
                                , List.reverse before
                                    |> List.indexedMap (\index text -> "x" ++ String.fromInt index ++ ": " ++ text)
                                    |> String.join ", "
                                , "): "
                                , result
                                ]

                        [] ->
                            ""

                called_ arguments declared whole =
                    joined
                        (\texts ->
                            name ++ arguments.text ++ "(" ++ String.join ", " (List.drop 1 texts) ++ ")"
                        )
                        (arguments :: whole)
                        |> (\told ->
                                { told
                                    | uses = Set.union declared.uses told.uses
                                    , declares =
                                        Dict.union declared.declares told.declares |> Dict.insert name declared.text
                                }
                           )
            in
            takes
                ++ [ gives ]
                |> List.map (typed free)
                |> all
                |> Result.map (joined heading)
                |> Result.map2 Tuple.pair
                    (List.map2 (.id >> Tuple.pair) scheme.variables types |> typeArguments world call.solved)
                |> Result.map2 (\_ both_ -> both_)
                    (Types.textWith world.known
                        (Held.resultAfter (List.length takes) call.head call.solved)
                        (afterArguments (List.length takes) call.kind)
                    )
                |> Result.andThen
                    (\( arguments, declared ) ->
                        filled world (List.length takes) call (called_ arguments declared >> Ok)
                    )

        _ ->
            Err (view ++ " is not written in Elm")


afterArguments : Int -> Type -> Type
afterArguments count kind =
    case ( count > 0, kind ) of
        ( True, Function _ result ) ->
            afterArguments (count - 1) result

        _ ->
            kind


{-| These give a result for everything they can be given.
-}
neverFaults : String -> Bool
neverFaults view =
    let
        calculates =
            [ "acos", "add", "asin", "atan", "atan2", "cos", "e", "fdiv", "isInfinite", "isNaN", "log", "mul", "pi" ]
                ++ [ "sin", "sqrt", "sub", "tan", "toFloat" ]
    in
    case String.split "." view of
        [ "Elm", "Kernel", home, name ] ->
            List.member home [ "Char", "Json", "Platform", "Scheduler", "String", "Utils" ]
                || (home == "Basics" && List.member name calculates)
                || (home == "List" && name /= "cons")
                || (home == "Process" && name == "sleep")

        _ ->
            -- What a library asks of the program that it is in, as `Task.perform` does.
            String.startsWith "manager:" view


{-| `++` of two lists is a function for the type of the items, and here it is called with the type of the lists.
-}
appended : Call -> Callee -> Solved
appended { head, solved } append =
    Held.resultAfter 2 head solved
        |> Held.ofArgument 0
        |> (\rules -> List.map (\id -> ( id, rules )) append.variables |> Dict.fromList)


sameness : Bool -> List Told -> Told
sameness isSame whole =
    joined
        (\texts ->
            (if isSame then
                "Same("

             else
                "!Same("
            )
                ++ String.join ", " texts
                ++ ")"
        )
        whole


ordering : World -> Type -> List Told -> Written
ordering world kind whole =
    case ( whole, kind ) of
        ( [ first, second ], Named order _ ) ->
            typed world kind
                |> Result.map
                    (\told ->
                        joined
                            (\_ ->
                                String.concat
                                    [ "(if "
                                    , first.text
                                    , " < "
                                    , second.text
                                    , " then "
                                    , Types.nameOf order
                                    , ".LT else if "
                                    , first.text
                                    , " == "
                                    , second.text
                                    , " then "
                                    , Types.nameOf order
                                    , ".EQ else "
                                    , Types.nameOf order
                                    , ".GT)"
                                    ]
                            )
                            [ told, first, second ]
                    )

        _ ->
            Err "an order of something else than two values"


{-| The second is only worked out when the first doesn't say the answer.
-}
stopping : String -> String -> List Told -> Told
stopping sign before whole =
    let
        made =
            joined (\texts -> "(" ++ String.join (" " ++ sign ++ " ") texts ++ ")") whole
    in
    case whole of
        [ first, second ] ->
            if second.fits == "true" then
                made

            else
                { made | fits = both first.fits ("(" ++ first.text ++ " " ++ before ++ " " ++ second.fits ++ ")") }

        _ ->
            made


type Operator
    = Calculates String
    | Divides String
    | Orders String
    | Equals Bool
    | Differs
    | Stops String String


operators : Dict String Operator
operators =
    Dict.fromList
        [ ( "Elm.Kernel.Basics.add", Calculates "+" )
        , ( "Elm.Kernel.Basics.sub", Calculates "-" )
        , ( "Elm.Kernel.Basics.mul", Calculates "*" )
        , ( "Elm.Kernel.Basics.idiv", Divides "Divide" )
        , ( "Elm.Kernel.Basics.modBy", Divides "ModBy" )
        , ( "Elm.Kernel.Basics.remainderBy", Divides "RemainderBy" )
        , ( "Elm.Kernel.Utils.lt", Orders "<" )
        , ( "Elm.Kernel.Utils.le", Orders "<=" )
        , ( "Elm.Kernel.Utils.gt", Orders ">" )
        , ( "Elm.Kernel.Utils.ge", Orders ">=" )
        , ( "Elm.Kernel.Basics.and", Stops "&&" "==>" )
        , ( "Elm.Kernel.Basics.or", Stops "||" "||" )
        , ( "Elm.Kernel.Basics.xor", Differs )
        , ( "Elm.Kernel.Utils.equal", Equals True )
        , ( "Elm.Kernel.Utils.notEqual", Equals False )
        ]


{-| Dafny divides so that the rest is never negative. Elm rounds `//` toward 0, and `modBy` has the sign of the divisor.

A text is made of parts of 16 bits, as in Elm. `Same` is `==` for values of which Dafny is not told when they are equal.

-}
prelude : String
prelude =
    """newtype Int = x: int | -0x8000_0000_0000_0000 <= x < 0x8000_0000_0000_0000
newtype Char = x: int | 0 <= x < 0x11_0000
newtype Unit = x: int | 0 <= x < 0x1_0000
type Text = seq<Unit>
datatype List<+a> = Nil | Cons(head: a, tail: List<a>)
ghost predicate Fits(x: int) { -0x8000_0000_0000_0000 <= x < 0x8000_0000_0000_0000 }
ghost function Size(x: int): int { if x < 0 then -x else x }
ghost function Quotient(x: int, y: int): int
  requires y != 0
{ if (x < 0) == (y < 0) then Size(x) / Size(y) else -(Size(x) / Size(y)) }
ghost predicate DivideEnds(x: Int, y: Int) { y == 0 || Fits(Quotient(x as int, y as int)) }
ghost function Divide(x: Int, y: Int): Int
  requires DivideEnds(x, y)
{ if y == 0 then 0 else Quotient(x as int, y as int) as Int }
ghost predicate ModByEnds(y: Int, x: Int) { y != 0 }
ghost function ModBy(y: Int, x: Int): Int
  requires ModByEnds(y, x)
{ var rest := x as int % y as int; (if y > 0 || rest == 0 then rest else rest + y as int) as Int }
ghost predicate RemainderByEnds(y: Int, x: Int) { y != 0 }
ghost function RemainderBy(y: Int, x: Int): Int
  requires RemainderByEnds(y, x)
{ var rest := Size(x as int) % Size(y as int); (if x < 0 then -rest else rest) as Int }
ghost function EmptyText(): Text { [] }
ghost function TextLength(text: Text): Int
  ensures TextLength(text) >= 0
  ensures Fits(|text|) ==> TextLength(text) as int == |text|
ghost predicate Same<a>(x: a, y: a)
"""



-- MATCHES


{-| The subject of a match: one text, or one for each item when it is written as a tuple.
-}
type Subject
    = Whole String
    | Items (List String)


matched : World -> Names -> List Rule -> Expr -> Tree -> List Branch -> Written
matched world names wanted ((Expr kind _ form) as subject) tree branches =
    let
        named index ((Expr itemKind _ itemForm) as item) =
            case itemForm of
                Local local _ ->
                    case Dict.get local names of
                        Just (Value text _) ->
                            ( text, Nothing )

                        _ ->
                            new index itemKind item

                _ ->
                    new index itemKind item

        new index itemKind item =
            let
                name =
                    "subject" ++ String.fromInt index
            in
            ( name, Just ( name, itemKind, item ) )

        ( parts, make ) =
            case form of
                Core.Tuple items ->
                    ( List.indexedMap named items, Items )

                _ ->
                    ( [ named 0 subject ], String.concat >> Whole )

        bound ( name, itemKind, item ) rest =
            let
                rules =
                    Held.held world names item
            in
            Result.map3 (binding name) (annotated world rules itemKind) (expression world names rules item) rest

        scene =
            { kind = kind
            , rules = Held.held world names subject
            , subject = make (List.map Tuple.first parts)
            , branches = branches
            , wanted = wanted
            }
    in
    parts
        |> List.filterMap Tuple.second
        |> List.foldr bound (branching world names scene tree)


{-| `rules` are those of the subject, and `wanted` those of the result.
-}
type alias Scene =
    { kind : Type, rules : List Rule, subject : Subject, branches : List Branch, wanted : List Rule }


branching : World -> Names -> Scene -> Tree -> Written
branching world names ({ kind, subject, branches } as scene) tree =
    case tree of
        Leaf index places ->
            case branches |> List.drop index |> List.head of
                Just (Branch parameters body) ->
                    leaf world names scene (List.map2 Tuple.pair parameters places) body

                Nothing ->
                    Err "a branch that is not there"

        Switch place cases otherwise ->
            let
                further =
                    branching world names scene
            in
            placeText subject place
                |> Result.andThen (\at -> switching world (kindOf kind place) at further cases otherwise)

        Stuck reason ->
            Err reason


leaf : World -> Names -> Scene -> List ( Parameter, Place ) -> Expr -> Written
leaf world names { kind, rules, subject, wanted } places body =
    let
        rulesAt place =
            Held.fromPlace world kind rules place

        bound ( parameter, place ) rest =
            Result.map3 (binding (localName parameter))
                (annotated world (rulesAt place) parameter.kind)
                (placeText subject place |> Result.map plain)
                rest

        inside =
            List.foldl
                (\( parameter, place ) -> Dict.insert parameter.local (Value (localName parameter) (rulesAt place)))
                names
                places
    in
    expression world inside wanted body
        |> (\inner -> List.foldr bound inner places)


switching : World -> Type -> String -> (Tree -> Written) -> List ( Test, Tree ) -> Maybe Tree -> Written
switching world kind at go cases otherwise =
    case ( cases, otherwise ) of
        ( [], Just tree ) ->
            go tree

        ( [ ( _, tree ) ], Nothing ) ->
            go tree

        ( ( test, tree ) :: rest, _ ) ->
            Result.map3 chosen
                (testText world kind at test)
                (go tree)
                (switching world kind at go rest otherwise)

        ( [], Nothing ) ->
            Err "a match without a branch"


testText : World -> Type -> String -> Test -> Written
testText world kind at test =
    case test of
        CaseTest { name } ->
            Ok (plain (at ++ "." ++ name ++ "?"))

        NilTest ->
            Ok (plain (at ++ ".Nil?"))

        ConsTest ->
            Ok (plain (at ++ ".Cons?"))

        ConstantTest constant ->
            constantText world kind constant
                |> Result.map (\told -> { told | text = "(" ++ at ++ " == " ++ told.text ++ ")" })


kindOf : Type -> Place -> Type
kindOf kind place =
    case place of
        SubjectPlace ->
            kind

        PartPlace _ _ inner ->
            inner


placeText : Subject -> Place -> Result String String
placeText subject place =
    case ( place, subject ) of
        ( SubjectPlace, Whole text ) ->
            Ok text

        ( SubjectPlace, Items texts ) ->
            Ok ("(" ++ String.join ", " texts ++ ")")

        ( PartPlace SubjectPlace (Item index) _, Items texts ) ->
            List.drop index texts |> List.head |> Result.fromMaybe "a part that is not there"

        ( PartPlace outer step _, _ ) ->
            placeText subject outer |> Result.map (\text -> text ++ stepText step)


stepText : Step -> String
stepText step =
    case step of
        Item index ->
            "." ++ String.fromInt index

        Head ->
            ".head"

        Tail ->
            ".tail"

        Argument { name } index ->
            "." ++ name ++ "_" ++ String.fromInt index

        Label label ->
            "." ++ Types.fieldName label
