module Proof.Dafny.Expressions exposing (Names, Told, World, both, expression, localName, prelude, variables)

{-| Expressions of Core as Dafny has them. Each comes with what has to be true so that working it out never faults,
which only a function that may fault needs.

A function value takes one argument at a time, as in Elm. A function of the program takes all of them at once.

-}

import Checked exposing (GlobalName, Type(..), TypeName, VariableInfo, typeName)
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
        )
import Dict exposing (Dict)
import Proof.Dafny.Types as Types
import Proof.Opened.PlainLists
import Set exposing (Set)
import Types exposing (split)


{-| The functions in `partial` may fault, and are named as Dafny has them. Those in `asking` require something.
-}
type alias World =
    { definitions : Dict TypeName Definition, known : Types.Known, partial : Set String, asking : Set TypeName }


type alias Names =
    Dict Int String


{-| `fits` is a condition, `uses` has the functions that it calls and `types` the types that it mentions. `duties` is
how many calls have to meet what a function requires.
-}
type alias Told =
    { text : String, fits : String, uses : Set TypeName, types : Set TypeName, duties : Int }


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


{-| Type variables that only numbers or comparable values can have are for `Int` here.
-}
variables : List VariableInfo -> { ints : Set Int, others : List Int }
variables quantified =
    let
        ( free, limited ) =
            quantified |> List.partition (\{ constraint } -> constraint == Checked.Unconstrained)
    in
    { ints = List.map .id limited |> Set.fromList, others = List.map .id free }



-- PUTTING TOGETHER


plain : String -> Told
plain text =
    { text = text, fits = "true", uses = Set.empty, types = Set.empty, duties = 0 }


both : String -> String -> String
both first second =
    if first == "true" then
        second

    else if second == "true" then
        first

    else
        "(" ++ first ++ " && " ++ second ++ ")"


{-| What is made of several, which are all worked out.
-}
joined : (List String -> String) -> List Told -> Told
joined make parts =
    { text = make (List.map .text parts)
    , fits = parts |> List.map .fits |> List.foldr both "true"
    , uses = parts |> List.map .uses |> List.foldl Set.union Set.empty
    , types = parts |> List.map .types |> List.foldl Set.union Set.empty
    , duties = parts |> List.map .duties |> List.sum
    }


all : List (Result String value) -> Result String (List value)
all =
    List.foldr (Result.map2 (::)) (Ok [])


needing : String -> Told -> Told
needing fits told =
    { told | fits = both told.fits fits }


typed : World -> Type -> Result String Told
typed world kind =
    Types.textOf world.known kind
        |> Result.map (plain >> (\told -> { told | types = Types.typesIn kind }))


{-| The same in the place where a name stands for a value.
-}
binding : String -> Told -> Told -> Told -> Told
binding name kind value body =
    let
        before =
            "var " ++ name ++ ": " ++ kind.text ++ " := " ++ value.text ++ "; "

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
            joined (\_ -> "((" ++ name ++ ": " ++ kind.text ++ ") => " ++ inner.text ++ ")") [ kind, inner ]
    in
    List.foldr one { body | fits = "true" } parameters



-- EXPRESSIONS


expression : World -> Names -> Expr -> Written
expression world names (Expr kind _ form) =
    let
        inside =
            expression world names
    in
    case form of
        Constant constant ->
            constantText world kind constant |> Result.map plain

        Local local _ ->
            Dict.get local names |> Result.fromMaybe "a name that is not known" |> Result.map plain

        Core.Tuple items ->
            List.map inside items |> all |> Result.map (joined (\texts -> "(" ++ String.join ", " texts ++ ")"))

        ListOf items ->
            Result.map2 listed (typed world kind) (List.map inside items |> all)

        Lambda parameters body ->
            Result.map2 function
                (parameters |> List.map (parameterOf world) |> all)
                (expression world (withParameters parameters names) body)

        Apply head items ->
            List.map inside items |> all |> Result.andThen (apply world names head)

        Negate item ->
            inside item
                |> Result.andThen
                    (\told ->
                        onInt world
                            [ kind ]
                            (joined (\_ -> "(-" ++ told.text ++ ")") [ told ]
                                |> needing ("Fits(-(" ++ told.text ++ " as int))")
                            )
                    )

        If condition yes no ->
            Result.map3 chosen (inside condition) (inside yes) (inside no)

        Let (Group False bindings) body ->
            letIn world names bindings body

        Let (Group True _) _ ->
            Err "a function inside another one that calls itself is not written out"

        Match subject tree branches ->
            matched world names subject tree branches

        Part target step ->
            Result.map2 (\told after -> { told | text = told.text ++ after }) (inside target) (stepText step)

        Impossible reason ->
            Err reason

        _ ->
            if isFunctionLike form then
                apply world names (Expr kind 0 form) []

            else
                Err "records are not written out yet"


{-| Whether it names something that can be called.
-}
isFunctionLike : Form -> Bool
isFunctionLike form =
    case form of
        Global _ _ ->
            True

        External _ _ ->
            True

        Constructor _ _ ->
            True

        _ ->
            False


constantText : World -> Type -> Constant -> Result String String
constantText world kind constant =
    case constant of
        Number text ->
            if Types.textOf world.known kind /= Ok "Int" then
                Err "a number that is no Int is not written out"

            else if String.startsWith "-" text then
                Ok ("(" ++ text ++ ")")

            else
                Ok text

        Bool True ->
            Ok "true"

        Bool False ->
            Ok "false"

        Core.Unit ->
            Ok "()"

        Char _ ->
            Err "characters are not written out yet"

        Text _ ->
            Err "texts are not written out yet"


listed : Told -> List Told -> Told
listed kind items =
    let
        onto item rest =
            "List.Cons(" ++ item.text ++ ", " ++ rest ++ ")"
    in
    joined (\_ -> List.foldr onto (kind.text ++ ".Nil") items) (kind :: items)


parameterOf : World -> Parameter -> Result String ( String, Told )
parameterOf world parameter =
    typed world parameter.kind |> Result.map (Tuple.pair (localName parameter))


withParameters : List Parameter -> Names -> Names
withParameters parameters names =
    List.foldl (\parameter -> Dict.insert parameter.local (localName parameter)) names parameters


letIn : World -> Names -> List Binding -> Expr -> Written
letIn world names bindings body =
    case bindings of
        [] ->
            expression world names body

        (Binding local name quantified ((Expr kind _ _) as value)) :: rest ->
            let
                written =
                    localName { local = local, name = name, kind = kind }
            in
            if not (List.isEmpty quantified) then
                Err "a name in a let that works for every type is not written out"

            else
                Result.map3 (binding written)
                    (typed world kind)
                    (expression world names value)
                    (letIn world (Dict.insert local written names) rest body)



-- CALLS


apply : World -> Names -> Expr -> List Told -> Written
apply world names ((Expr kind _ form) as head) items =
    case form of
        Global name types ->
            case Dict.get (typeName name) world.definitions of
                Nothing ->
                    Err (name.name ++ " is not written in Elm")

                Just { quantified, body } ->
                    callGlobal world name (List.map2 Tuple.pair quantified types) body kind items

        External view _ ->
            primitive world view kind items

        Constructor constructor _ ->
            construct world constructor kind items

        _ ->
            expression world names head |> Result.map (called items)


{-| A call of a function value.
-}
called : List Told -> Told -> Told
called items head =
    joined (\_ -> head.text ++ (items |> List.map (\{ text } -> "(" ++ text ++ ")") |> String.concat)) (head :: items)


{-| `make` has all arguments. With fewer it is a function of those that are missing, and with more what it gives is
called with the rest.
-}
filled : World -> Int -> Type -> List Told -> (List Told -> Written) -> Written
filled world arity kind items make =
    let
        missing =
            split kind |> Tuple.first |> List.take arity |> List.drop (List.length items)

        name index =
            "more" ++ String.fromInt (index + List.length items)
    in
    if List.isEmpty missing then
        make (List.take arity items) |> Result.map (called (List.drop arity items))

    else
        missing
            |> List.indexedMap (\index one -> typed world one |> Result.map (Tuple.pair (name index)))
            |> all
            |> Result.andThen
                (\parameters ->
                    make (items ++ List.map (Tuple.first >> plain) parameters) |> Result.map (function parameters)
                )


callGlobal : World -> GlobalName -> List ( VariableInfo, Type ) -> Expr -> Type -> List Told -> Written
callGlobal world name types body kind items =
    case body of
        Expr _ _ (External view _) ->
            primitive world view kind items

        _ ->
            let
                isOfInt ( { constraint }, given ) =
                    constraint == Checked.Unconstrained || Types.textOf world.known given == Ok "Int"

                free =
                    types
                        |> List.filter (\( { constraint }, _ ) -> constraint == Checked.Unconstrained)
                        |> List.map Tuple.second

                called_ written =
                    joined (\texts -> Types.nameOf name ++ written ++ "(" ++ String.join ", " texts ++ ")")
            in
            if not (List.all isOfInt types) then
                Err (name.name ++ " is only written out for Int")

            else
                typeArguments world free
                    |> Result.andThen
                        (\given ->
                            filled world (arityOf body) kind items <|
                                \whole ->
                                    let
                                        call =
                                            called_ given.text whole

                                        ends =
                                            if Set.member (Types.nameOf name) world.partial then
                                                (called_ ("_ends" ++ given.text) whole).text

                                            else
                                                "true"
                                    in
                                    Ok
                                        { call
                                            | fits = both call.fits ends
                                            , uses = Set.insert (typeName name) call.uses
                                            , types = Set.union given.types call.types
                                            , duties =
                                                call.duties
                                                    + (if Set.member (typeName name) world.asking then
                                                        1

                                                       else
                                                        0
                                                      )
                                        }
                        )


typeArguments : World -> List Type -> Result String Told
typeArguments world kinds =
    if List.any Types.holdsFunction kinds then
        Err "a function inside other data is not written out"

    else if List.isEmpty kinds then
        Ok (plain "")

    else
        List.map (typed world) kinds |> all |> Result.map (joined (\texts -> "<" ++ String.join ", " texts ++ ">"))


arityOf : Expr -> Int
arityOf (Expr _ _ form) =
    case form of
        Lambda parameters _ ->
            List.length parameters

        _ ->
            0


construct : World -> Case -> Type -> List Told -> Written
construct world constructor kind items =
    filled world constructor.arity kind items <|
        \whole ->
            typed world (Tuple.second (split kind))
                |> Result.map
                    (\result ->
                        joined
                            (\_ ->
                                result.text
                                    ++ "."
                                    ++ constructor.name
                                    ++ (if constructor.arity == 0 then
                                            ""

                                        else
                                            "(" ++ String.join ", " (List.map .text whole) ++ ")"
                                       )
                            )
                            (result :: whole)
                    )



-- WHAT IS NOT WRITTEN IN ELM


primitive : World -> String -> Type -> List Told -> Written
primitive world view kind items =
    let
        ( kinds, _ ) =
            split kind

        infix sign =
            joined (\texts -> "(" ++ String.join (" " ++ sign ++ " ") texts ++ ")")

        calculated sign whole =
            let
                exact =
                    whole |> List.map (\{ text } -> text ++ " as int") |> String.join (" " ++ sign ++ " ")
            in
            infix sign whole
                |> needing ("Fits(" ++ exact ++ ")")
                |> onInt world kinds

        divided name whole =
            let
                texts =
                    "(" ++ String.join ", " (List.map .text whole) ++ ")"
            in
            joined (\_ -> name ++ texts) whole |> needing (name ++ "Ends" ++ texts) |> onInt world kinds

        two make =
            filled world 2 kind items make
    in
    case Dict.get view operators of
        Just (Calculates sign) ->
            two (calculated sign)

        Just (Divides name) ->
            two (divided name)

        Just (Compares sign) ->
            two (infix sign >> onInt world kinds)

        Just (Joins sign) ->
            if List.any Types.holdsFunction kinds then
                Err "functions can't be compared"

            else
                two (infix sign >> Ok)

        Just (Stops sign before) ->
            two (stopping sign before >> Ok)

        Nothing ->
            case view of
                "Elm.Kernel.Basics.not" ->
                    filled world 1 kind items (joined (\texts -> "(!" ++ String.concat texts ++ ")") >> Ok)

                "Elm.Kernel.List.cons" ->
                    two (joined (\texts -> "List.Cons(" ++ String.join ", " texts ++ ")") >> Ok)

                "Elm.Kernel.Utils.append" ->
                    case kinds of
                        (Named _ [ item ]) :: _ ->
                            apply world Dict.empty (Expr kind 0 (Global Proof.Opened.PlainLists.append [ item ])) items

                        _ ->
                            Err "texts are not written out yet"

                _ ->
                    Err (view ++ " is not written in Elm")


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
    | Compares String
    | Joins String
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
        , ( "Elm.Kernel.Utils.lt", Compares "<" )
        , ( "Elm.Kernel.Utils.le", Compares "<=" )
        , ( "Elm.Kernel.Utils.gt", Compares ">" )
        , ( "Elm.Kernel.Utils.ge", Compares ">=" )
        , ( "Elm.Kernel.Basics.and", Stops "&&" "==>" )
        , ( "Elm.Kernel.Basics.or", Stops "||" "||" )
        , ( "Elm.Kernel.Basics.xor", Joins "!=" )
        , ( "Elm.Kernel.Utils.equal", Joins "==" )
        , ( "Elm.Kernel.Utils.notEqual", Joins "!=" )
        ]


onInt : World -> List Type -> Told -> Written
onInt world kinds told =
    if kinds |> List.take 1 |> List.all (\kind -> Types.textOf world.known kind == Ok "Int") then
        Ok told

    else
        Err "numbers and comparisons are only written out for Int"


{-| Dafny divides so that the rest is never negative. Elm rounds `//` toward 0, and `modBy` has the sign of the divisor.
-}
prelude : String
prelude =
    """newtype Int = x: int | -0x8000_0000_0000_0000 <= x < 0x8000_0000_0000_0000
datatype List<a> = Nil | Cons(head: a, tail: List<a>)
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
"""



-- MATCHES


{-| The subject of a match: one text, or one for each item when it is written as a tuple.
-}
type Subject
    = Whole String
    | Items (List String)


matched : World -> Names -> Expr -> Tree -> List Branch -> Written
matched world names ((Expr kind _ form) as subject) tree branches =
    let
        named index ((Expr itemKind _ itemForm) as item) =
            case itemForm of
                Local local _ ->
                    ( Dict.get local names |> Maybe.withDefault "", Nothing )

                _ ->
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
            Result.map3 (binding name) (typed world itemKind) (expression world names item) rest
    in
    parts
        |> List.filterMap Tuple.second
        |> List.foldr bound (branching world names kind (make (List.map Tuple.first parts)) branches tree)


branching : World -> Names -> Type -> Subject -> List Branch -> Tree -> Written
branching world names kind subject branches tree =
    case tree of
        Leaf index places ->
            case branches |> List.drop index |> List.head of
                Just (Branch parameters body) ->
                    leaf world names subject (List.map2 Tuple.pair parameters places) body

                Nothing ->
                    Err "a branch that is not there"

        Switch place cases otherwise ->
            let
                further =
                    branching world names kind subject branches
            in
            placeText subject place
                |> Result.andThen (\at -> switching world (kindOf kind place) at further cases otherwise)

        Stuck reason ->
            Err reason


leaf : World -> Names -> Subject -> List ( Parameter, Place ) -> Expr -> Written
leaf world names subject places body =
    let
        bound ( parameter, place ) rest =
            Result.map3 (binding (localName parameter))
                (typed world parameter.kind)
                (placeText subject place |> Result.map plain)
                rest
    in
    expression world (withParameters (List.map Tuple.first places) names) body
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
                (testText world kind at test |> Result.map plain)
                (go tree)
                (switching world kind at go rest otherwise)

        ( [], Nothing ) ->
            Err "a match without a branch"


testText : World -> Type -> String -> Test -> Result String String
testText world kind at test =
    case test of
        CaseTest { name } ->
            Ok (at ++ "." ++ name ++ "?")

        NilTest ->
            Ok (at ++ ".Nil?")

        ConsTest ->
            Ok (at ++ ".Cons?")

        ConstantTest constant ->
            constantText world kind constant |> Result.map (\text -> "(" ++ at ++ " == " ++ text ++ ")")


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
            placeText subject outer |> Result.andThen (\text -> stepText step |> Result.map (\after -> text ++ after))


stepText : Step -> Result String String
stepText step =
    case step of
        Item index ->
            Ok ("." ++ String.fromInt index)

        Head ->
            Ok ".head"

        Tail ->
            Ok ".tail"

        Argument { name } index ->
            Ok ("." ++ name ++ "_" ++ String.fromInt index)

        Label _ ->
            Err "records are not written out yet"
