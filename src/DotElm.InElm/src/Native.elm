module Native exposing (Request, write)

{-| Writes a program of plain methods as C. A method becomes one C function for each set of types it is used at, so
that C never has to find out what a value is. Every value takes one word: a number, or the address of its parts.

What is written by hand for all programs is in `runtime.h`: memory, texts, lists and whole numbers.

-}

import Array exposing (Array)
import Checked exposing (GlobalName, Type(..), TypeName, each, typeName)
import Core exposing (Parameter, Place(..), Step(..), Test(..), Tree(..))
import Dict exposing (Dict)
import Flat exposing (Code(..), Given, Method, Op(..))
import Flattening exposing (Layout)
import Hashes
import InPlace
import KnownCalls
import NativeCode exposing (Statement(..))
import NativeLibrary exposing (Answer(..), Operand(..))
import Needed
import Set exposing (Set)
import Syntax exposing (Range(..))


{-| `roots` are what the part written by hand calls, with the name each has there. `library` has the functions from
outside Elm that are written in Elm after all, for C. The functions named in `areas` work in memory of their own,
of which only the result is kept. `sources` says where the code of each module is.
-}
type alias Request =
    { roots : List ( GlobalName, String )
    , library : Dict String GlobalName
    , areas : List GlobalName
    , sources : Dict ( String, List String ) { path : String, sites : List Range }
    }


{-| What stays the same while one method is written. `given` has the types it is written for, and `known` what is known
of the functions in its locals. `worth` says for which parameters that pays, by the numbers of the methods.
-}
type alias Env =
    { methods : Dict Int Method
    , types : Dict TypeName Layout
    , contents : Dict TypeName Int
    , library : Dict String Method
    , areas : List Int
    , sources : Dict ( String, List String ) { path : String, sites : Array Range }
    , circular : Set Int
    , given : Given
    , method : Maybe Method
    , parameters : List Parameter
    , known : Dict Int Known
    , worth : Dict Int (Set Int)
    }


{-| A function value of which the code is known: its entry in C, how many arguments it still takes, and how many it
holds.
-}
type alias Known =
    { entry : String
    , takes : Int
    , held : Int
    }


{-| A function that something has asked for, by its name in C.
-}
type Task
    = Instance Int Given (Dict Int Known) String
    | Equality Type String
    | Order Type String
    | Copying Type String
    | Showing Type String
    | Entry String (List Type) String


{-| What one function of C needs while it is written. `names` has the C name for each thing that it uses and that is
made once, and `waiting` the functions among those. `statements` are those of the block that is being written, the last
one first, as everything else here is.
-}
type alias State =
    { names : Dict String String
    , next : Int
    , waiting : List ( String, Task )
    , statements : List Statement
    , functions : List Written
    , rows : List ( String, String )
    , entries : List String
    , circular : List ( String, String )
    , problems : List String
    }


{-| A function as text, first only its heading.
-}
type alias Written =
    { prototype : String, function : String }


{-| All that is written so far. `made` has what each name stands for.
-}
type alias AllWritten =
    { made : Dict String String
    , functions : List Written
    , rows : List String
    , entries : List String
    , circular : List ( String, String )
    , problems : List String
    }


add : Statement -> State -> State
add statement state =
    { state | statements = statement :: state.statements }


line : String -> State -> State
line text state =
    add (Line text) state


problem : String -> State -> ( String, State )
problem fault state =
    ( "0", { state | problems = fault :: state.problems } )


fresh : String -> State -> ( String, State )
fresh prefix state =
    ( prefix ++ String.fromInt state.next, { state | next = state.next + 1 } )


{-| Works something out once, for use in more than one place.
-}
declare : String -> String -> State -> ( String, State )
declare prefix value state =
    let
        ( name, next ) =
            fresh prefix state
    in
    ( name, next |> line ("V " ++ name ++ " = " ++ value) )


{-| A short expression is as good as a name.
-}
kept : ( String, State ) -> ( String, State )
kept ( value, state ) =
    if String.length value < 24 then
        ( value, state )

    else
        declare "v" value state


{-| What is written by a step, as a block of its own.
-}
within : (State -> ( made, State )) -> State -> ( ( made, List Statement ), State )
within step state =
    let
        ( made, next ) =
            step { state | statements = [] }
    in
    ( ( made, List.reverse next.statements ), { next | statements = state.statements } )


{-| The C name of a function that is made once, by what it is. The name depends on nothing else, so functions that do
not know of each other use the same one.
-}
once : String -> String -> (String -> Task) -> State -> ( String, State )
once key prefix =
    onceNamed key (\() -> prefix ++ Hashes.quick key)


onceNamed : String -> (() -> String) -> (String -> Task) -> State -> ( String, State )
onceNamed key toName task state =
    case Dict.get key state.names of
        Just name ->
            ( name, state )

        Nothing ->
            let
                name =
                    toName ()
            in
            ( name
            , { state | names = Dict.insert key name state.names, waiting = ( name, task name ) :: state.waiting }
            )


commas : List String -> String
commas =
    String.join ", "


partAt : String -> Int -> String
partAt value index =
    "P(" ++ value ++ ")[" ++ String.fromInt index ++ "]"



-- TYPES


{-| The name of one of elm/core's own types that C has something for, or nothing.
-}
primitive : Type -> String
primitive kind =
    case kind of
        Named name [] ->
            if String.startsWith "elm/core@" name.home.package then
                name.name

            else
                ""

        _ ->
            ""


{-| Elm's own package has a case for this type that no value has.
-}
isBytes : Type -> Bool
isBytes kind =
    case kind of
        Named name _ ->
            dotted name == "Bytes.Bytes" && String.startsWith "elm/bytes@" name.home.package

        _ ->
            False


keyOf : Type -> String
keyOf kind =
    let
        all items =
            items |> List.map keyOf |> String.join " "
    in
    case kind of
        Variable id ->
            String.fromInt id

        Named name items ->
            "(" ++ name.home.package ++ ":" ++ dotted name ++ " " ++ all items ++ ")"

        Checked.Function argument result ->
            "(> " ++ all [ argument, result ] ++ ")"

        Unit ->
            "()"

        Checked.Tuple items ->
            "(, " ++ all items ++ ")"

        Checked.Record fields rest ->
            "{"
                ++ (fields |> Dict.toList |> List.map (\( name, item ) -> name ++ ":" ++ keyOf item) |> String.join " ")
                ++ (rest |> Maybe.map (\id -> "|" ++ String.fromInt id) |> Maybe.withDefault "")
                ++ "}"

        Poison _ ->
            "?"


{-| How the values of a type are laid out. `Cells` is a list, and `Items` an array's row. A case
without arguments is its number, and the others
are the address of their number and arguments.
-}
type Shape
    = Row (List Type)
    | Cells Type
    | Items Type
    | Cases (List ( Core.Case, List Type ))
    | Word
    | Unknown


shapeOf : Env -> Type -> Shape
shapeOf env kind =
    case kind of
        Unit ->
            Word

        Checked.Tuple items ->
            Row items

        Checked.Record fields _ ->
            Row (Dict.values fields)

        Named name items ->
            if isList name then
                items |> List.head |> Maybe.map Cells |> Maybe.withDefault Unknown

            else if isRowOfItems name then
                items |> List.head |> Maybe.map Items |> Maybe.withDefault Unknown

            else
                case Dict.get (typeName name) env.types of
                    Just { info } ->
                        let
                            given =
                                List.map2 (\parameter item -> ( parameter.id, item )) info.parameters items
                                    |> Dict.fromList
                        in
                        if List.isEmpty info.cases then
                            Unknown

                        else
                            Cases (info.cases |> List.map (Tuple.mapSecond (List.map (Flat.substitute given))))

                    Nothing ->
                        Unknown

        _ ->
            Unknown


{-| Said by a program that gets to a value of a type that nothing decides. There are no such values.
-}
undecided : String
undecided =
    "(fault(\"a value of an undecided type\"), 0)"


isVariable : Type -> Bool
isVariable kind =
    case kind of
        Variable _ ->
            True

        _ ->
            False


isList : GlobalName -> Bool
isList name =
    name.name == "List" && String.startsWith "elm/core@" name.home.package


{-| An array's own rows are laid out by the part written by hand.
-}
isRowOfItems : GlobalName -> Bool
isRowOfItems name =
    name.name == "JsArray" && String.startsWith "elm/core@" name.home.package


{-| A condition for a value to be of a case. It looks at as little of the value as the type's other cases allow.
-}
isCase : Env -> Core.Case -> String -> String
isCase env item value =
    let
        cases =
            Dict.get (typeName item.owner) env.types |> Maybe.map (.info >> .cases) |> Maybe.withDefault []

        withParts =
            cases |> List.filter (\( other, _ ) -> other.arity > 0) |> List.length

        hasNumber =
            partAt value 0 ++ " == " ++ String.fromInt item.index
    in
    if item.arity == 0 then
        value ++ " == " ++ String.fromInt item.index

    else if List.length cases == 1 then
        "1"

    else if withParts == List.length cases then
        hasNumber

    else if withParts == 1 then
        "BOX(" ++ value ++ ")"

    else
        "(BOX(" ++ value ++ ") && " ++ hasNumber ++ ")"



-- WHAT EVERY TYPE CAN DO


equal : Env -> Type -> String -> String -> State -> ( String, State )
equal env kind one other state =
    let
        both separator =
            "(" ++ one ++ separator ++ other ++ ")"
    in
    if List.member (primitive kind) [ "Int", "Char", "Bool", "Order" ] || kind == Unit then
        ( both " == ", state )

    else if primitive kind == "Float" then
        ( "(fl(" ++ one ++ ") == fl(" ++ other ++ "))", state )

    else if primitive kind == "String" then
        ( "text_eq(" ++ commas [ one, other ] ++ ")", state )

    else if isBytes kind then
        ( "bytes_eq(" ++ commas [ one, other ] ++ ")", state )

    else if isVariable kind then
        ( undecided, state )

    else
        once ("equal " ++ keyOf kind) "equal" (Equality kind) state
            |> Tuple.mapFirst (\name -> name ++ "(" ++ commas [ one, other ] ++ ")")


{-| Less, equal or greater, as the numbers of `Order`'s cases.
-}
compared : Type -> String -> String -> State -> ( String, State )
compared kind one other state =
    let
        numbers left right =
            "((" ++ left ++ " > " ++ right ++ ") - (" ++ left ++ " < " ++ right ++ ") + 1)"
    in
    case primitive kind of
        "Int" ->
            ( numbers one other, state )

        "Char" ->
            ( numbers ("in_order(" ++ one ++ ")") ("in_order(" ++ other ++ ")"), state )

        "Float" ->
            ( "float_compare(" ++ commas [ one, other ] ++ ")", state )

        "String" ->
            ( "text_compare(" ++ commas [ one, other ] ++ ")", state )

        _ ->
            if isVariable kind then
                ( undecided, state )

            else
                orderOf kind state |> Tuple.mapFirst (\name -> name ++ "(" ++ commas [ one, other ] ++ ")")


orderOf : Type -> State -> ( String, State )
orderOf kind =
    once ("order " ++ keyOf kind) "order" (Order kind)


{-| A copy of a value outside the memory that is given back.
-}
copy : Type -> String -> State -> ( String, State )
copy kind value state =
    if isWord kind then
        ( value, state )

    else if isVariable kind then
        ( undecided, state )

    else
        copier kind state |> Tuple.mapFirst (\name -> name ++ "(" ++ value ++ ")")


{-| Whether the word that a value takes is all there is to it.
-}
isWord : Type -> Bool
isWord kind =
    List.member (primitive kind) [ "Int", "Char", "Bool", "Order", "Float" ] || kind == Unit


{-| What copies a value that a function holds. A word needs nothing, and a value of an undecided type is never there.
-}
copierOrNone : Type -> State -> ( String, State )
copierOrNone kind state =
    if isWord kind || isVariable kind then
        ( "0", state )

    else
        copier kind state


{-| What copies values of one of the types that something from outside is used at.
-}
copierAt : Int -> List Type -> State -> ( String, State )
copierAt which kinds state =
    case List.drop which kinds of
        kind :: _ ->
            if isWord kind then
                ( "same", state )

            else
                copier kind state

        [] ->
            state |> problem "a function from outside is used without its types"


{-| The C function that copies values of a type.
-}
copier : Type -> State -> ( String, State )
copier kind state =
    case kind of
        Checked.Function _ _ ->
            ( "copy_function", state )

        _ ->
            -- First, because elm/core gives some of these types a case that no value has.
            case NativeLibrary.copying (nameOf kind) of
                Just name ->
                    ( name, state )

                Nothing ->
                    once ("copy " ++ keyOf kind) "copy" (Copying kind) state


{-| Leaves with a result as soon as two parts differ.
-}
equalParts : Env -> Int -> List Type -> State -> ( (), State )
equalParts env from kinds state =
    let
        one ( index, kind ) before =
            equal env kind (partAt "a" index) (partAt "b" index) before
                |> (\( same, next ) -> ( (), next |> add (Choice ("!" ++ same) [ Line "return 0" ] []) ))
    in
    state
        |> each one (kinds |> List.indexedMap (\index kind -> ( index + from, kind )))
        |> Tuple.mapFirst (\_ -> ())


equalityBody : Env -> Type -> State -> State
equalityBody env kind given =
    let
        state =
            if hasFloat env [ kind ] Set.empty then
                given

            else
                given |> add (Choice "a == b" [ Line "return 1" ] [])
    in
    case ( contentsOf env kind, shapeOf env kind ) of
        ( Just ( method, arguments, listed ), _ ) ->
            let
                ( name, next ) =
                    instance method arguments Dict.empty state

                ( same, last ) =
                    next |> equal env listed (name ++ "(a)") (name ++ "(b)")
            in
            last |> line ("return " ++ same)

        ( Nothing, Row items ) ->
            state |> equalParts env 0 items |> Tuple.second |> line "return 1"

        ( Nothing, Cells item ) ->
            let
                ( ( _, inside ), next ) =
                    state |> within (equalParts env 0 [ item ])
            in
            next
                |> add
                    (Forever
                        (Choice "!a || !b" [ Line "return a == b" ] []
                            :: inside
                            ++ [ Line ("a = " ++ partAt "a" 1), Line ("b = " ++ partAt "b" 1) ]
                        )
                    )

        ( Nothing, Cases cases ) ->
            state
                |> add (Choice "!BOX(a) || !BOX(b)" [ Line "return a == b" ] [])
                |> add (Choice "P(a)[0] != P(b)[0]" [ Line "return 0" ] [])
                |> eachCase (\kinds -> equalParts env 1 kinds >> Tuple.second >> line "return 1") cases
                |> line "return 1"

        ( Nothing, Word ) ->
            state |> line "return a == b"

        ( Nothing, _ ) ->
            state |> problem ("no equality for " ++ keyOf kind) |> Tuple.second


{-| Whether values of these types can hold a `Float`, as far as can be seen. One that is not a number is not even
equal to itself, so without any, two values in the same place in memory are equal.
-}
hasFloat : Env -> List Type -> Set String -> Bool
hasFloat env waiting seen =
    case waiting of
        [] ->
            False

        kind :: others ->
            if
                Set.member (keyOf kind) seen
                    || List.member (primitive kind) [ "Int", "Char", "Bool", "Order", "String" ]
            then
                hasFloat env others seen

            else if primitive kind == "Float" || isVariable kind then
                True

            else
                let
                    now =
                        Set.insert (keyOf kind) seen
                in
                case ( contentsOf env kind, shapeOf env kind ) of
                    ( Just ( _, _, listed ), _ ) ->
                        hasFloat env (listed :: others) now

                    ( Nothing, Row items ) ->
                        hasFloat env (items ++ others) now

                    ( Nothing, Cells item ) ->
                        hasFloat env (item :: others) now

                    ( Nothing, Cases cases ) ->
                        hasFloat env (List.concatMap Tuple.second cases ++ others) now

                    ( Nothing, Word ) ->
                        hasFloat env others now

                    ( Nothing, _ ) ->
                        True


{-| What to do for each case that has parts, for a value `a` that is known to have some.
-}
eachCase : (List Type -> State -> State) -> List ( Core.Case, List Type ) -> State -> State
eachCase parts cases state =
    let
        one ( item, kinds ) before =
            if List.isEmpty kinds then
                before

            else
                let
                    ( ( _, inside ), next ) =
                        before |> within (parts kinds >> Tuple.pair ())
                in
                next |> add (Choice ("P(a)[0] == " ++ String.fromInt item.index) inside [])
    in
    cases |> List.foldl one state


{-| The method that lists a type's contents, for types that are equal by those, with its types and what it gives.
-}
contentsOf : Env -> Type -> Maybe ( Method, Given, Type )
contentsOf env kind =
    case kind of
        Named name items ->
            Dict.get (typeName name) env.contents
                |> Maybe.andThen (\id -> Dict.get id env.methods)
                |> Maybe.andThen
                    (\method ->
                        case method.parameters |> List.map .kind of
                            [ Named _ own ] ->
                                let
                                    given =
                                        List.map2 Tuple.pair own items |> List.filterMap variableOf |> Dict.fromList
                                in
                                Just ( method, given, Flat.substitute given method.result )

                            _ ->
                                Nothing
                    )

        _ ->
            Nothing


variableOf : ( Type, Type ) -> Maybe ( Int, Type )
variableOf ( own, item ) =
    case own of
        Variable id ->
            Just ( id, item )

        _ ->
            Nothing


orderBody : Env -> Type -> State -> State
orderBody env kind state =
    let
        part ( index, item ) before =
            let
                ( order, next ) =
                    compared item (partAt "a" index) (partAt "b" index) before
            in
            next |> line ("r = " ++ order) |> add (Choice "r != 1" [ Line "return r" ] [])
    in
    if primitive kind /= "" then
        compared kind "a" "b" state |> (\( order, next ) -> next |> line ("return " ++ order))

    else
        case shapeOf env kind of
            Row items ->
                items |> List.indexedMap Tuple.pair |> List.foldl part (state |> line "V r") |> line "return 1"

            Cells item ->
                let
                    ( ( _, inside ), next ) =
                        state |> within (line "V r" >> part ( 0, item ) >> Tuple.pair ())
                in
                next
                    |> add
                        (Forever
                            (Choice "!a || !b" [ Line "return a ? 2 : b ? 0 : 1" ] []
                                :: inside
                                ++ [ Line ("a = " ++ partAt "a" 1), Line ("b = " ++ partAt "b" 1) ]
                            )
                        )

            _ ->
                state |> problem ("no order for " ++ keyOf kind) |> Tuple.second


{-| The C function that writes values of a type as `Debug.toString` does.
-}
shower : Type -> State -> ( String, State )
shower kind =
    once ("show " ++ keyOf kind) "show" (Showing kind)


{-| Writes a value of a type, with what comes before it.
-}
show : String -> Type -> String -> State -> State
show before kind value state =
    shower kind state
        |> (\( name, next ) -> next |> showing before |> line (name ++ "(" ++ value ++ ")"))


showing : String -> State -> State
showing written =
    if written == "" then
        identity

    else
        line ("show_ascii(\"" ++ written ++ "\")")


showingBody : Env -> Type -> State -> State
showingBody env kind state =
    case kind of
        Unit ->
            state |> line "return show_ascii(\"()\")"

        Checked.Function _ _ ->
            state |> line "return show_ascii(\"<function>\")"

        Checked.Tuple items ->
            state
                |> showParts "," (items |> List.indexedMap (\index item -> ( "", index, item )))
                |> line "return show_ascii(\")\")"

        Checked.Record fields _ ->
            if Dict.isEmpty fields then
                state |> line "return show_ascii(\"{}\")"

            else
                state
                    |> showParts ", "
                        (fields
                            |> Dict.toList
                            |> List.indexedMap (\index ( name, item ) -> ( name ++ " = ", index, item ))
                        )
                    |> line "return show_ascii(\" }\")"

        Variable _ ->
            state |> line ("return " ++ undecided)

        _ ->
            if isBytes kind then
                state |> line "return show_bytes(a)"

            else
                showNamed env kind state


{-| The parts of a tuple or a record, which has names for them.
-}
showParts : String -> List ( String, Int, Type ) -> State -> State
showParts separator parts state =
    let
        start name =
            if name == "" then
                "("

            else
                "{ "

        one ( name, index, item ) =
            show
                ((if index == 0 then
                    start name

                  else
                    separator
                 )
                    ++ name
                )
                item
                (partAt "a" index)
    in
    parts |> List.foldl one state


showNamed : Env -> Type -> State -> State
showNamed env kind state =
    case ( primitive kind, contentsOf env kind, shapeOf env kind ) of
        ( "Int", _, _ ) ->
            state |> line "return show_text(text_int(a))"

        ( "Float", _, _ ) ->
            state |> line "return show_text(text_float(a))"

        ( "Bool", _, _ ) ->
            state |> line "return show_ascii(a ? \"True\" : \"False\")"

        ( "Order", _, _ ) ->
            state |> line "return show_ascii(a == 0 ? \"LT\" : a == 1 ? \"EQ\" : \"GT\")"

        ( "Char", _, _ ) ->
            state |> line "return show_char(a)"

        ( "String", _, _ ) ->
            state |> line "return show_string(a)"

        ( _, Just ( method, given, listed ), _ ) ->
            let
                ( name, next ) =
                    instance method given Dict.empty state
            in
            next |> show (lastName kind ++ ".fromList ") listed (name ++ "(a)") |> line "return 0"

        ( _, Nothing, Cells item ) ->
            let
                ( ( _, inside ), next ) =
                    state |> showing "[" |> within (show "" item (partAt "a" 0) >> Tuple.pair ())
            in
            next
                |> add (Choice "!a" [ Line "return show_ascii(\"]\")" ] [])
                |> add
                    (Forever
                        (inside
                            ++ [ Line ("a = " ++ partAt "a" 1)
                               , Choice "!a" [ Line "return show_ascii(\"]\")" ] []
                               , Line "show_ascii(\",\")"
                               ]
                        )
                    )

        ( _, Nothing, Cases cases ) ->
            cases |> List.foldl (showCase env) state |> line "return 0"

        _ ->
            state |> line "return show_ascii(\"<internals>\")"


showCase : Env -> ( Core.Case, List Type ) -> State -> State
showCase env ( item, kinds ) state =
    let
        argument ( index, kind ) before =
            let
                value =
                    partAt "a" (index + 1)

                brackets =
                    needsBrackets env kind value

                around bracket =
                    if brackets == "0" then
                        identity

                    else
                        line ("if (" ++ brackets ++ ") show_unit('" ++ bracket ++ "')")
            in
            before |> showing " " |> around "(" |> show "" kind value |> around ")"

        ( ( _, inside ), next ) =
            state
                |> within
                    (\before ->
                        kinds
                            |> List.indexedMap Tuple.pair
                            |> List.foldl argument (before |> showing item.name)
                            |> line "return 0"
                            |> Tuple.pair ()
                    )
    in
    next |> add (Choice (isCase env item "a") inside [])


{-| Whether a value after a name would not read as one thing. Elm writes a space character in brackets too.
-}
needsBrackets : Env -> Type -> String -> String
needsBrackets env kind value =
    if primitive kind == "Char" then
        value ++ " == ' '"

    else if isBytes kind || List.member (primitive kind) [ "Int", "Float", "Bool", "Order", "String" ] then
        "0"

    else
        case ( contentsOf env kind, shapeOf env kind ) of
            ( Just _, _ ) ->
                "1"

            ( Nothing, Cases _ ) ->
                "BOX(" ++ value ++ ")"

            _ ->
                "0"


lastName : Type -> String
lastName kind =
    case kind of
        Named name _ ->
            name.name

        _ ->
            ""


copyParts : Int -> List Type -> State -> State
copyParts from kinds state =
    let
        one ( index, kind ) before =
            copy kind (partAt "a" index) before
                |> (\( value, next ) -> next |> line ("p[" ++ String.fromInt index ++ "] = " ++ value))
    in
    kinds
        |> List.indexedMap (\index kind -> ( index + from, kind ))
        |> List.foldl one (state |> line ("V* p = al(" ++ String.fromInt (List.length kinds + from) ++ ")"))


copyingBody : Env -> Type -> State -> State
copyingBody env kind state =
    let
        started =
            state
                |> add (Choice "!LEFT(a)" [ Line "return a" ] [])
                |> add (Choice "moved(a)" [ Line "return P(a)[0]" ] [])
    in
    case shapeOf env kind of
        Row items ->
            if List.isEmpty items then
                state |> line "return 0"

            else
                started |> copyParts 0 items |> line "return move(a, p)"

        Cells item ->
            let
                ( value, next ) =
                    state |> line "V first = 0" |> line "V* last = &first" |> within (copy item "P(a)[0]" >> kept)
            in
            next
                |> add
                    (Forever
                        (Choice "!LEFT(a)" [ Line "*last = a", Line "return first" ] []
                            :: Choice "moved(a)" [ Line "*last = P(a)[0]", Line "return first" ] []
                            :: Tuple.second value
                            ++ [ Line ("V h = " ++ Tuple.first value)
                               , Line "V* p = al(2)"
                               , Line "p[0] = h"
                               , Line "p[1] = 0"
                               , Line "*last = move(a, p)"
                               , Line "last = p + 1"
                               , Line "a = P(a)[1]"
                               ]
                        )
                    )

        Cases cases ->
            started
                |> eachCase (\kinds -> copyParts 1 kinds >> line "p[0] = P(a)[0]" >> line "return move(a, p)") cases
                |> line "return a"

        Word ->
            state |> line "return a"

        Items item ->
            let
                ( value, next ) =
                    started
                        |> line "V n = P(a)[0]"
                        |> line "V* p = al(1 + n)"
                        |> line "p[0] = n"
                        |> line "V i = 0"
                        |> within (copy item "P(a)[i]")
            in
            next
                |> add
                    (Forever
                        (Choice "++i > n" [ Line "return move(a, p)" ] []
                            :: Tuple.second value
                            ++ [ Line ("p[i] = " ++ Tuple.first value) ]
                        )
                    )

        Unknown ->
            state |> problem ("no copy of " ++ keyOf kind) |> Tuple.second


{-| The full name of a type.
-}
nameOf : Type -> String
nameOf kind =
    case kind of
        Named name _ ->
            dotted name

        _ ->
            ""



-- CODE


localName : Int -> String
localName local =
    if local < 0 then
        "m" ++ String.fromInt -local

    else
        "l" ++ String.fromInt local


kindOf : Env -> Code -> Type
kindOf env (Code kind _ _) =
    Flat.substitute env.given kind


{-| The C function for a method with these types, and with these functions in its parameters.
-}
instance : Method -> Given -> Dict Int Known -> State -> ( String, State )
instance method given known =
    let
        function ( local, { entry, held } ) =
            String.join "/" [ String.fromInt local, entry, String.fromInt held ]

        id =
            String.fromInt method.id

        special =
            List.map (Flat.substitute given >> keyOf) method.keys ++ List.map function (Dict.toList known)

        -- The number is enough for a method that is written only once.
        toName () =
            if List.isEmpty special then
                String.map clean method.name ++ "_" ++ id

            else
                String.concat [ String.map clean method.name, "_", id, "_", Hashes.quick (String.join " " special) ]

        clean letter =
            if Char.isAlphaNum letter then
                letter

            else
                '_'
    in
    onceNamed ("method " ++ String.join " " (id :: special)) toName (Instance method.id given known)


{-| The types of what is called, by the types of the method that calls it.
-}
givenBy : Env -> Given -> Given
givenBy env given =
    Dict.union (given |> Dict.map (\_ kind -> Flat.substitute env.given kind)) env.given


withMethod : Env -> Int -> (Method -> State -> ( String, State )) -> State -> ( String, State )
withMethod env id use state =
    case Dict.get id env.methods of
        Just method ->
            use method state

        Nothing ->
            state |> problem ("there is no method " ++ String.fromInt id)


call : Env -> Given -> List String -> Method -> State -> ( String, State )
call env given =
    callKnowing env given []


{-| `functions` has what is known of each argument.
-}
callKnowing : Env -> Given -> List (Maybe Known) -> List String -> Method -> State -> ( String, State )
callKnowing env given functions items method state =
    let
        worth =
            Dict.get method.id env.worth |> Maybe.withDefault Set.empty

        held =
            method.captures |> List.map (\{ local } -> Dict.get local env.known |> Maybe.map (Tuple.pair local))

        passed =
            List.map2 (\{ local } -> Maybe.map (Tuple.pair local)) method.parameters functions

        known =
            held ++ passed |> List.filterMap identity |> List.filter (\( local, _ ) -> Set.member local worth)

        ( name, next ) =
            instance method (givenBy env given) (Dict.fromList known) state

        captured =
            method.captures |> List.map (.local >> localName)
    in
    next |> declare "c" (name ++ "(" ++ commas (captured ++ items) ++ ")")


{-| A function value has its code with what copies the arguments it holds, how many
arguments it still takes, how many it holds, and those.
-}
closure : Env -> Given -> Method -> State -> ( String, State )
closure env given method state =
    let
        held =
            List.length method.captures

        takes =
            List.length method.parameters

        ( entry, next ) =
            entryOf env given method state
    in
    next
        |> box False
            (("(V)&" ++ entry ++ "_code")
                :: String.fromInt takes
                :: String.fromInt held
                :: List.map (.local >> localName) method.captures
            )


{-| The function in C that takes what a function value holds and its arguments as one row.
-}
entryOf : Env -> Given -> Method -> State -> ( String, State )
entryOf env given method state =
    let
        ( name, next ) =
            instance method (givenBy env given) Dict.empty state

        kinds =
            method.captures ++ method.parameters |> List.map (.kind >> Flat.substitute (givenBy env given))
    in
    next |> onceNamed ("entry " ++ name) (\() -> "entry_" ++ name) (Entry name kinds)


{-| What the code of a function value is, if it can be seen here.
-}
knownOf : Env -> Code -> State -> ( Maybe Known, State )
knownOf env (Code _ _ op) state =
    case op of
        Local local ->
            ( Dict.get local env.known, state )

        Closure id given ->
            case Dict.get id env.methods of
                Just method ->
                    state
                        |> entryOf env given method
                        |> Tuple.mapFirst
                            (\entry ->
                                Just
                                    { entry = entry
                                    , takes = List.length method.parameters
                                    , held = List.length method.captures
                                    }
                            )

                Nothing ->
                    ( Nothing, state )

        Apply head items ->
            let
                more =
                    List.length items

                holding known =
                    if more < known.takes then
                        Just { known | takes = known.takes - more, held = known.held + more }

                    else
                        Nothing
            in
            state |> knownOf env head |> Tuple.mapFirst (Maybe.andThen holding)

        _ ->
            ( Nothing, state )


{-| Calls a function value. When its code is known the C compiler gets to see which function it is.
-}
applyTo : Maybe Known -> String -> List String -> State -> ( String, State )
applyTo known function given =
    let
        row items =
            "(V[]){ " ++ commas items ++ " }"

        usual =
            declare "c" ("ap(" ++ commas [ function, String.fromInt (List.length given), row given ] ++ ")")
    in
    case known of
        Just { entry, takes, held } ->
            if takes == List.length given then
                let
                    holds =
                        List.range 3 (held + 2) |> List.map (partAt function)
                in
                declare "c" (entry ++ "((V)" ++ row (holds ++ given) ++ ")")

            else
                usual

        Nothing ->
            usual


{-| Something from outside Elm that may be given a function first.
-}
externalWith : Env -> Int -> String -> List Type -> List Code -> List String -> State -> ( String, State )
externalWith env site view kinds items made state =
    case ( NativeLibrary.withFunction view, items ) of
        ( Just ( name, count ), function :: _ ) ->
            case knownOf env function state of
                ( Just { entry, takes, held }, next ) ->
                    if takes == count then
                        (case NativeLibrary.call view Other made of
                            NeedsCopies which _ ->
                                next |> copierAt which kinds |> Tuple.mapFirst List.singleton

                            _ ->
                                ( [], next )
                        )
                            |> Tuple.mapFirst
                                (\more ->
                                    name ++ "_by(" ++ commas (entry :: String.fromInt held :: made ++ more) ++ ")"
                                )

                    else
                        next |> external env site view kinds made

                ( Nothing, next ) ->
                    next |> external env site view kinds made

        _ ->
            state |> external env site view kinds made


{-| The place in the source as a fault in C tells it, or 0 when it is not known.
-}
placeIn : Env -> Int -> String
placeIn env site =
    let
        text { home, owner } { path, sites } =
            Array.get site sites
                |> Maybe.map
                    (\(Range _ row column _ _ _) ->
                        quoted
                            (String.concat [ path, ":", String.fromInt row, ":", String.fromInt column, " " ]
                                ++ String.join "." (home.name ++ [ owner ])
                            )
                    )
    in
    env.method
        |> Maybe.andThen
            (\method ->
                Dict.get ( method.home.package, method.home.name ) env.sources |> Maybe.andThen (text method)
            )
        |> Maybe.withDefault "0"


quoted : String -> String
quoted text =
    "\"" ++ (text |> String.replace "\\" "\\\\" |> String.replace "\"" "\\\"") ++ "\""


{-| A row of words. It can be on the stack when nothing keeps its address.
-}
box : Bool -> List String -> State -> ( String, State )
box onStack items state =
    let
        ( name, next ) =
            fresh "b" state

        size =
            String.fromInt (List.length items)

        row =
            if onStack then
                "V " ++ name ++ "[" ++ size ++ "]"

            else
                "V* " ++ name ++ " = al(" ++ size ++ ")"

        set ( index, item ) =
            line (name ++ "[" ++ String.fromInt index ++ "] = " ++ item)
    in
    ( "(V)" ++ name, items |> List.indexedMap Tuple.pair |> List.foldl set (next |> line row) )


constant : Type -> Core.Constant -> State -> ( String, State )
constant kind item state =
    case item of
        Core.Bool isTrue ->
            ( if isTrue then
                "1"

              else
                "0"
            , state
            )

        Core.Char letter ->
            ( letter |> String.foldl (\code _ -> Char.toCode code) 0 |> String.fromInt, state )

        Core.Text letters ->
            textIn letters state

        Core.Unit ->
            ( "0", state )

        Core.Number digits ->
            ( number (primitive kind == "Float") digits, state )


number : Bool -> String -> String
number isFloat digits =
    if isFloat then
        if String.any (\letter -> letter == '.' || letter == 'e' || letter == 'E') digits then
            "vf(" ++ digits ++ ")"

        else
            "vf(" ++ digits ++ ".0)"

    else if digits == "-9223372036854775808" then
        "INT64_MIN"

    else
        "INT64_C(" ++ digits ++ ")"


{-| A text is written once for the whole program, as its length and its UTF-16 units.
-}
textIn : String -> State -> ( String, State )
textIn letters state =
    let
        key =
            "text " ++ letters

        units letter before =
            let
                code =
                    Char.toCode letter
            in
            if code > 0xFFFF then
                (0xDC00 + modBy 0x0400 (code - 0x00010000)) :: (0xD800 + (code - 0x00010000) // 0x0400) :: before

            else
                code :: before

        all =
            letters |> String.foldl units [] |> List.reverse
    in
    case Dict.get key state.names of
        Just name ->
            ( name, state )

        Nothing ->
            let
                name =
                    "t" ++ Hashes.quick letters

                written =
                    "static const S "
                        ++ name
                        ++ " = { "
                        ++ String.fromInt (List.length all)
                        ++ ", { "
                        ++ commas (all |> List.map String.fromInt)
                        ++ " } };\n"
            in
            ( "(V)&" ++ name
            , { state
                | names = Dict.insert key ("(V)&" ++ name) state.names
                , rows = ( "(V)&" ++ name, written ) :: state.rows
              }
            )


{-| What C can have ready stays as it is, however long, because a row that is ready may not use a name.
-}
keptValue : Env -> Code -> State -> ( String, State )
keptValue env code =
    if isFixed env code then
        valueOf env code

    else
        valueOf env code >> kept


{-| Writes what must happen first, and gives the value as an expression that changes nothing.
-}
valueOf : Env -> Code -> State -> ( String, State )
valueOf env ((Code _ site op) as code) state =
    let
        all items next =
            state |> each (keptValue env) items |> (\( made, after ) -> next made after)
    in
    case op of
        Constant item ->
            state |> constant (kindOf env code) item

        Local local ->
            ( localName local, state )

        Value id given ->
            state
                |> withMethod env
                    id
                    (\method ->
                        if method.isTop && List.isEmpty method.keys then
                            Tuple.pair (global id)

                        else
                            call env given [] method
                    )

        Call id given items ->
            all items
                (\made after ->
                    let
                        ( functions, next ) =
                            after |> each (knownOf env) items
                    in
                    next |> withMethod env id (callKnowing env given functions made)
                )

        Closure id given ->
            state |> withMethod env id (closure env given)

        Again _ ->
            state |> problem "a loop starts over in the middle of an expression"

        External view kinds items ->
            all items (externalWith env site view (kinds |> List.map (Flat.substitute env.given)) items)

        Case item [] ->
            ( String.fromInt item.index, state )

        Case item items ->
            all items (\made -> boxIn (List.all (isFixed env) items) (String.fromInt item.index :: made))

        Reuse local item items ->
            if local == 0 then
                all items (\made -> box False (String.fromInt item.index :: made))

            else
                all items (reused (localName local))

        Flat.Tuple items ->
            all items (boxIn (List.all (isFixed env) items))

        ListOf items ->
            all items
                (\made after ->
                    if List.all (isFixed env) items then
                        made |> List.foldr (\item ( rest, next ) -> next |> readyRow [ item, rest ]) ( "0", after )

                    else
                        made |> List.foldr (\item ( rest, next ) -> next |> declare "n" (cons item rest)) ( "0", after )
                )

        Flat.Record fields ->
            all (fields |> List.map Tuple.second)
                (\made ->
                    List.map2 (\( name, _ ) item -> ( name, item )) fields made
                        |> Dict.fromList
                        |> Dict.values
                        |> box False
                )

        Update target fields ->
            all (target :: List.map Tuple.second fields) (updated (kindOf env target) (fields |> List.map Tuple.first))

        Overwrite target fields ->
            all (target :: List.map Tuple.second fields)
                (overwritten (kindOf env target) (fields |> List.map Tuple.first))

        Part target step ->
            let
                ( whole, next ) =
                    state |> keptValue env target
            in
            next |> stepInto (kindOf env target) step whole

        Apply head items ->
            all (head :: items)
                (\made after ->
                    case made of
                        function :: given ->
                            let
                                ( known, next ) =
                                    after |> knownOf env head
                            in
                            next |> applyTo known function given

                        [] ->
                            after |> problem "a call of nothing"
                )

        Negate item ->
            state
                |> valueOf env item
                |> Tuple.mapFirst
                    (\made ->
                        if primitive (kindOf env code) == "Float" then
                            "vf(-fl(" ++ made ++ "))"

                        else
                            "negated(" ++ made ++ ", " ++ placeIn env site ++ ")"
                    )

        If condition yes no ->
            state |> chosen env condition yes no

        Let parameter item body ->
            let
                ( inside, next ) =
                    state |> bound env parameter item
            in
            next |> valueOf inside body

        Match subject tree branches ->
            let
                ( name, next ) =
                    fresh "r" state

                finish body before =
                    let
                        ( made, after ) =
                            valueOf env body before
                    in
                    after |> line (name ++ " = " ++ made)
            in
            ( name, next |> line ("V " ++ name) |> match env subject tree branches finish )

        Impossible fault ->
            state |> problem fault

        -- `Marks` makes the other forms, and that is for .NET only.
        _ ->
            state |> problem "a program for C has no marks"


global : Int -> String
global id =
    "g" ++ String.fromInt id


{-| Whether C can have the value ready in the program itself. A record can't be, as `InPlace` may let it be changed.
-}
isFixed : Env -> Code -> Bool
isFixed env ((Code _ _ op) as code) =
    case op of
        Flat.Constant (Core.Number _) ->
            primitive (kindOf env code) /= "Float"

        Flat.Constant _ ->
            True

        Case _ items ->
            List.all (isFixed env) items

        Flat.Tuple items ->
            List.all (isFixed env) items

        ListOf items ->
            List.all (isFixed env) items

        _ ->
            False


boxIn : Bool -> List String -> State -> ( String, State )
boxIn isReady =
    if isReady then
        readyRow

    else
        box False


{-| A row of words that is there when the program starts. Equal rows are written once.
-}
readyRow : List String -> State -> ( String, State )
readyRow items state =
    let
        row =
            commas items

        key =
            "ready " ++ row
    in
    case Dict.get key state.names of
        Just name ->
            ( name, state )

        Nothing ->
            let
                name =
                    "c" ++ Hashes.quick row

                written =
                    "static const V " ++ name ++ "[] = { " ++ row ++ " };\n"
            in
            ( "(V)" ++ name
            , { state
                | names = Dict.insert key ("(V)" ++ name) state.names
                , rows = ( "(V)" ++ name, written ) :: state.rows
              }
            )


cons : String -> String -> String
cons item rest =
    "cons(" ++ commas [ item, rest ] ++ ")"


{-| Gives what the code after it is written with, which knows the function when it is one.
-}
bound : Env -> Parameter -> Code -> State -> ( Env, State )
bound env parameter item state =
    let
        ( made, afterItem ) =
            valueOf env item state

        ( known, next ) =
            afterItem |> knownOf env item
    in
    ( { env | known = Dict.update parameter.local (always known) env.known }
    , next |> line ("V " ++ localName parameter.local ++ " = " ++ made)
    )


{-| As one expression if neither side needs anything done first, as with `a && b`.
-}
chosen : Env -> Code -> Code -> Code -> State -> ( String, State )
chosen env condition yes no state =
    let
        ( test, afterTest ) =
            valueOf env condition state

        ( ( ifTrue, yesLines ), afterYes ) =
            afterTest |> within (valueOf env yes)

        ( ( ifFalse, noLines ), afterNo ) =
            afterYes |> within (valueOf env no)
    in
    if List.isEmpty yesLines && List.isEmpty noLines then
        ( "(" ++ test ++ " ? " ++ ifTrue ++ " : " ++ ifFalse ++ ")", afterNo )

    else
        let
            ( name, next ) =
                fresh "r" afterNo

            result made =
                [ Line (name ++ " = " ++ made) ]
        in
        ( name
        , next |> line ("V " ++ name) |> add (Choice test (yesLines ++ result ifTrue) (noLines ++ result ifFalse))
        )


updated : Type -> List String -> List String -> State -> ( String, State )
updated kind names made state =
    case ( kind, made ) of
        ( Checked.Record fields _, target :: items ) ->
            let
                changed =
                    List.map2 Tuple.pair names items |> Dict.fromList
            in
            state
                |> box False
                    (Dict.keys fields
                        |> List.indexedMap
                            (\index name -> Dict.get name changed |> Maybe.withDefault (partAt target index))
                    )

        _ ->
            state |> problem "an update of something that is not a record"


{-| Everything new is worked out before the first of it is written, as in `{ a | x = a.y, y = a.x }`.
-}
overwritten : Type -> List String -> List String -> State -> ( String, State )
overwritten kind names made state =
    case ( kind, made ) of
        ( Checked.Record fields _, target :: items ) ->
            let
                places =
                    Dict.keys fields |> List.indexedMap (\index name -> ( name, index )) |> Dict.fromList

                ( values, next ) =
                    state |> each (declare "w") items

                set ( name, value ) =
                    line (partAt target (Dict.get name places |> Maybe.withDefault 0) ++ " = " ++ value)
            in
            ( target, List.map2 Tuple.pair names values |> List.foldl set next )

        _ ->
            state |> problem "an update of something that is not a record"


{-| The new items are all worked out before the first one is written. The node has the same constructor already.
-}
reused : String -> List String -> State -> ( String, State )
reused name items state =
    let
        ( values, next ) =
            state |> each (declare "w") items

        set ( index, value ) =
            line (partAt name (index + 1) ++ " = " ++ value)
    in
    ( name, values |> List.indexedMap Tuple.pair |> List.foldl set next )


stepInto : Type -> Step -> String -> State -> ( String, State )
stepInto kind step whole state =
    case ( step, kind ) of
        ( Item index, _ ) ->
            ( partAt whole index, state )

        ( Head, _ ) ->
            ( partAt whole 0, state )

        ( Tail, _ ) ->
            ( partAt whole 1, state )

        ( Argument _ index, _ ) ->
            ( partAt whole (index + 1), state )

        ( Label name, Checked.Record fields _ ) ->
            if Dict.member name fields then
                ( partAt whole (Dict.keys fields |> List.filter (\other -> other < name) |> List.length), state )

            else
                state |> problem ("a record without " ++ name)

        ( Label name, _ ) ->
            state |> problem ("something that is not a record has no " ++ name)


operandOf : Type -> Operand
operandOf kind =
    case primitive kind of
        "Int" ->
            Whole

        "Float" ->
            Floating

        "String" ->
            Text

        _ ->
            Other


external : Env -> Int -> String -> List Type -> List String -> State -> ( String, State )
external env site view kinds items state =
    let
        operand =
            kinds |> List.head |> Maybe.map operandOf |> Maybe.withDefault Other
    in
    case ( NativeLibrary.call view operand items, kinds, items ) of
        ( Expression made, _, _ ) ->
            ( made, state )

        ( Placed name given, _, _ ) ->
            ( name ++ "(" ++ commas (given ++ [ placeIn env site ]) ++ ")", state )

        ( NeedsEquality isSame, kind :: _, [ one, other ] ) ->
            equal env kind one other state
                |> Tuple.mapFirst
                    (\same ->
                        if isSame then
                            same

                        else
                            "!" ++ same
                    )

        ( NeedsOrder test, kind :: _, [ one, other ] ) ->
            compared kind one other state |> Tuple.mapFirst (\order -> "(" ++ order ++ test ++ ")")

        ( NeedsOrderFunction name, _ :: kind :: _, _ ) ->
            orderOf kind state |> Tuple.mapFirst (\order -> name ++ "(" ++ commas (items ++ [ order ]) ++ ")")

        ( NeedsText around, kind :: _, value :: rest ) ->
            shower kind state
                |> Tuple.mapFirst
                    (\name ->
                        around ("text_shown(" ++ name ++ ", " ++ (List.head rest |> Maybe.withDefault value) ++ ")")
                    )

        ( NeedsCopies which name, _, _ ) ->
            state
                |> copierAt which kinds
                |> Tuple.mapFirst (\copies -> name ++ "(" ++ commas (items ++ [ copies ]) ++ ")")

        _ ->
            case ( view, items, Dict.get view env.library ) of
                ( "Elm.Kernel.String.at", [ place, letters ], _ ) ->
                    state |> letterAt False place letters

                ( _, _, Just method ) ->
                    let
                        given =
                            List.map2 Tuple.pair method.keys kinds |> List.filterMap variableOf |> Dict.fromList
                    in
                    state |> call { env | given = Dict.empty } given items method

                _ ->
                    state |> problem ("C has nothing for " ++ view)


{-| `Just` the letter at a place and where the next one is, or `Nothing`.
-}
letterAt : Bool -> String -> String -> State -> ( String, State )
letterAt onStack place letters state =
    let
        ( index, afterIndex ) =
            state |> declare "i" ("(" ++ place ++ " < 0 ? 0 : " ++ place ++ ")")

        ( length, afterLength ) =
            fresh "n" afterIndex

        ( name, next ) =
            fresh "r" afterLength

        ( ( made, found ), last ) =
            next |> within (box onStack [ "0", "char_at(TX(" ++ letters ++ "), " ++ index ++ ", &" ++ length ++ ")" ])

        ( row, steps ) =
            if onStack then
                ( found |> List.take 1, found |> List.drop 1 )

            else
                ( [], found )
    in
    ( name
    , row
        |> List.foldl add (last |> line ("V " ++ length ++ ", " ++ name))
        |> add
            (Choice (index ++ " < TX(" ++ letters ++ ")->n")
                (steps ++ [ Line (name ++ " = " ++ made) ])
                [ Line (name ++ " = 1") ]
            )
    )



-- MATCHES


{-| `subject` is its name in C. `shared` has the label of each branch that several leaves lead to. `finish` does what
is to be done with the value of a branch.
-}
type alias Deciding =
    { subject : String
    , kind : Type
    , branches : Dict Int ( List Parameter, Code )
    , shared : Dict Int String
    , finish : Code -> State -> State
    }


match : Env -> Code -> Tree -> List ( List Parameter, Code ) -> (Code -> State -> State) -> State -> State
match env subject tree branches finish state =
    let
        ( name, afterSubject ) =
            state |> subjectOf env (not (keepsWhole tree)) subject

        uses =
            leaves tree []

        ( shared, afterLabels ) =
            branches
                |> List.indexedMap (\index _ -> index)
                |> List.filter (\index -> (uses |> List.filter ((==) index) |> List.length) > 1)
                |> (\several -> each labelled several afterSubject)

        labelled index =
            fresh "branch_" >> Tuple.mapFirst (Tuple.pair index)

        deciding =
            { subject = name
            , kind = kindOf env subject
            , branches = branches |> List.indexedMap Tuple.pair |> Dict.fromList
            , shared = Dict.fromList shared
            , finish = finish
            }

        decided =
            branches
                |> List.concatMap Tuple.first
                |> List.foldl (\parameter -> line ("V " ++ localName parameter.local)) afterLabels
                |> decide env deciding tree
    in
    if List.isEmpty shared then
        decided

    else
        let
            ( end, next ) =
                fresh "after_" decided

            branch ( index, label ) before =
                case Dict.get index deciding.branches of
                    Just ( _, body ) ->
                        let
                            ( ( _, made ), after ) =
                                before |> within (finish body >> line ("goto " ++ end) >> Tuple.pair ())
                        in
                        after |> add (Labelled label made)

                    Nothing ->
                        before
        in
        shared |> List.foldl branch (next |> line ("goto " ++ end)) |> add (Labelled end [])


{-| Whether a branch gets the subject itself, and not only parts of it.
-}
keepsWhole : Tree -> Bool
keepsWhole tree =
    case tree of
        Leaf _ places ->
            List.member SubjectPlace places

        Switch _ cases otherwise ->
            List.any (Tuple.second >> keepsWhole) cases
                || (otherwise |> Maybe.map keepsWhole |> Maybe.withDefault False)

        Stuck _ ->
            False


{-| The branch of each leaf.
-}
leaves : Tree -> List Int -> List Int
leaves tree found =
    case tree of
        Leaf branch _ ->
            branch :: found

        Switch _ cases otherwise ->
            cases
                |> List.map Tuple.second
                |> List.foldl leaves (otherwise |> Maybe.map (\rest -> leaves rest found) |> Maybe.withDefault found)

        Stuck _ ->
            found


subjectOf : Env -> Bool -> Code -> State -> ( String, State )
subjectOf env onStack ((Code _ _ op) as code) state =
    let
        named ( made, next ) =
            next |> declare "s" made

        row before items =
            let
                ( made, next ) =
                    state |> each (keptValue env) items
            in
            next |> box onStack (before ++ made) |> named
    in
    case op of
        Local local ->
            ( localName local, state )

        Flat.Tuple items ->
            row [] items

        Case item ((_ :: _) as items) ->
            row [ String.fromInt item.index ] items

        External "Elm.Kernel.String.at" _ [ place, letters ] ->
            let
                ( index, afterIndex ) =
                    state |> keptValue env place

                ( whole, next ) =
                    afterIndex |> keptValue env letters
            in
            next |> letterAt onStack index whole

        _ ->
            state |> valueOf env code |> named


placeOf : Env -> Deciding -> Place -> State -> ( ( String, Type ), State )
placeOf env deciding at state =
    case at of
        SubjectPlace ->
            ( ( deciding.subject, deciding.kind ), state )

        PartPlace whole step kind ->
            let
                ( ( name, wholeKind ), next ) =
                    placeOf env deciding whole state
            in
            next |> stepInto wholeKind step name |> Tuple.mapFirst (\made -> ( made, Flat.substitute env.given kind ))


decide : Env -> Deciding -> Tree -> State -> State
decide env deciding tree state =
    case tree of
        Leaf index places ->
            case Dict.get index deciding.branches of
                Just ( parameters, body ) ->
                    let
                        set ( parameter, at ) before =
                            let
                                ( ( made, _ ), next ) =
                                    placeOf env deciding at before
                            in
                            next |> line (localName parameter.local ++ " = " ++ made)

                        ready =
                            List.map2 Tuple.pair parameters places |> List.foldl set state
                    in
                    case Dict.get index deciding.shared of
                        Just label ->
                            ready |> line ("goto " ++ label)

                        Nothing ->
                            ready |> deciding.finish body

                Nothing ->
                    state |> problem ("a match has no branch " ++ String.fromInt index) |> Tuple.second

        Switch at cases otherwise ->
            let
                ( subject, next ) =
                    placeOf env deciding at state
            in
            next |> tested env deciding subject cases otherwise

        Stuck fault ->
            state |> problem fault |> Tuple.second


{-| The last case needs no test when there is nothing else, as the checker has shown.
-}
tested : Env -> Deciding -> ( String, Type ) -> List ( Test, Tree ) -> Maybe Tree -> State -> State
tested env deciding subject cases otherwise state =
    case ( cases, otherwise ) of
        ( [], Just rest ) ->
            state |> decide env deciding rest

        ( [], Nothing ) ->
            state |> problem "a switch without cases" |> Tuple.second

        ( [ ( _, last ) ], Nothing ) ->
            state |> decide env deciding last

        ( ( test, yes ) :: rest, _ ) ->
            let
                ( condition, afterTest ) =
                    state |> conditionOf env subject test

                ( ( _, yesLines ), afterYes ) =
                    afterTest |> within (decide env deciding yes >> Tuple.pair ())

                ( ( _, noLines ), afterNo ) =
                    afterYes |> within (tested env deciding subject rest otherwise >> Tuple.pair ())
            in
            afterNo |> add (Choice condition yesLines noLines)


conditionOf : Env -> ( String, Type ) -> Test -> State -> ( String, State )
conditionOf env ( subject, kind ) test state =
    case test of
        NilTest ->
            ( "!" ++ subject, state )

        ConsTest ->
            ( subject, state )

        CaseTest item ->
            ( isCase env item subject, state )

        ConstantTest item ->
            let
                ( made, next ) =
                    state |> constant kind item
            in
            next |> equal env kind subject made



-- FUNCTIONS


{-| Code whose value is the method's result.
-}
tail : Env -> Code -> State -> State
tail env ((Code _ _ op) as code) state =
    case op of
        If condition yes no ->
            let
                ( test, afterTest ) =
                    valueOf env condition state

                ( ( _, yesLines ), afterYes ) =
                    afterTest |> within (tail env yes >> Tuple.pair ())

                ( ( _, noLines ), afterNo ) =
                    afterYes |> within (tail env no >> Tuple.pair ())
            in
            afterNo |> add (Choice test yesLines noLines)

        Let parameter item body ->
            let
                ( inside, next ) =
                    state |> bound env parameter item
            in
            next |> tail inside body

        Match subject tree branches ->
            state |> match env subject tree branches (tail env)

        Again items ->
            state |> again env items

        _ ->
            let
                ( made, next ) =
                    valueOf env code state
            in
            next |> line ("return " ++ made)


{-| All new arguments are worked out before any of them is set.
-}
again : Env -> List Code -> State -> State
again env items state =
    let
        isChanged ( parameter, Code _ _ op ) =
            op /= Local parameter.local

        one ( parameter, item ) before =
            valueOf env item before
                |> (\( made, next ) -> next |> declare "x" made)
                |> Tuple.mapFirst (Tuple.pair parameter)

        ( changed, afterItems ) =
            state |> each one (List.map2 Tuple.pair env.parameters items |> List.filter isChanged)
    in
    changed
        |> List.foldl (\( parameter, made ) -> line (localName parameter.local ++ " = " ++ made)) afterItems
        |> line "continue"


{-| Writes what was asked for, and what that asks for in turn. Each function is written apart from the others. So all
cores can work on them, and what the work took is given back after each.
-}
finishAll : Env -> List ( String, Task ) -> AllWritten -> AllWritten
finishAll env waiting whole =
    case waiting of
        [] ->
            whole

        _ ->
            let
                ( asked, next ) =
                    waiting |> List.map (\( _, task ) -> empty |> perform env task) |> gathered whole
            in
            finishAll env asked next


{-| Adds functions that were written apart, and gives what they ask for that nobody asked for before.
-}
gathered : AllWritten -> List State -> ( List ( String, Task ), AllWritten )
gathered whole states =
    states |> List.foldr gather ( [], whole )


gather : State -> ( List ( String, Task ), AllWritten ) -> ( List ( String, Task ), AllWritten )
gather state ( asked, whole ) =
    let
        isNew ( name, _ ) =
            not (Dict.member name whole.made)

        ( made, clashes ) =
            state.names |> Dict.foldl addName ( whole.made, [] )
    in
    ( List.filter isNew state.waiting ++ asked
    , { made = made
      , functions = state.functions ++ whole.functions
      , rows = (state.rows |> List.filter isNew |> List.map Tuple.second) ++ whole.rows
      , entries = state.entries ++ whole.entries
      , circular = state.circular ++ whole.circular
      , problems = clashes ++ state.problems ++ whole.problems
      }
    )


{-| Two things with the same fingerprint would get the same name.
-}
addName : String -> String -> ( Dict String String, List String ) -> ( Dict String String, List String )
addName key name ( made, clashes ) =
    case Dict.get name made of
        Nothing ->
            ( Dict.insert name key made, clashes )

        Just other ->
            if other == key then
                ( made, clashes )

            else
                ( made, (name ++ " stands for two things in C") :: clashes )


{-| Adds a function whose statements a step writes.
-}
define : String -> List String -> (State -> State) -> State -> State
define name parameters body state =
    let
        ( ( _, statements ), next ) =
            state |> within (body >> Tuple.pair ())
    in
    { next | functions = inText name parameters statements :: next.functions }


inText : String -> List String -> List Statement -> Written
inText name parameters statements =
    let
        function =
            { name = name, parameters = parameters, body = statements }
    in
    { prototype = NativeCode.prototype function, function = NativeCode.function function |> String.concat }


perform : Env -> Task -> State -> State
perform env task state =
    case task of
        Equality kind name ->
            state |> define name [ "a", "b" ] (equalityBody env kind)

        Order kind name ->
            state |> define name [ "a", "b" ] (orderBody env kind)

        Copying kind name ->
            state |> define name [ "a" ] (copyingBody env kind)

        Showing kind name ->
            state |> define name [ "a" ] (showingBody env kind)

        Entry function kinds name ->
            let
                items =
                    kinds |> List.indexedMap (\index _ -> partAt "a" index)

                ( copiers, next ) =
                    state
                        |> define name [ "a" ] (line ("return " ++ function ++ "(" ++ commas items ++ ")"))
                        |> each copierOrNone kinds
            in
            { next
                | entries =
                    ("static const Copier " ++ name ++ "_held[] = { " ++ commas (copiers ++ [ "0" ]) ++ " };\n")
                        :: ("static const Code " ++ name ++ "_code = { " ++ name ++ ", " ++ name ++ "_held };\n")
                        :: next.entries
            }

        Instance id given known name ->
            case Dict.get id env.methods of
                Just method ->
                    let
                        inside =
                            { env | given = given, known = known, method = Just method, parameters = method.parameters }
                    in
                    state |> withPlace inside method name |> writeMethod inside method name

                Nothing ->
                    state |> problem ("there is no method " ++ String.fromInt id) |> Tuple.second


{-| Where a function is that may go too deep, for the message when it does.
-}
withPlace : Env -> Method -> String -> State -> State
withPlace env method name state =
    case ( method.body, Set.member method.id env.circular ) of
        ( Code _ site _, True ) ->
            { state | circular = ( name, placeIn env site ) :: state.circular }

        _ ->
            state


writeMethod : Env -> Method -> String -> State -> State
writeMethod env method name state =
    let
        parameters =
            method.captures ++ method.parameters |> List.map (.local >> localName)

        loop before =
            let
                ( ( _, statements ), next ) =
                    before |> within (tail env method.body >> Tuple.pair ())
            in
            next |> add (Forever statements)

        work =
            name ++ "_work(" ++ commas parameters ++ ")"

        area before =
            before
                |> add (Choice "working" [ Line ("return " ++ work) ] [])
                |> line "enter()"
                |> line ("V r = " ++ work)
                |> line "leave()"
                |> copy (Flat.substitute env.given method.result) "r"
                |> (\( made, next ) -> next |> line ("return " ++ made))
    in
    if List.member method.id env.areas then
        state |> define (name ++ "_work") parameters loop |> define name parameters area

    else
        state |> define name parameters loop



-- PROGRAMS


dotted : GlobalName -> String
dotted name =
    String.join "." (name.home.name ++ [ name.name ])


{-| The method of a definition.
-}
find : List Method -> GlobalName -> Result String Method
find methods name =
    methods
        |> List.filter (\method -> method.isTop && method.owner == name.name && method.home == name.home)
        |> List.head
        |> Result.fromMaybe ("the program has no " ++ dotted name)


{-| The text of a program, or what is wrong with this compiler.
-}
write : Request -> Flattening.Program -> Result (List String) String
write request program =
    let
        look ( key, name ) state =
            case find program.methods name of
                Ok method ->
                    ( Just ( key, method ), state )

                Err fault ->
                    ( Nothing, { state | problems = fault :: state.problems } )

        ( library, afterLibrary ) =
            empty |> each look (Dict.toList request.library)

        ( areas, afterAreas ) =
            afterLibrary |> each look (request.areas |> List.map (Tuple.pair ()))

        ( roots, afterRoots ) =
            afterAreas |> each look (request.roots |> List.map (\( name, known ) -> ( known, name )))

        inAreas =
            areas |> List.filterMap (Maybe.map (\( _, method ) -> method.id))

        -- What the part written by hand or a type's own functions call.
        called =
            [ List.filterMap (Maybe.map Tuple.second) library
            , List.filterMap (Maybe.map Tuple.second) areas
            , List.filterMap (Maybe.map Tuple.second) roots
            ]
                |> List.concat
                |> List.map .id
                |> (++) (Dict.values program.contents)

        methods =
            program.methods
                |> Needed.only called
                |> InPlace.reuse (Dict.map (\_ -> .info) program.types) inAreas
                |> List.map (\method -> ( method.id, method ))
                |> Dict.fromList

        values =
            program.values |> List.filter (\id -> Dict.member id methods)

        env =
            { methods = methods
            , types = program.types
            , contents = program.contents
            , library = library |> List.filterMap identity |> Dict.fromList
            , areas = inAreas
            , sources =
                request.sources |> Dict.map (\_ { path, sites } -> { path = path, sites = Array.fromList sites })
            , circular = Needed.circular (Dict.values methods)
            , given = Dict.empty
            , method = Nothing
            , parameters = []
            , known = Dict.empty
            , worth = KnownCalls.worthKnowing methods
            }

        start id before =
            let
                ( made, next ) =
                    before |> withMethod env id (call env Dict.empty [])
            in
            next |> line (global id ++ " = " ++ made)

        ( names, asked ) =
            afterRoots
                |> define "start" [] (\before -> values |> List.foldl start before |> line "return 0")
                |> each
                    (\( known, method ) -> instance method Dict.empty Dict.empty >> Tuple.mapFirst (Tuple.pair known))
                    (roots |> List.filterMap identity)

        done =
            [ asked ]
                |> gathered { made = Dict.empty, functions = [], rows = [], entries = [], circular = [], problems = [] }
                |> (\( waiting, whole ) -> finishAll env waiting whole)
    in
    if List.isEmpty done.problems then
        Ok (textOf values names done)

    else
        Err (List.reverse done.problems)


empty : State
empty =
    { names = Dict.empty
    , next = 1
    , waiting = []
    , statements = []
    , functions = []
    , rows = []
    , entries = []
    , circular = []
    , problems = []
    }


textOf : List Int -> List ( String, String ) -> AllWritten -> String
textOf values names done =
    [ [ "runtime", "files", "shown", "bytes", "file_bytes", "child_process", "terminal", "connection" ]
        |> List.map (\name -> "#include \"" ++ name ++ ".h\"\n")
    , values |> List.map (\id -> "static V " ++ global id ++ ";\n")
    , List.reverse done.rows
    , done.functions |> List.map .prototype
    , done.entries
    , done.functions |> List.map .function
    , [ "static const char* circular_functions(void) {\n  return \"\"\n" ]
    , done.circular
        |> List.filter (\( _, place ) -> place /= "0")
        |> List.map (\( name, place ) -> "    \"" ++ name ++ "\\t\" " ++ place ++ " \"\\n\"\n")
    , [ "    ;\n}\n" ]
    , names |> List.map (\( known, name ) -> "#define " ++ known ++ " " ++ name ++ "\n")
    ]
        |> List.concat
        |> String.concat
