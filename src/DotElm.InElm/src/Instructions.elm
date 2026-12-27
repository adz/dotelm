module Instructions exposing
    ( Binding
    , Home
    , Outside
    , Shape(..)
    , Written
    , arity
    , packed
    , placeText
    , pointAt
    , problem
    , siteOf
    , write
    )

{-| Chooses the .NET instructions for the body of each plain method.

An instruction is one line of text. `@7` is the method with number 7 and `@7.get` what gives its value, `$7` is the
field with that value, `^7` the class of the method as a function value, and `>3` the place with the line `3:`. A line
`.line` says where the source of what follows is, and `.local` what a local is called there. The first
line has the types of the locals.

-}

import Array exposing (Array)
import Checked exposing (Scheme, Type(..), TypeName)
import Core exposing (Constant(..), Parameter, Place(..), Step(..), Test(..), Tree(..))
import Dict exposing (Dict)
import Flat exposing (Code(..), Given, Method, Op(..))
import Flattening
import Marks
import Naming exposing (Names, caseText, generic, homeName, labelText, typeText)
import Set
import Syntax exposing (Range(..))


{-| What .NET provides: the methods for what Elm has no body for, and the classes for types. A `limited` method takes
only some types where Elm takes any. It has its name and that of the type parameter with a constraint.
-}
type alias Outside =
    { functions : Dict String Binding, classes : Dict TypeName String, limited : Dict String ( String, String ) }


{-| `literal` is called instead when the last argument is a whole number in the code. A `placed` one also wants to know
where it is called. `needs` has the classes of the services that it uses.
-}
type alias Binding =
    { method : String
    , literal : Maybe String
    , placed : Bool
    , needs : List String
    , count : Int
    , parameters : List Shape
    , result : Shape
    }


{-| The code of a method, and the fields for the values in it that are made once, with their types.
-}
type alias Written =
    { code : List String, fields : List ( String, String ) }


{-| One of a method's own type parameters, or a type made of others.
-}
type Shape
    = Own Int
    | Parts String (List Shape)


{-| Where the source of a module is.
-}
type alias Home =
    { path : String, sites : List Range }


{-| What a call of a method from outside needs. `order` has the variable of the signature that each of the method's own
type parameters stands for, `variables` has all of the signature's, and `takes` the types that it gives the arguments.
-}
type alias Provided =
    { binding : Binding, order : List Int, variables : List Int, takes : List Type }


{-| What stays the same while one method is written.
-}
type alias Env =
    { names : Names
    , externals : Dict String Provided
    , methods : Dict Int Method
    , method : Method
    , arguments : List Parameter
    , path : String
    , sites : Array Range
    , isMakingOnce : Bool
    }


type Slot
    = Argument Int
    | Variable Int


{-| `lines` and `locals` have the last one first. `fixed` counts the values that are made once.
`isPointed` says that no instruction came after the last `.line`.
-}
type alias State =
    { lines : List String
    , locals : List String
    , nextLocal : Int
    , nextPlace : Int
    , slots : Dict Int Slot
    , depth : Int
    , fixed : Int
    , fields : List ( String, String )
    , isPointed : Bool
    }


{-| What `finish` makes of each method and its instructions. Those take much memory, which is given back after each
method, so that what is left should be small.
-}
write :
    (Method -> Written -> part)
    -> Outside
    -> Dict String Scheme
    -> Dict ( String, List String ) Home
    -> Naming.Known
    -> Flattening.Program
    -> List part
write finish outside schemes homes known program =
    let
        externals =
            outside.functions
                |> Dict.toList
                |> List.filterMap
                    (\( view, binding ) ->
                        Dict.get view schemes |> Maybe.map (\scheme -> ( view, external binding scheme ))
                    )
                |> Dict.fromList

        methods =
            program.methods |> List.map (\method -> ( method.id, method )) |> Dict.fromList

        home method =
            Dict.get ( method.home.package, method.home.name ) homes

        sources =
            homes |> Dict.map (\_ { sites } -> Array.fromList sites)

        env method =
            { names = Naming.inMethod outside.classes program.types known method.keys
            , externals = externals
            , methods = methods
            , method = method
            , arguments = method.captures ++ method.parameters
            , path = home method |> Maybe.map .path |> Maybe.withDefault ""
            , sites = sources |> Dict.get ( method.home.package, method.home.name ) |> Maybe.withDefault Array.empty
            , isMakingOnce = False
            }

        written method =
            let
                { lines, locals, fields } =
                    body (env method)
            in
            { code = (".locals " ++ String.join ";" (List.reverse locals)) :: List.reverse lines
            , fields = List.reverse fields
            }
    in
    program.methods |> List.map (\method -> finish method (written method))


body : Env -> State
body env =
    let
        ( restart, start ) =
            place
                { lines = []
                , locals = []
                , nextLocal = 0
                , nextPlace = 0
                , slots =
                    env.arguments |> List.indexedMap (\index { local } -> ( local, Argument index )) |> Dict.fromList
                , depth = 0
                , fixed = 0
                , fields = []
                , isPointed = False
                }

        guarded =
            if env.method.guarded then
                guard env start

            else
                start
    in
    guarded |> mark restart |> code env True env.method.body



-- WRITING


emit : String -> State -> State
emit text state =
    { state | lines = text :: state.lines, isPointed = False }


emitAll : List String -> State -> State
emitAll texts state =
    texts |> List.foldl emit state


place : State -> ( Int, State )
place state =
    ( state.nextPlace, { state | nextPlace = state.nextPlace + 1 } )


mark : Int -> State -> State
mark at state =
    { state | lines = (String.fromInt at ++ ":") :: state.lines }


jump : String -> Int -> State -> State
jump instruction to =
    emit (instruction ++ " >" ++ String.fromInt to)


newLocal : String -> State -> ( Int, State )
newLocal kind state =
    ( state.nextLocal, { state | nextLocal = state.nextLocal + 1, locals = kind :: state.locals } )


load : Int -> State -> State
load local =
    emit ("ldloc " ++ String.fromInt local)


store : Int -> State -> State
store local =
    emit ("stloc " ++ String.fromInt local)


push : Slot -> State -> State
push slot =
    case slot of
        Argument index ->
            emit ("ldarg " ++ String.fromInt index)

        Variable local ->
            load local


pushLocal : Int -> State -> State
pushLocal local state =
    case Dict.get local state.slots of
        Just slot ->
            push slot state

        Nothing ->
            impossible ("no local " ++ String.fromInt local) state


impossible : String -> State -> State
impossible fault =
    emit ("impossible " ++ fault)


{-| `.local` tells a debugger what a local is called in the source.
-}
hold : Parameter -> Slot -> State -> State
hold { local, name } slot state =
    let
        held =
            { state | slots = Dict.insert local slot state.slots }
    in
    case slot of
        Variable index ->
            { held | lines = (".local " ++ String.fromInt index ++ " " ++ name) :: state.lines }

        Argument _ ->
            held


{-| Says where the source of the next instruction is, if nothing has said so just before.
-}
point : Env -> Int -> State -> State
point env site state =
    if state.isPointed then
        state

    else
        case pointAt env.sites site of
            Just text ->
                { state | lines = text :: state.lines, isPointed = True }

            Nothing ->
                state


pointAt : Array Range -> Int -> Maybe String
pointAt sites site =
    case Array.get site sites of
        Just (Range _ line column _ lastLine lastColumn) ->
            if line > 0 then
                let
                    first =
                        min 65534 column

                    last =
                        if line == lastLine then
                            max (first + 1) (min 65535 lastColumn)

                        else
                            min 65535 lastColumn
                in
                Just (".line " ++ ([ line, first, lastLine, last ] |> List.map String.fromInt |> String.join " "))

            else
                Nothing

        Nothing ->
            Nothing


{-| Leaves what a fault says of its place: the definition, and its lines and columns in one number.
-}
placeOf : Env -> Int -> State -> State
placeOf env at =
    emitAll (placeText env.path env.sites env.method at)


placeText : String -> Array Range -> Method -> Int -> List String
placeText path sites { home, owner } at =
    [ quoted (path ++ " " ++ String.join "." home.name ++ "." ++ owner), "ldc.i8 " ++ packed sites at ]


packed : Array Range -> Int -> String
packed sites at =
    case Array.get at sites of
        Just (Range _ line column _ lastLine lastColumn) ->
            line
                * 17592186044416
                + min 4095 column
                * 4294967296
                + lastLine
                * 4096
                + min 4095 lastColumn
                |> String.fromInt

        Nothing ->
            "0"


quoted : String -> String
quoted text =
    "ldstr "
        ++ (text
                |> String.replace "\\" "\\\\"
                |> String.replace "\n" "\\n"
                |> String.replace "\u{000D}" "\\r"
           )


{-| A method that may call itself goes on with a new stack when this one is nearly full.
-}
guard : Env -> State -> State
guard env state =
    let
        ( enough, after ) =
            state |> emit "call DotElm.Stack::HasRoom" |> place

        kinds =
            List.map .kind env.arguments ++ [ env.method.result ] |> List.map (typeText env.names) |> String.join ","

        start =
            after |> jump "brtrue" enough
    in
    (if List.length env.arguments < 17 then
        start
            |> emit "ldnull"
            |> emit ("ldftn " ++ methodText env env.method.id Dict.empty)
            |> emit ("newobj System.Func<" ++ kinds ++ ">")
            |> emitAll (env.arguments |> List.indexedMap (\index _ -> "ldarg " ++ String.fromInt index))
            |> placeOf env (siteOf env.method.body)
            |> emit ("call DotElm.Stack::Continue<" ++ kinds ++ ">")
            |> emit "ret"

     else
        start |> placeOf env (siteOf env.method.body) |> emit "call DotElm.Faults::TooDeep" |> emit "throw"
    )
        |> mark enough


siteOf : Code -> Int
siteOf (Code _ at _) =
    at


kindOf : Code -> Type
kindOf (Code kind _ _) =
    kind



-- OUTSIDE


external : Binding -> Scheme -> Provided
external binding scheme =
    let
        ( takes, result ) =
            taken (List.length binding.parameters) scheme.body []

        found =
            List.map2 Tuple.pair (filled takes) binding.parameters
                |> List.foldl (\( kind, shape ) -> matched kind shape) Dict.empty
                |> matched result binding.result
    in
    { binding = binding, order = Dict.values found, variables = List.map .id scheme.variables, takes = takes }


{-| How many arguments the method takes, given the type of what it stands for.
-}
arity : Binding -> Type -> Int
arity binding kind =
    taken (List.length binding.parameters) kind [] |> Tuple.first |> List.length


{-| Whether the method takes and returns what Elm says of the function that it stands for.
-}
fits : Outside -> Dict TypeName Flattening.Layout -> Binding -> Scheme -> Bool
fits outside types binding scheme =
    let
        { order, takes } =
            external binding scheme

        ( _, result ) =
            taken (List.length binding.parameters) scheme.body []

        names =
            Naming.inMethod outside.classes types Dict.empty (List.map Checked.Variable order)
    in
    (binding.count == List.length scheme.variables)
        && (binding.count == List.length order)
        && (List.map (typeText names) (filled takes) == List.map shapeText binding.parameters)
        && (typeText names result == shapeText binding.result)


{-| Why no .NET code can stand for the function that the compiled modules call by this name.
-}
problem : Outside -> Dict TypeName Flattening.Layout -> String -> Maybe Scheme -> Maybe String
problem outside types view maybeScheme =
    case ( Dict.get view outside.functions, maybeScheme ) of
        ( Just binding, Just scheme ) ->
            if fits outside types binding scheme then
                Nothing

            else
                Just (unfit outside types view binding scheme)

        _ ->
            case Dict.get view outside.limited of
                Just ( method, parameter ) ->
                    Just
                        (view
                            ++ " takes any type, and "
                            ++ shownMethod method
                            ++ " limits "
                            ++ parameter
                            ++ " with a constraint."
                        )

                Nothing ->
                    Just ("No library provides " ++ view ++ ".")


shownMethod : String -> String
shownMethod =
    String.replace "::" "."


unfit : Outside -> Dict TypeName Flattening.Layout -> String -> Binding -> Scheme -> String
unfit outside types view binding scheme =
    let
        { order, takes } =
            external binding scheme

        ( _, result ) =
            taken (List.length binding.parameters) scheme.body []

        names =
            Naming.inMethod outside.classes types Dict.empty (List.map Checked.Variable order)

        method =
            shownMethod binding.method

        written parameters given =
            "(" ++ String.join ", " parameters ++ ") -> " ++ given
    in
    if binding.count /= List.length scheme.variables then
        view
            ++ " has "
            ++ String.fromInt (List.length scheme.variables)
            ++ " type variables, and "
            ++ method
            ++ " has "
            ++ String.fromInt binding.count
            ++ "."

    else
        view
            ++ " needs "
            ++ written (List.map (typeText names) (filled takes)) (typeText names result)
            ++ ", and "
            ++ method
            ++ " is "
            ++ written (List.map shapeText binding.parameters) (shapeText binding.result)
            ++ "."


shapeText : Shape -> String
shapeText shape =
    case shape of
        Own index ->
            "!!" ++ String.fromInt index

        Parts class items ->
            class ++ generic (List.map shapeText items)


{-| What each argument fills: a record a parameter for each field, and any other one.
-}
filled : List Type -> List Type
filled takes =
    takes
        |> List.concatMap
            (\kind ->
                case kind of
                    Checked.Record fields Nothing ->
                        Dict.values fields

                    _ ->
                        [ kind ]
            )


{-| The arguments that fill this many parameters, where a record fills one for each field, and what is left.
-}
taken : Int -> Type -> List Type -> ( List Type, Type )
taken count kind before =
    case ( kind, count > 0 ) of
        ( Function argument result, True ) ->
            let
                fills =
                    case argument of
                        Checked.Record fields Nothing ->
                            Dict.size fields

                        _ ->
                            1
            in
            taken (count - fills) result (argument :: before)

        _ ->
            ( List.reverse before, kind )


{-| Which variable each of a method's own type parameters is, by its place.
-}
matched : Type -> Shape -> Dict Int Int -> Dict Int Int
matched kind shape found =
    let
        inside items parts =
            if List.length items == List.length parts then
                List.map2 Tuple.pair items parts |> List.foldl (\( item, part ) -> matched item part) found

            else
                found
    in
    case ( kind, shape ) of
        ( Checked.Variable id, Own index ) ->
            if Dict.member index found then
                found

            else
                Dict.insert index id found

        ( Function argument result, Parts _ parts ) ->
            inside [ argument, result ] parts

        ( Named _ items, Parts _ parts ) ->
            inside items parts

        ( Checked.Tuple items, Parts _ parts ) ->
            inside items parts

        _ ->
            found


{-| A method, or its class as a function value, with the types it is used at.
-}
usedAt : Env -> Int -> Given -> String
usedAt env id given =
    case Dict.get id env.methods of
        Just { keys } ->
            keys |> List.map (Flat.substitute given >> typeText env.names) |> generic

        Nothing ->
            "?"


methodText : Env -> Int -> Given -> String
methodText env id given =
    "@" ++ String.fromInt id ++ usedAt env id given



-- CODE


{-| Leaves the value of the code. As the last thing that a method does, `isLast`, it returns it.

.NET follows an expression on its ordinary stack, so a deep one is put in a local now and then.

-}
code : Env -> Bool -> Code -> State -> State
code env isLast (Code kind at op) state =
    let
        start =
            point env at state
    in
    case op of
        Again items ->
            again env items start

        If condition yes no ->
            choice env isLast kind condition yes no start

        Let parameter given rest ->
            let
                ( local, next ) =
                    keep env given start
            in
            next |> hold parameter (Variable local) |> code env isLast rest

        Match subject tree branches ->
            match env isLast (Code kind at op) subject tree branches start

        _ ->
            let
                made =
                    if isWorthKeeping env kind op then
                        once env (Code kind at op) start

                    else
                        make env (Code kind at op) start
            in
            if isLast then
                emit "ret" made

            else
                made


value : Env -> Code -> State -> State
value env item state =
    let
        depth =
            state.depth + 1

        made =
            code env False item { state | depth = depth }

        after =
            if modBy 24 depth == 0 then
                let
                    ( local, next ) =
                        newLocal (typeText env.names (kindOf item)) made
                in
                next |> store local |> load local

            else
                made
    in
    { after | depth = depth - 1 }


values : Env -> List Code -> State -> State
values env items state =
    items |> List.foldl (value env) state


{-| Puts a value in a local of its own.
-}
keep : Env -> Code -> State -> ( Int, State )
keep env item state =
    let
        ( local, next ) =
            newLocal (typeText env.names (kindOf item)) state
    in
    ( local, next |> value env item |> store local )


again : Env -> List Code -> State -> State
again env items state =
    let
        held =
            List.length env.method.captures

        given =
            items |> List.indexedMap (\index _ -> "starg " ++ String.fromInt (held + index)) |> List.reverse
    in
    state |> values env items |> emitAll given |> jump "br" 0


{-| A value without anything unknown in it is made the first time that the program gets there. Two threads may both
make it, and either one will do.
-}
once : Env -> Code -> State -> State
once env item state =
    let
        fixed =
            state.fixed + 1

        name =
            env.method.name ++ ".once" ++ String.fromInt fixed

        field =
            homeName env.method.home ++ "::" ++ name

        ( ready, next ) =
            place { state | fixed = fixed, fields = ( name, typeText env.names (kindOf item) ) :: state.fields }
    in
    next
        |> emitAll [ "ldsfld " ++ field, "dup" ]
        |> jump "brtrue" ready
        |> emit "pop"
        |> make { env | isMakingOnce = True } item
        |> emitAll [ "dup", "stsfld " ++ field ]
        |> mark ready


isWorthKeeping : Env -> Type -> Op -> Bool
isWorthKeeping env kind op =
    let
        isWorth items =
            not (List.isEmpty items)
                && not env.isMakingOnce
                && not (List.isEmpty env.method.parameters)
                && List.all isFixed items
                && isClosed kind
    in
    case op of
        Case _ items ->
            isWorth items

        ListOf items ->
            isWorth items

        _ ->
            False


isFixed : Code -> Bool
isFixed (Code _ _ op) =
    case op of
        Constant _ ->
            True

        Case _ items ->
            List.all isFixed items

        Flat.Tuple items ->
            List.all isFixed items

        ListOf items ->
            List.all isFixed items

        _ ->
            False


isClosed : Type -> Bool
isClosed kind =
    case kind of
        Named _ items ->
            List.all isClosed items

        Checked.Tuple items ->
            List.all isClosed items

        Function argument result ->
            isClosed argument && isClosed result

        Checked.Variable _ ->
            False

        Checked.Record _ _ ->
            False

        _ ->
            True


make : Env -> Code -> State -> State
make env (Code kind at op) state =
    let
        self =
            typeText env.names kind
    in
    case op of
        Constant constant ->
            constantOf env kind at constant state

        Local local ->
            pushLocal local state

        Value id given ->
            stored env id given state

        Call id given items ->
            state
                |> captured env id
                |> values env items
                |> point env at
                |> emit ("call " ++ methodText env id given)

        Closure id given ->
            closure env id given state

        External view given items ->
            outsideCall env at view given items state

        Case constructor [] ->
            state |> emit ("ldsfld " ++ caseText env.names constructor kind ++ "::Value")

        Case constructor items ->
            state |> values env items |> emit ("newobj " ++ caseText env.names constructor kind)

        Reuse local constructor items ->
            if Dict.member (Checked.typeName constructor.owner) env.names.classes then
                -- The class was written in C#, where its fields can't be changed.
                state |> values env items |> emit ("newobj " ++ caseText env.names constructor kind)

            else
                reuse env kind local (caseText env.names constructor kind) items state

        Change target fields ->
            change env target fields state

        Shared item ->
            state |> value env item |> callMark "Shared" (typeText env.names (kindOf item))

        SharedIf local item ->
            state
                |> value env item
                |> pushPart env (Dict.get local state.slots |> Maybe.withDefault (Variable -1))
                |> emit "ldfld DotElm.ElmPart::Shared"
                |> callMark "SharedIf" (typeText env.names (kindOf item))

        Sharing captures item ->
            captures
                |> List.foldl
                    (\capture ->
                        pushLocal capture.local >> callMark "Shared" (typeText env.names capture.kind) >> emit "pop"
                    )
                    state
                |> value env item

        Flat.Tuple items ->
            state |> values env items |> emit ("newobj " ++ self)

        ListOf items ->
            list env kind items state

        Flat.Record fields ->
            record env self fields state

        Update target fields ->
            update env target fields state

        Overwrite target fields ->
            overwrite env target fields state

        Part target step ->
            state |> value env target |> stepInto env (kindOf target) step

        Apply head items ->
            apply env at head items state

        Negate item ->
            state
                |> value env item
                |> placeOf env at
                |> point env at
                |> emit ("call DotElm.Number::Negate<" ++ self ++ ">")

        Impossible fault ->
            impossible fault state

        _ ->
            impossible "control flow is not one value" state


constantOf : Env -> Type -> Int -> Constant -> State -> State
constantOf env kind at constant state =
    case constant of
        Number digits ->
            number env kind at digits state

        Bool isTrue ->
            state |> emit (truth isTrue)

        Char letter ->
            rune letter state

        Text text ->
            state |> emit (quoted text)

        Core.Unit ->
            let
                ( local, next ) =
                    newLocal "DotElm.Unit" state
            in
            load local next


truth : Bool -> String
truth isTrue =
    if isTrue then
        "ldc.i4 1"

    else
        "ldc.i4 0"


rune : String -> State -> State
rune letter =
    let
        letterCode =
            String.uncons letter |> Maybe.map (Tuple.first >> Char.toCode) |> Maybe.withDefault 0
    in
    emitAll [ "ldc.i4 " ++ String.fromInt letterCode, "newobj System.Text.Rune::.ctor(Int32)" ]


{-| A number of a type that is known only when it runs is made from both forms it can have.
-}
number : Env -> Type -> Int -> String -> State -> State
number env kind at digits state =
    let
        self =
            typeText env.names kind
    in
    if self == "int64" then
        state |> emit ("ldc.i8 " ++ digits)

    else if self == "float64" then
        state |> emit ("ldc.r8 " ++ digits)

    else if isWhole digits && isInt digits then
        state |> emitAll [ "ldc.i8 " ++ digits, "ldc.r8 " ++ digits, "call DotElm.Number::Literal<" ++ self ++ ">" ]

    else
        let
            description =
                if isWhole digits then
                    digits

                else
                    "a fraction"
        in
        state
            |> emitAll [ quoted description, "ldc.r8 " ++ digits ]
            |> placeOf env at
            |> emit ("call DotElm.Number::Large<" ++ self ++ ">")


isWhole : String -> Bool
isWhole digits =
    digits |> String.all (\digit -> Char.isDigit digit || digit == '-')


{-| Whether a whole number has a place in 64 bits.
-}
isInt : String -> Bool
isInt digits =
    let
        ( size, largest ) =
            if String.startsWith "-" digits then
                ( String.dropLeft 1 digits, "9223372036854775808" )

            else
                ( digits, "9223372036854775807" )
    in
    String.length size < 19 || (String.length size == 19 && size <= largest)


stored : Env -> Int -> Given -> State -> State
stored env id given state =
    case Dict.get id env.methods of
        Just { delayed, keys } ->
            if delayed || not (List.isEmpty keys) then
                state |> emit ("call @" ++ String.fromInt id ++ ".get" ++ usedAt env id given)

            else
                state |> emit ("ldsfld $" ++ String.fromInt id)

        Nothing ->
            impossible ("no method " ++ String.fromInt id) state


captured : Env -> Int -> State -> State
captured env id state =
    capturesOf env id |> List.foldl (.local >> pushLocal) state


capturesOf : Env -> Int -> List Parameter
capturesOf env id =
    Dict.get id env.methods |> Maybe.map .captures |> Maybe.withDefault []


closure : Env -> Int -> Given -> State -> State
closure env id given state =
    let
        self =
            "^" ++ String.fromInt id ++ usedAt env id given
    in
    if List.isEmpty (capturesOf env id) then
        state |> emit ("ldsfld " ++ self ++ "::Instance")

    else
        state |> captured env id |> emit ("newobj " ++ self)


outsideCall : Env -> Int -> String -> List Type -> List Code -> State -> State
outsideCall env at view given items state =
    case Dict.get view env.externals of
        Just { binding, order, variables, takes } ->
            let
                placed =
                    List.map2 Tuple.pair items takes
                        |> List.foldl (passed env) state
                        |> (if binding.placed then
                                placeOf env at

                            else
                                identity
                           )

                types =
                    List.map2 Tuple.pair variables given |> Dict.fromList

                chosen =
                    case ( binding.literal, items |> List.reverse |> List.head ) of
                        ( Just literal, Just (Code _ _ (Constant (Number digits))) ) ->
                            if isWhole digits then
                                literal

                            else
                                binding.method

                        _ ->
                            binding.method

                -- The library has a second version of these, which writes into an array without a mark.
                version =
                    if env.method.isMarked && Marks.isChange view then
                        chosen ++ "Marked"

                    else
                        chosen

                used =
                    order
                        |> List.map
                            (\id -> Dict.get id types |> Maybe.map (typeText env.names) |> Maybe.withDefault "?")
            in
            placed |> point env at |> emit ("call " ++ version ++ generic used)

        Nothing ->
            impossible ("no library provides " ++ view) state


{-| A record that the signature names goes in as its fields.
-}
passed : Env -> ( Code, Type ) -> State -> State
passed env ( item, taking ) state =
    let
        made =
            value env item state
    in
    case taking of
        Checked.Record fields Nothing ->
            let
                self =
                    typeText env.names (kindOf item)

                ( whole, next ) =
                    newLocal self made
            in
            Dict.keys fields
                |> List.foldl (\name -> load whole >> emit ("ldfld " ++ self ++ "::" ++ name)) (store whole next)

        _ ->
            made


{-| A short list is made from its end, and a longer one by way of an array.
-}
list : Env -> Type -> List Code -> State -> State
list env kind items state =
    let
        self =
            typeText env.names kind

        count =
            List.length items
    in
    if count <= 16 then
        state
            |> values env items
            |> emit ("ldsfld " ++ self ++ "::Empty")
            |> emitAll (List.repeat count ("newobj " ++ self))

    else
        let
            item =
                case kind of
                    Named _ [ one ] ->
                        typeText env.names one

                    _ ->
                        "?"

            ( array, next ) =
                state
                    |> emitAll [ "ldc.i4 " ++ String.fromInt count, "newarr " ++ item ]
                    |> newLocal (item ++ "[]")

            put ( index, one ) =
                load array >> emit ("ldc.i4 " ++ String.fromInt index) >> value env one >> emit ("stelem " ++ item)
        in
        items
            |> List.indexedMap Tuple.pair
            |> List.foldl put (store array next)
            |> load array
            |> emit ("call " ++ self ++ "::Of")



-- RECORDS


{-| The fields are worked out as they are written, and go in by their names.
-}
record : Env -> String -> List ( String, Code ) -> State -> State
record env self fields state =
    let
        names =
            List.map Tuple.first fields
    in
    if List.sort names == names then
        state |> values env (List.map Tuple.second fields) |> emit ("newobj " ++ self)

    else
        let
            ( kept, next ) =
                keepAll env fields state
        in
        Dict.values kept |> List.foldl load next |> emit ("newobj " ++ self)


keepAll : Env -> List ( String, Code ) -> State -> ( Dict String Int, State )
keepAll env fields state =
    fields
        |> List.foldl
            (\( name, item ) ( kept, before ) ->
                keep env item before |> Tuple.mapFirst (\local -> Dict.insert name local kept)
            )
            ( Dict.empty, state )


update : Env -> Code -> List ( String, Code ) -> State -> State
update env target fields state =
    let
        self =
            typeText env.names (kindOf target)

        ( before, next ) =
            keep env target state

        ( kept, after ) =
            keepAll env fields next
    in
    case kindOf target of
        Checked.Record all Nothing ->
            let
                field name =
                    case Dict.get name kept of
                        Just local ->
                            load local

                        Nothing ->
                            load before >> emit ("ldfld " ++ self ++ "::" ++ name)
            in
            Dict.keys all |> List.foldl field after |> emit ("newobj " ++ self)

        _ ->
            copyOpen env (kindOf target) before kept fields after


{-| A record of which only some fields are known here is copied by itself, once for each field.
-}
copyOpen : Env -> Type -> Int -> Dict String Int -> List ( String, Code ) -> State -> State
copyOpen env kind before kept fields state =
    let
        copy ( name, _ ) =
            case Dict.get name kept of
                Just local ->
                    emit ("box " ++ typeText env.names kind)
                        >> load local
                        >> emit ("callvirt " ++ labelText env.names kind name ++ "::with_" ++ name)

                Nothing ->
                    identity
    in
    fields |> List.foldl copy (load before state)


{-| Everything new is worked out before the first of it is written, as in `{ a | x = a.y, y = a.x }`.
-}
overwrite : Env -> Code -> List ( String, Code ) -> State -> State
overwrite env target fields state =
    case kindOf target of
        Checked.Record _ Nothing ->
            let
                self =
                    typeText env.names (kindOf target)

                ( before, next ) =
                    keep env target state

                ( kept, after ) =
                    keepAll env fields next

                put ( name, _ ) =
                    case Dict.get name kept of
                        Just local ->
                            load before >> load local >> emit ("stfld " ++ self ++ "::" ++ name)

                        Nothing ->
                            identity
            in
            fields |> List.foldl put after |> load before

        _ ->
            update env target fields state


callMark : String -> String -> State -> State
callMark name kind =
    emit ("call DotElm.Marks::" ++ name ++ "<" ++ kind ++ ">")


{-| Where any record may come, .NET has to be told that it is a value that can have a mark.
-}
asPart : String -> State -> State
asPart kind =
    if String.startsWith "!!" kind then
        emitAll [ "box " ++ kind, "call System.Runtime.CompilerServices.Unsafe::As<DotElm.ElmPart>" ]

    else
        identity


pushPart : Env -> Slot -> State -> State
pushPart env slot state =
    let
        kind =
            case slot of
                Argument index ->
                    List.drop index env.arguments |> List.head |> Maybe.map (.kind >> typeText env.names)

                Variable local ->
                    List.drop (state.nextLocal - 1 - local) state.locals |> List.head
    in
    state |> push slot |> asPart (Maybe.withDefault "" kind)


{-| Writes into the old value when nobody else has it, and else does what `copy` does. Leaves the value.
-}
writeOrCopy : (State -> State) -> List ( String, Int ) -> (State -> State) -> State -> State
writeOrCopy old fields copy state =
    let
        ( isShared, next ) =
            place state

        ( isDone, after ) =
            place next
    in
    after
        |> old
        |> emit "ldfld DotElm.ElmPart::Shared"
        |> jump "brtrue" isShared
        |> (\start ->
                fields |> List.foldl (\( field, local ) -> old >> load local >> emit ("stfld " ++ field)) start
           )
        |> old
        |> jump "br" isDone
        |> mark isShared
        |> copy
        |> mark isDone


{-| `self` is the class of the constructor, and the local has a value of that.
-}
reuse : Env -> Type -> Int -> String -> List Code -> State -> State
reuse env kind local self items state =
    let
        ( kept, next ) =
            Checked.each (keep env) items state

        ( result, withResult ) =
            newLocal (typeText env.names kind) next

        ( old, ready ) =
            newLocal self withResult

        fields =
            kept |> List.indexedMap (\index item -> ( self ++ "::Item" ++ String.fromInt index, item ))
    in
    ready
        |> pushLocal local
        |> emit ("call System.Runtime.CompilerServices.Unsafe::As<" ++ self ++ ">")
        |> store old
        |> writeOrCopy (load old) fields (\start -> kept |> List.foldl load start |> emit ("newobj " ++ self))
        |> store result
        |> load result


change : Env -> Code -> List ( String, Code ) -> State -> State
change env target fields state =
    let
        self =
            typeText env.names (kindOf target)

        ( before, next ) =
            keep env target state
    in
    case kindOf target of
        Checked.Record all Nothing ->
            let
                ( kept, after ) =
                    keepAll env fields next

                written =
                    fields
                        |> List.filterMap
                            (\( name, _ ) -> Dict.get name kept |> Maybe.map (Tuple.pair (self ++ "::" ++ name)))

                part ( name, kind ) =
                    case Dict.get name kept of
                        Just local ->
                            load local

                        Nothing ->
                            load before
                                >> emit ("ldfld " ++ self ++ "::" ++ name)
                                >> callMark "Shared" (typeText env.names kind)
            in
            after
                |> writeOrCopy (load before)
                    written
                    (\start -> Dict.toList all |> List.foldl part start |> emit ("newobj " ++ self))

        _ ->
            let
                ( kept, after ) =
                    next
                        |> load before
                        |> asPart self
                        |> emit "callvirt DotElm.ElmPart::ShareParts"
                        |> keepAll env fields
            in
            copyOpen env (kindOf target) before kept fields after


{-| Goes from the value that is there to a part of it.
-}
stepInto : Env -> Type -> Step -> State -> State
stepInto env kind step =
    let
        self =
            typeText env.names kind
    in
    case step of
        Item index ->
            emit ("ldfld " ++ self ++ "::Item" ++ String.fromInt index)

        Head ->
            emit ("ldfld " ++ self ++ "::Head")

        Tail ->
            emit ("call " ++ self ++ "::get_Tail")

        Core.Argument constructor index ->
            let
                owner =
                    caseText env.names constructor kind
            in
            emitAll
                [ "call System.Runtime.CompilerServices.Unsafe::As<" ++ owner ++ ">"
                , "ldfld " ++ owner ++ "::Item" ++ String.fromInt index
                ]

        Label name ->
            case kind of
                Checked.Record _ (Just _) ->
                    emitAll [ "box " ++ self, "callvirt " ++ labelText env.names kind name ++ "::get_" ++ name ]

                _ ->
                    emit ("ldfld " ++ self ++ "::" ++ name)



-- FUNCTION VALUES


{-| All arguments come before the first call, even when one call cannot take them all.
-}
apply : Env -> Int -> Code -> List Code -> State -> State
apply env at head items state =
    let
        start =
            value env head state
    in
    if List.length items <= 5 then
        start |> values env items |> applied env at (kindOf head) (List.length items)

    else
        let
            ( kept, next ) =
                Checked.each (keep env) items start
        in
        inFives env at (kindOf head) kept next


inFives : Env -> Int -> Type -> List Int -> State -> State
inFives env at kind kept state =
    let
        now =
            List.take 5 kept

        rest =
            List.drop 5 kept

        next =
            now |> List.foldl load state |> applied env at kind (List.length now)
    in
    if List.isEmpty rest then
        next

    else
        inFives env at (firstArguments (List.length now) kind [] |> Tuple.second) rest next


{-| Calls the function value below this many arguments.
-}
applied : Env -> Int -> Type -> Int -> State -> State
applied env at kind count state =
    let
        ( takes, result ) =
            firstArguments count kind []

        types =
            takes ++ [ result ] |> List.map (typeText env.names) |> generic

        -- `Give` is for a caller that keeps nothing of what it gives.
        called =
            if env.method.isMarked then
                "Give"

            else
                "Call"
    in
    state
        |> point env at
        |> emit
            (if count == 1 then
                "callvirt DotElm.Fn" ++ types ++ "::" ++ called

             else
                "call DotElm.Apply::" ++ called ++ String.fromInt count ++ types
            )


firstArguments : Int -> Type -> List Type -> ( List Type, Type )
firstArguments count kind before =
    case ( kind, count > 0 ) of
        ( Function one result, True ) ->
            firstArguments (count - 1) result (one :: before)

        _ ->
            ( List.reverse before, kind )



-- CHOICES


{-| How each of several pieces of code ends, and what comes after them all.
-}
type alias Joined =
    { branch : Code -> State -> State, finish : State -> State }


join : Env -> Bool -> Type -> State -> ( Joined, State )
join env isLast kind state =
    if isLast then
        ( { branch = code env True, finish = identity }, state )

    else
        let
            ( result, next ) =
                newLocal (typeText env.names kind) state

            ( after, ready ) =
                place next
        in
        ( { branch = \item -> value env item >> store result >> jump "br" after
          , finish = mark after >> load result
          }
        , ready
        )


choice : Env -> Bool -> Type -> Code -> Code -> Code -> State -> State
choice env isLast kind condition yes no state =
    let
        ( { branch, finish }, next ) =
            state |> value env condition |> join env isLast kind
    in
    next |> choices env branch yes no |> finish


{-| A chain of these is flat, however long.
-}
choices : Env -> (Code -> State -> State) -> Code -> Code -> State -> State
choices env branch yes no state =
    let
        ( other, next ) =
            place state

        after =
            next |> jump "brfalse" other |> branch yes |> mark other
    in
    case no of
        Code _ _ (If condition yesNext noNext) ->
            after |> value env condition |> choices env branch yesNext noNext

        _ ->
            branch no after


{-| A match while it is written. A branch that several leaves lead to is `shared`: it is written once, after them all,
and has a place and locals for its parameters.
-}
type alias Deciding =
    { at : Int
    , subject : Type
    , root : Slot
    , branches : Dict Int ( List Parameter, Code )
    , shared : Dict Int ( Int, List Int )
    , branch : Code -> State -> State
    }


match : Env -> Bool -> Code -> Code -> Tree -> List ( List Parameter, Code ) -> State -> State
match env isLast (Code kind at _) subject tree branches state =
    let
        ( root, found ) =
            case subject of
                Code _ _ (Local local) ->
                    ( Dict.get local state.slots |> Maybe.withDefault (Variable -1), state )

                _ ->
                    keep env subject state |> Tuple.mapFirst Variable

        ( { branch, finish }, next ) =
            join env isLast kind found

        leads =
            leaves tree Dict.empty

        ( shared, ready ) =
            branches
                |> List.indexedMap Tuple.pair
                |> List.filter (\( index, _ ) -> (Dict.get index leads |> Maybe.withDefault 0) > 1)
                |> List.foldl (share env) ( Dict.empty, next )

        deciding =
            { at = at
            , subject = kindOf subject
            , root = root
            , branches = branches |> List.indexedMap Tuple.pair |> Dict.fromList
            , shared = shared
            , branch = branch
            }
    in
    ready |> decide env deciding Dict.empty tree |> sharedBranches deciding |> finish


leaves : Tree -> Dict Int Int -> Dict Int Int
leaves tree found =
    case tree of
        Leaf index _ ->
            Dict.insert index (1 + (Dict.get index found |> Maybe.withDefault 0)) found

        Switch _ cases otherwise ->
            (cases |> List.map Tuple.second |> List.foldl leaves found)
                |> (otherwise |> Maybe.map leaves |> Maybe.withDefault identity)

        Stuck _ ->
            found


share :
    Env
    -> ( Int, ( List Parameter, Code ) )
    -> ( Dict Int ( Int, List Int ), State )
    -> ( Dict Int ( Int, List Int ), State )
share env ( index, ( parameters, _ ) ) ( shared, state ) =
    let
        ( start, next ) =
            place state

        ( locals, after ) =
            Checked.each (\parameter -> newLocal (typeText env.names parameter.kind)) parameters next
    in
    ( Dict.insert index ( start, locals ) shared, after )


sharedBranches : Deciding -> State -> State
sharedBranches deciding state =
    deciding.shared
        |> Dict.toList
        |> List.foldl
            (\( index, ( start, locals ) ) before ->
                case Dict.get index deciding.branches of
                    Just ( parameters, item ) ->
                        List.map2 (\parameter target -> hold parameter (Variable target)) parameters locals
                            |> List.foldl (\step -> step) (mark start before)
                            |> deciding.branch item

                    Nothing ->
                        before
            )
            state


{-| What tells two places in one subject apart.
-}
placeKey : Place -> String
placeKey at =
    case at of
        SubjectPlace ->
            ""

        PartPlace whole step _ ->
            placeKey whole
                ++ (case step of
                        Item index ->
                            "." ++ String.fromInt index

                        Head ->
                            ".h"

                        Tail ->
                            ".t"

                        Core.Argument constructor index ->
                            "." ++ constructor.name ++ String.fromInt index

                        Label name ->
                            "." ++ name
                   )


placeKind : Deciding -> Place -> Type
placeKind deciding at =
    case at of
        SubjectPlace ->
            deciding.subject

        PartPlace _ _ kind ->
            kind


{-| Reads a place only when no test above it has done so already.
-}
find : Env -> Deciding -> Place -> ( Dict String Slot, State ) -> ( Slot, ( Dict String Slot, State ) )
find env deciding at ( known, state ) =
    case at of
        SubjectPlace ->
            ( deciding.root, ( known, state ) )

        PartPlace whole step kind ->
            let
                key =
                    placeKey at
            in
            case Dict.get key known of
                Just slot ->
                    ( slot, ( known, state ) )

                Nothing ->
                    let
                        ( slot, ( before, next ) ) =
                            find env deciding whole ( known, state )

                        ( local, after ) =
                            next
                                |> push slot
                                |> stepInto env (placeKind deciding whole) step
                                |> newLocal (typeText env.names kind)
                    in
                    ( Variable local, ( Dict.insert key (Variable local) before, store local after ) )


decide : Env -> Deciding -> Dict String Slot -> Tree -> State -> State
decide env deciding known tree state =
    case tree of
        Leaf index places ->
            leaf env deciding known index places state

        Switch at cases otherwise ->
            let
                ( slot, ( found, next ) ) =
                    find env deciding at ( known, state )

                -- Without a default, the last case needs no test.
                ( tested, fallback ) =
                    case ( otherwise, List.reverse cases ) of
                        ( Just rest, _ ) ->
                            ( cases, rest )

                        ( Nothing, ( _, last ) :: before ) ->
                            ( List.reverse before, last )

                        ( Nothing, [] ) ->
                            ( [], Stuck "a match without cases" )
            in
            case tested of
                ( CaseTest _, _ ) :: _ :: _ :: _ ->
                    byTag env deciding found slot tested fallback next

                _ ->
                    tested
                        |> List.foldl (oneTest env deciding found slot (placeKind deciding at)) next
                        |> decide env deciding found fallback

        Stuck fault ->
            impossible fault state


oneTest : Env -> Deciding -> Dict String Slot -> Slot -> Type -> ( Test, Tree ) -> State -> State
oneTest env deciding known slot kind ( test, tree ) state =
    let
        ( other, next ) =
            place state
    in
    next
        |> push slot
        |> testing env deciding.at kind test other
        |> decide env deciding known tree
        |> mark other


leaf : Env -> Deciding -> Dict String Slot -> Int -> List Place -> State -> State
leaf env deciding known index places state =
    let
        ( slots, ( found, ready ) ) =
            Checked.each (find env deciding) places ( known, state )

        taking =
            Dict.get index deciding.branches |> Maybe.map Tuple.first |> Maybe.withDefault []

        next =
            if Set.isEmpty env.method.inheriting then
                ready

            else
                List.map3 (\parameter at slot -> inherit env deciding found parameter at slot) taking places slots
                    |> List.foldl (\step -> step) ready
    in
    case ( Dict.get index deciding.shared, Dict.get index deciding.branches ) of
        ( Just ( start, locals ), _ ) ->
            List.map2 (\slot target -> push slot >> store target) slots locals
                |> List.foldl (\step -> step) next
                |> jump "br" start

        ( Nothing, Just ( parameters, item ) ) ->
            List.map2 hold parameters slots
                |> List.foldl (\step -> step) next
                |> deciding.branch item

        ( Nothing, Nothing ) ->
            impossible "a leaf without a branch" next


{-| A part of a value with a mark gets one too, and so does what is further in.
-}
inherit : Env -> Deciding -> Dict String Slot -> Parameter -> Place -> Slot -> State -> State
inherit env deciding known parameter at slot state =
    case at of
        PartPlace whole _ _ ->
            if Set.member parameter.local env.method.inheriting then
                let
                    ( isShared, next ) =
                        place state

                    ( isDone, after ) =
                        place next

                    slotOf one =
                        if one == SubjectPlace then
                            deciding.root

                        else
                            Dict.get (placeKey one) known |> Maybe.withDefault (Variable -1)

                    look one =
                        if Marks.isMarkable (placeKind deciding one) then
                            pushPart env (slotOf one)
                                >> emit "ldfld DotElm.ElmPart::Shared"
                                >> jump "brtrue" isShared

                        else
                            -- A list has no mark, so what was in one always gets its own.
                            jump "br" isShared
                in
                around whole
                    |> List.foldl look after
                    |> jump "br" isDone
                    |> mark isShared
                    |> push slot
                    |> callMark "Shared" (typeText env.names parameter.kind)
                    |> emit "pop"
                    |> mark isDone

            else
                state

        SubjectPlace ->
            state


{-| The place and those that it is in.
-}
around : Place -> List Place
around at =
    case at of
        PartPlace whole _ _ ->
            at :: around whole

        SubjectPlace ->
            [ at ]


{-| Goes to one of several constructors by its number.
-}
byTag : Env -> Deciding -> Dict String Slot -> Slot -> List ( Test, Tree ) -> Tree -> State -> State
byTag env deciding known slot tested fallback state =
    let
        tagOf test =
            case test of
                CaseTest constructor ->
                    constructor.index

                _ ->
                    -1

        start ( test, tree ) before =
            place before |> Tuple.mapFirst (\at -> ( tagOf test, at, tree ))

        ( starts, named ) =
            Checked.each start tested state

        ( rest, next ) =
            place named

        byNumber =
            starts |> List.map (\( tag, at, _ ) -> ( tag, at )) |> Dict.fromList

        table =
            List.range 0 (Dict.keys byNumber |> List.maximum |> Maybe.withDefault 0)
                |> List.map
                    (\tag -> ">" ++ String.fromInt (Dict.get tag byNumber |> Maybe.withDefault rest))
                |> String.join " "
    in
    starts
        |> List.foldl (\( _, at, tree ) -> mark at >> decide env deciding known tree)
            (next
                |> push slot
                |> emitAll [ "ldfld DotElm.ElmUnion::Tag", "switch " ++ table ]
                |> mark rest
                |> decide env deciding known fallback
            )


{-| Tests the value that is there, and goes to the next test if it is something else.
-}
testing : Env -> Int -> Type -> Test -> Int -> State -> State
testing env at kind test other =
    case test of
        CaseTest constructor ->
            emitAll [ "ldfld DotElm.ElmUnion::Tag", "ldc.i4 " ++ String.fromInt constructor.index ]
                >> jump "bne.un" other

        NilTest ->
            emit ("call " ++ typeText env.names kind ++ "::get_Tail") >> jump "brtrue" other

        ConsTest ->
            emit ("call " ++ typeText env.names kind ++ "::get_Tail") >> jump "brfalse" other

        ConstantTest (Bool True) ->
            jump "brfalse" other

        ConstantTest (Bool False) ->
            jump "brtrue" other

        ConstantTest (Text text) ->
            emitAll [ quoted text, "call string::Equals(String,String)" ] >> jump "brfalse" other

        ConstantTest (Char letter) ->
            rune letter >> emit "call System.Text.Rune::op_Equality" >> jump "brfalse" other

        ConstantTest (Number digits) ->
            let
                self =
                    typeText env.names kind
            in
            if self == "int64" || self == "float64" then
                number env kind at digits >> jump "bne.un" other

            else
                emitAll [ "ldc.i8 " ++ digits, "ldc.r8 " ++ digits, "call DotElm.Number::Is<" ++ self ++ ">" ]
                    >> jump "brfalse" other

        ConstantTest Core.Unit ->
            impossible "a pattern cannot hold ()"
