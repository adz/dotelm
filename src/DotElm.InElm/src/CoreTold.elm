module CoreTold exposing (lines)

{-| Core as text for the tool, whose prover works on it. Each line has one thing, and what that is made of comes after
it in the order of its fields. In front of what there can be several of is how many there are.

Types would be nearly all of the text, because a record's type has those of all its fields. So a line that starts with
`@` says what the next type is made of, once, and everywhere else a type is its number. An expression has `=` when what
is around it already says its type, and `.` when its parts do.

Every function here puts lines in front of those that are there, so a pipe has the last ones first.

-}

import Checked exposing (Constraint(..), GlobalName, ModuleId, Type(..), TypeName, VariableInfo)
import Core
    exposing
        ( Binding(..)
        , Branch(..)
        , Case
        , Constant(..)
        , Expr(..)
        , Form(..)
        , Group(..)
        , Module
        , Place(..)
        , Step(..)
        , Test(..)
        , Tree(..)
        )
import Dict exposing (Dict)
import Set
import Syntax exposing (ConditionKind(..), Located(..), Range(..), TypeField(..), TypeSyntax(..))
import Types


{-| First the types that hold others, each with the function that lists what is in one, then every module after its
path.
-}
lines : Dict TypeName GlobalName -> Dict ( String, List String ) String -> List Module -> String
lines contents paths modules =
    let
        pathOf { package, name } =
            Dict.get ( package, name ) paths |> Maybe.withDefault ""

        heads =
            List.concatMap headsOf modules

        head ( name, { variables, body } ) rest =
            rest |> typed body |> several variable variables |> plain (nameText (globalName name))

        one env item rest =
            rest |> moduleLines env item |> line (pathOf item.home)

        listed ( name, function ) rest =
            rest |> plain (nameText function) |> plain (nameText (globalName name))
    in
    []
        |> several (one { heads = Dict.fromList heads, locals = Dict.empty }) modules
        |> several head heads
        |> several listed (Dict.toList contents)
        |> numbered
        |> String.join "\n"


moduleLines : Env -> Writer Module
moduleLines env item rest =
    rest
        |> several (rangeText >> plain) item.sites
        |> several external (Dict.toList item.externals)
        |> several line (Set.toList item.exports)
        |> several (definitions env) item.definitions
        |> several typeDefinition item.types
        |> several (invariant env) item.invariants
        |> several (condition env) item.conditions
        |> several annotation (Dict.toList item.annotations)
        |> line (homeText item.home)



-- PARTS


type Line
    = Plain String
    | Typed Type


{-| What puts an item in front of other lines.
-}
type alias Writer item =
    item -> List Line -> List Line


several : Writer item -> Writer (List item)
several write items rest =
    Plain (String.fromInt (List.length items)) :: List.foldr write rest items


optional : Writer item -> Writer (Maybe item)
optional write item =
    item |> Maybe.map List.singleton |> Maybe.withDefault [] |> several write


{-| For a line that can hold no line's end.
-}
plain : Writer String
plain text rest =
    Plain text :: rest


line : Writer String
line text rest =
    Plain (escaped text) :: rest


typed : Writer Type
typed kind rest =
    Typed kind :: rest


truth : Bool -> String
truth value =
    if value then
        "1"

    else
        "0"


{-| Without a line's end, and without the mark that stands for one.
-}
escaped : String -> String
escaped text =
    if String.contains "\\" text || String.contains "\n" text || String.contains "\u{000D}" text then
        text
            |> String.replace "\\" "\\\\"
            |> String.replace "\n" "\\n"
            |> String.replace "\u{000D}" "\\r"

    else
        text


homeText : ModuleId -> String
homeText { package, name } =
    package ++ " " ++ String.join "." name


nameText : GlobalName -> String
nameText { home, name } =
    homeText home ++ " " ++ name


rangeText : Range -> String
rangeText (Range offset row column endOffset endRow endColumn) =
    [ offset, row, column, endOffset, endRow, endColumn ] |> List.map String.fromInt |> String.join " "


caseText : Case -> String
caseText { owner, index, name, arity } =
    [ nameText owner, String.fromInt index, name, String.fromInt arity ] |> String.join " "


globalName : TypeName -> GlobalName
globalName ( ( package, home ), name ) =
    { home = { package = package, name = home }, name = name }


variable : Writer VariableInfo
variable { id, constraint, recordOnly } rest =
    let
        limit =
            case constraint of
                Unconstrained ->
                    "any"

                Checked.Number ->
                    "number"

                Comparable ->
                    "comparable"

                Appendable ->
                    "appendable"

                CompAppend ->
                    "compappend"
    in
    rest |> plain ([ String.fromInt id, limit, truth recordOnly ] |> String.join " ")



-- TYPES


type alias Numbers =
    { known : Dict String Int, lines : List String }


{-| Each type's own line comes before the first one that needs it.
-}
numbered : List Line -> List String
numbered found =
    let
        one item numbers =
            case item of
                Plain text ->
                    { numbers | lines = text :: numbers.lines }

                Typed kind ->
                    let
                        ( number, next ) =
                            numberOf kind numbers
                    in
                    { next | lines = String.fromInt number :: next.lines }
    in
    found |> List.foldl one { known = Dict.empty, lines = [] } |> .lines |> List.reverse


numberOf : Type -> Numbers -> ( Int, Numbers )
numberOf kind numbers =
    let
        made text next =
            case Dict.get text next.known of
                Just number ->
                    ( number, next )

                Nothing ->
                    let
                        number =
                            Dict.size next.known
                    in
                    ( number, { known = Dict.insert text number next.known, lines = ("@" ++ text) :: next.lines } )

        withParts start items =
            let
                ( parts, next ) =
                    Checked.each numberOf items numbers
            in
            next |> made (String.join " " (start :: List.map String.fromInt parts))
    in
    case kind of
        Variable id ->
            numbers |> made ("v " ++ String.fromInt id)

        Checked.Unit ->
            numbers |> made "u"

        Named name arguments ->
            withParts ("n " ++ nameText name) arguments

        Function argument result ->
            withParts "f" [ argument, result ]

        Checked.Tuple items ->
            withParts "t" items

        Checked.Record fields tail ->
            withParts
                ([ "r"
                 , tail |> Maybe.map String.fromInt |> Maybe.withDefault "-"
                 , Dict.keys fields |> String.join ","
                 ]
                    |> String.join " "
                )
                (Dict.values fields)

        Poison _ ->
            numbers |> made "p"



-- DECLARATIONS


external : Writer ( String, Checked.Scheme )
external ( view, { variables, body } ) rest =
    rest |> typed body |> several variable variables |> line view


{-| What is known of names where an expression stands: every definition's type, and those of the variables around it.
-}
type alias Env =
    { heads : Dict TypeName Checked.Scheme, locals : Dict Int Checked.Scheme }


headsOf : Module -> List ( TypeName, Checked.Scheme )
headsOf item =
    item.definitions
        |> List.concatMap Tuple.second
        |> List.map
            (\{ name, quantified, body } ->
                ( Checked.typeName name, { variables = quantified, body = typeOf body } )
            )


definitions : Env -> Writer ( Bool, List Core.Definition )
definitions env ( isRecursive, members ) rest =
    let
        one member more =
            more |> expression env (Just (typeOf member.body)) member.body |> plain (nameText member.name)
    in
    rest |> several one members |> plain (truth isRecursive)


{-| One that has no head, because no expression can name it.
-}
definition : Env -> Writer Core.Definition
definition env { name, quantified, body } rest =
    rest |> expression env Nothing body |> several variable quantified |> plain (nameText name)


typeDefinition : Writer Core.TypeDefinition
typeDefinition { name, parameters, cases } rest =
    let
        oneCase ( found, arguments ) more =
            more |> several typed arguments |> plain (caseText found)
    in
    rest |> several oneCase cases |> several variable parameters |> plain (nameText name)


invariant : Env -> Writer Core.Invariant
invariant env item rest =
    rest |> line item.text |> typed item.target |> definition env item.definition


condition : Env -> Writer Core.Condition
condition env item rest =
    let
        kind =
            case item.kind of
                Requires ->
                    "requires"

                Ensures ->
                    "ensures"
    in
    rest
        |> plain (rangeText item.range)
        |> line item.text
        |> expression env Nothing item.predicate
        |> plain (kind ++ " " ++ String.fromInt item.number)
        |> plain (nameText item.function)


annotation : Writer ( Checked.TypeName, Located TypeSyntax )
annotation ( name, written ) rest =
    rest |> syntax written |> plain (nameText (globalName name))



-- A TYPE AS IT WAS WRITTEN


located : Writer item -> Writer (Located item)
located write (At range item) rest =
    rest |> write item |> plain (rangeText range)


syntax : Writer (Located TypeSyntax)
syntax =
    located
        (\written rest ->
            case written of
                TypeVariable name ->
                    rest |> located line name |> plain "variable"

                TypeName name ->
                    rest |> located (String.join "." >> line) name |> plain "name"

                TypeApplication head arguments ->
                    rest |> several syntax arguments |> syntax head |> plain "application"

                FunctionType argument result ->
                    rest |> syntax result |> syntax argument |> plain "function"

                UnitType ->
                    rest |> plain "unit"

                TupleType items ->
                    rest |> several syntax items |> plain "tuple"

                RecordType base fields ->
                    rest |> several (located field) fields |> optional (located line) base |> plain "record"
        )


field : Writer TypeField
field (TypeField name kind) rest =
    rest |> syntax kind |> located line name



-- EXPRESSIONS


typeOf : Expr -> Type
typeOf (Expr kind _ _) =
    kind


{-| How its type is said, then the site with a word for the form, then what the form is made of. `expected` is the type
that whatever is around it gives it.
-}
expression : Env -> Maybe Type -> Writer Expr
expression env expected (Expr kind site form) rest =
    let
        said =
            if expected == Just kind then
                FromOutside

            else if fromParts env form == Just kind then
                FromParts

            else
                Written

        after =
            formLines env (toInside said kind) form rest

        named =
            Plain (String.fromInt site ++ " " ++ wordOf form) :: after
    in
    case said of
        FromOutside ->
            Plain "=" :: named

        FromParts ->
            Plain "." :: named

        Written ->
            Typed kind :: named


type Said
    = FromOutside
    | FromParts
    | Written


{-| Whoever reads a type from the parts does not know it yet while reading them.
-}
toInside : Said -> Type -> Maybe Type
toInside said kind =
    if said == FromParts then
        Nothing

    else
        Just kind


{-| The type that `CoreRead.fs` works out in the same way.
-}
fromParts : Env -> Form -> Maybe Type
fromParts env form =
    case form of
        Local local types ->
            Dict.get local env.locals |> Maybe.andThen (instantiated types)

        Global name types ->
            Dict.get (Checked.typeName name) env.heads |> Maybe.andThen (instantiated types)

        Core.Tuple items ->
            Just (Checked.Tuple (List.map typeOf items))

        Core.Record fields ->
            Just (Checked.Record (fields |> List.map (Tuple.mapSecond typeOf) |> Dict.fromList) Nothing)

        Update target _ ->
            Just (typeOf target)

        Part target step ->
            partOf step (typeOf target)

        Apply head items ->
            resultOf (List.length items) (typeOf head)

        Negate item ->
            Just (typeOf item)

        If _ yes _ ->
            Just (typeOf yes)

        Let _ body ->
            Just (typeOf body)

        Match _ _ ((Branch _ body) :: _) ->
            Just (typeOf body)

        _ ->
            Nothing


instantiated : List Type -> Checked.Scheme -> Maybe Type
instantiated types { variables, body } =
    if List.isEmpty variables then
        Just body

    else if List.length variables == List.length types then
        let
            given =
                List.map2 (\{ id } kind -> ( id, kind )) variables types |> Dict.fromList
        in
        Just (Types.substitute (\id -> Dict.get id given |> Maybe.withDefault (Variable id)) body)

    else
        Nothing


partOf : Step -> Type -> Maybe Type
partOf step kind =
    case ( step, kind ) of
        ( Item index, Checked.Tuple items ) ->
            items |> List.drop index |> List.head

        ( Label name, Checked.Record fields _ ) ->
            Dict.get name fields

        ( Head, Named _ [ item ] ) ->
            Just item

        ( Tail, _ ) ->
            Just kind

        _ ->
            Nothing


resultOf : Int -> Type -> Maybe Type
resultOf count kind =
    case ( count, kind ) of
        ( 0, _ ) ->
            Just kind

        ( _, Function _ result ) ->
            resultOf (count - 1) result

        _ ->
            Nothing


{-| The type of each argument, or `Nothing` where the function's type does not say.
-}
argumentsOf : Type -> List a -> List (Maybe Type)
argumentsOf kind items =
    case ( items, kind ) of
        ( [], _ ) ->
            []

        ( _ :: others, Function argument result ) ->
            Just argument :: argumentsOf result others

        ( _ :: others, _ ) ->
            Nothing :: argumentsOf kind others


wordOf : Form -> String
wordOf form =
    case form of
        Constant _ ->
            "constant"

        Local _ _ ->
            "local"

        Global _ _ ->
            "global"

        External _ _ ->
            "external"

        Constructor _ _ ->
            "constructor"

        Core.Tuple _ ->
            "tuple"

        ListOf _ ->
            "list"

        Core.Record _ ->
            "record"

        Update _ _ ->
            "update"

        Part _ _ ->
            "part"

        Lambda _ _ ->
            "lambda"

        Apply _ _ ->
            "apply"

        Negate _ ->
            "negate"

        If _ _ _ ->
            "if"

        Let _ _ ->
            "let"

        Match _ _ _ ->
            "match"

        Impossible _ ->
            "impossible"


{-| `kind` is the type of the whole, if that is known before its parts are read.
-}
formLines : Env -> Maybe Type -> Form -> List Line -> List Line
formLines env kind form rest =
    let
        inner =
            expression env

        same =
            inner kind
    in
    case form of
        Constant value ->
            rest |> constant value

        Local local types ->
            rest |> several typed types |> plain (String.fromInt local)

        Global name types ->
            rest |> several typed types |> plain (nameText name)

        External view types ->
            rest |> several typed types |> line view

        Constructor found types ->
            rest |> several typed types |> plain (caseText found)

        Core.Tuple items ->
            rest |> several (inner Nothing) items

        ListOf items ->
            rest |> several (inner (kind |> Maybe.andThen (partOf Head))) items

        Core.Record fields ->
            rest |> several (labelled env kind) fields

        Update target fields ->
            rest |> several (labelled env (Just (typeOf target))) fields |> same target

        Part target step ->
            rest |> plain (stepText step) |> inner Nothing target

        Lambda parameters body ->
            let
                expected =
                    kind |> Maybe.andThen (resultOf (List.length parameters))
            in
            rest
                |> expression (List.foldl (\one -> knowing one.local [] one.kind) env parameters) expected body
                |> parametersOf (kind |> Maybe.map (\it -> argumentsOf it parameters)) parameters

        Apply head items ->
            rest
                |> each (\( expected, item ) -> inner expected item)
                    (List.map2 Tuple.pair (argumentsOf (typeOf head) items) items)
                |> plain (String.fromInt (List.length items))
                |> inner Nothing head

        Negate item ->
            rest |> same item

        If test yes no ->
            rest |> same no |> same yes |> inner Nothing test

        Let (Group isRecursive bindings) body ->
            let
                add (Binding local _ quantified found) =
                    knowing local quantified (typeOf found)

                inside =
                    List.foldl add env bindings

                bodyOf (Binding _ _ _ found) =
                    expression inside (Just (typeOf found)) found
            in
            rest
                |> expression inside kind body
                |> each bodyOf bindings
                |> several binding bindings
                |> plain (truth isRecursive)

        Match subject decisions branches ->
            rest
                |> several (branch env kind) branches
                |> tree (typeOf subject) decisions
                |> inner Nothing subject

        Impossible reason ->
            rest |> line reason


{-| The items without how many there are.
-}
each : Writer item -> Writer (List item)
each write items rest =
    List.foldr write rest items


knowing : Int -> List VariableInfo -> Type -> Env -> Env
knowing local quantified kind env =
    { env | locals = Dict.insert local { variables = quantified, body = kind } env.locals }


{-| `kind` is the type of the record that has it.
-}
labelled : Env -> Maybe Type -> Writer ( String, Expr )
labelled env kind ( name, item ) rest =
    rest |> expression env (kind |> Maybe.andThen (partOf (Label name))) item |> line name


parametersOf : Maybe (List (Maybe Type)) -> Writer (List Core.Parameter)
parametersOf expected parameters rest =
    let
        one ( known, { local, name, kind } ) more =
            more
                |> (if known == Just kind then
                        plain "="

                    else
                        typed kind
                   )
                |> plain (String.fromInt local ++ " " ++ name)
    in
    rest
        |> each one
            (List.map2 Tuple.pair (expected |> Maybe.withDefault (List.map (\_ -> Nothing) parameters)) parameters)
        |> plain (String.fromInt (List.length parameters))


{-| A binding's own expression comes after all of its group, which it may name.
-}
binding : Writer Binding
binding (Binding local name quantified body) rest =
    rest
        |> typed (typeOf body)
        |> several variable quantified
        |> plain (String.fromInt local ++ " " ++ name)


branch : Env -> Maybe Type -> Writer Branch
branch env kind (Branch parameters body) rest =
    rest
        |> expression (List.foldl (\one -> knowing one.local [] one.kind) env parameters) kind body
        |> parametersOf Nothing parameters


constant : Writer Constant
constant value rest =
    case value of
        Core.Number digits ->
            rest |> plain digits |> plain "number"

        Bool isTrue ->
            rest |> plain (truth isTrue) |> plain "bool"

        Char letter ->
            rest |> line letter |> plain "char"

        Text text ->
            rest |> line text |> plain "text"

        Core.Unit ->
            rest |> plain "unit"



-- DECISIONS


{-| `subject` is the type of what is looked at.
-}
tree : Type -> Writer Tree
tree subject decisions rest =
    case decisions of
        Leaf number places ->
            rest |> several (place subject) places |> plain (String.fromInt number) |> plain "leaf"

        Switch at cases default ->
            rest
                |> optional (tree subject) default
                |> several (tested subject) cases
                |> place subject at
                |> plain "switch"

        Stuck reason ->
            rest |> line reason |> plain "stuck"


tested : Type -> Writer ( Test, Tree )
tested subject ( test, next ) rest =
    let
        after =
            rest |> tree subject next
    in
    case test of
        CaseTest found ->
            after |> plain (caseText found) |> plain "case"

        NilTest ->
            after |> plain "nil"

        ConsTest ->
            after |> plain "cons"

        ConstantTest value ->
            after |> constant value |> plain "constant"


{-| The place that a part is in comes before the part.
-}
place : Type -> Writer Place
place subject at rest =
    case at of
        SubjectPlace ->
            rest |> plain "subject"

        PartPlace inner step kind ->
            let
                around =
                    case inner of
                        SubjectPlace ->
                            subject

                        PartPlace _ _ found ->
                            found
            in
            rest
                |> (if partOf step around == Just kind then
                        plain "="

                    else
                        typed kind
                   )
                |> plain (stepText step)
                |> place subject inner
                |> plain "part"


stepText : Step -> String
stepText step =
    case step of
        Item index ->
            "item " ++ String.fromInt index

        Head ->
            "head"

        Tail ->
            "tail"

        Argument found index ->
            "argument " ++ String.fromInt index ++ " " ++ caseText found

        Label name ->
            "label " ++ name
