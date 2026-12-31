module Core exposing (..)

{-| A checked program with nothing of its syntax left: what it computes, in what order, with every type written down.
It says nothing about how the program is run.

A variable inside a module has a number and is bound once. A site is a place in the module's `sites`.

-}

import Checked exposing (GlobalName, ModuleId, Scheme, Signature, Type, TypeName, VariableInfo)
import Dict exposing (Dict)
import Set exposing (Set)
import Syntax exposing (ConditionKind, Located, Range, TypeSyntax)


type alias Case =
    { owner : GlobalName, index : Int, name : String, arity : Int }


{-| A whole number is in decimal, and any other as it was written. A negative one has a minus sign before it. Its type
says whether it is an `Int`, a `Float` or still a `number`.
-}
type Constant
    = Number String
    | Bool Bool
    | Char String
    | Text String
    | Unit


{-| One part of a value that is known to have it.
-}
type Step
    = Item Int
    | Head
    | Tail
    | Argument Case Int
    | Label String


{-| The subject of a match, or a part of it.
-}
type Place
    = SubjectPlace
    | PartPlace Place Step Type


type Test
    = CaseTest Case
    | NilTest
    | ConsTest
    | ConstantTest Constant


{-| Which branch a subject belongs to. A place is looked at only below the tests that prove it is there. A leaf has
its branch, and the places that are the branch's parameters. Several leaves can lead to one branch. Without a
default, the checker has shown that one of the tests succeeds. `Stuck` is a mistake of this compiler, and says
which.
-}
type Tree
    = Leaf Int (List Place)
    | Switch Place (List ( Test, Tree )) (Maybe Tree)
    | Stuck String


type alias Parameter =
    { local : Int, name : String, kind : Type }


{-| Its type, its site and what it is.
-}
type Expr
    = Expr Type Int Form


{-| Types are given for the definition's own variables, in their order. A record's fields are evaluated in the order
written here, and an update's record before its new values. An `Apply` may have fewer or more arguments than the
function takes. The subject of a `Match` is evaluated once. `Impossible` is a mistake of this compiler, and says
which: no finished module has one.
-}
type Form
    = Constant Constant
    | Local Int (List Type)
    | Global GlobalName (List Type)
    | External String (List Type)
    | Constructor Case (List Type)
    | Tuple (List Expr)
    | ListOf (List Expr)
    | Record (List ( String, Expr ))
    | Update Expr (List ( String, Expr ))
    | Part Expr Step
    | Lambda (List Parameter) Expr
    | Apply Expr (List Expr)
    | Negate Expr
    | If Expr Expr Expr
    | Let Group Expr
    | Match Expr Tree (List Branch)
    | Impossible String


type Branch
    = Branch (List Parameter) Expr


type Binding
    = Binding Int String (List VariableInfo) Expr


{-| Whether its members refer to one another. If so, all of them are lambdas.
-}
type Group
    = Group Bool (List Binding)


type alias Definition =
    { name : GlobalName, quantified : List VariableInfo, body : Expr }


type alias TypeDefinition =
    { name : GlobalName
    , parameters : List VariableInfo
    , parameterNames : List String
    , cases : List ( Case, List Type )
    , partRules : List (List Checked.Rule)
    }


{-| `number` counts the conditions of one kind that a function has, from 1. `isFromName` is for one that nobody wrote:
the signature names a record with invariants.
-}
type alias Condition =
    { function : GlobalName
    , kind : ConditionKind
    , number : Int
    , predicate : Expr
    , text : String
    , range : Range
    , isFromName : Bool
    }


type alias Invariant =
    { definition : Definition, target : Type, text : String }


{-| A type alias of a whole record, with the type variables of its parameters.
-}
type alias RecordAlias =
    { name : GlobalName, parameters : List VariableInfo, fields : Dict String Type }


{-| `definitions` has each group after those it needs, with whether its members refer to one another. `externals` is
what the module needs from outside Elm, and `aliases` are the records that it offers a name for. `hidden` has the custom
types whose constructors it keeps to itself.
-}
type alias Module =
    { home : ModuleId
    , annotations : Dict TypeName (Located TypeSyntax)
    , signatures : Dict TypeName Signature
    , ruleTexts : Dict TypeName String
    , conditions : List Condition
    , invariants : List Invariant
    , types : List TypeDefinition
    , aliases : List RecordAlias
    , hidden : List String
    , definitions : List ( Bool, List Definition )
    , exports : Set String
    , externals : Dict String Scheme
    , sites : List Range

    -- The definitions that a line `deriving` added, by name.
    , derived : Dict String Origin
    }


{-| The library that wrote a definition, and the type that it is for.
-}
type alias Origin =
    { library : String, typeName : String }



-- PARTS


{-| The expressions a form is directly made of, in the order they are worked out where there is one.
-}
children : Form -> List Expr
children form =
    case form of
        Tuple items ->
            items

        ListOf items ->
            items

        Record fields ->
            fields |> List.map Tuple.second

        Update target fields ->
            target :: List.map Tuple.second fields

        Part target _ ->
            [ target ]

        Lambda _ body ->
            [ body ]

        Apply head items ->
            head :: items

        Negate item ->
            [ item ]

        If condition yes no ->
            [ condition, yes, no ]

        Let (Group _ bindings) body ->
            (bindings |> List.map (\(Binding _ _ _ value) -> value)) ++ [ body ]

        Match subject _ branches ->
            subject :: List.map (\(Branch _ body) -> body) branches

        _ ->
            []


{-| The same form with other expressions, in the order that `children` lists them.
-}
withChildren : Form -> List Expr -> Form
withChildren form items =
    case ( form, items ) of
        ( Tuple _, _ ) ->
            Tuple items

        ( ListOf _, _ ) ->
            ListOf items

        ( Record fields, _ ) ->
            Record (List.map2 (\( name, _ ) item -> ( name, item )) fields items)

        ( Update _ fields, target :: rest ) ->
            Update target (List.map2 (\( name, _ ) item -> ( name, item )) fields rest)

        ( Part _ step, [ target ] ) ->
            Part target step

        ( Lambda parameters _, [ body ] ) ->
            Lambda parameters body

        ( Apply _ _, head :: rest ) ->
            Apply head rest

        ( Negate _, [ item ] ) ->
            Negate item

        ( If _ _ _, [ condition, yes, no ] ) ->
            If condition yes no

        ( Let (Group isRecursive bindings) _, _ ) ->
            case List.reverse items of
                body :: _ ->
                    Let
                        (Group isRecursive
                            (List.map2 (\(Binding local name quantified _) -> Binding local name quantified)
                                bindings
                                items
                            )
                        )
                        body

                [] ->
                    Impossible "a let has lost its body"

        ( Match _ tree branches, subject :: rest ) ->
            Match subject tree (List.map2 (\(Branch parameters _) -> Branch parameters) branches rest)

        ( _, [] ) ->
            form

        _ ->
            Impossible "an expression has other parts than it had"


mapChildren : (Expr -> Expr) -> Form -> Form
mapChildren change form =
    children form |> List.map change |> withChildren form


{-| A decision tree with other types.
-}
retyped : (Type -> Type) -> Tree -> Tree
retyped kinds tree =
    case tree of
        Leaf branch places ->
            Leaf branch (places |> List.map (retypedPlace kinds))

        Switch place cases otherwise ->
            Switch (retypedPlace kinds place)
                (cases |> List.map (Tuple.mapSecond (retyped kinds)))
                (otherwise |> Maybe.map (retyped kinds))

        Stuck _ ->
            tree


retypedPlace : (Type -> Type) -> Place -> Place
retypedPlace kinds place =
    case place of
        SubjectPlace ->
            place

        PartPlace inner step kind ->
            PartPlace (retypedPlace kinds inner) step (kinds kind)



-- MISTAKES OF THE COMPILER


{-| What the compiler could not make of a module that the checker found sound. There is nothing in a finished one.
-}
faults : Module -> List String
faults item =
    let
        bodies =
            (item.definitions |> List.concatMap Tuple.second |> List.map .body)
                ++ (item.conditions |> List.map .predicate)
                ++ (item.invariants |> List.map (.definition >> .body))
    in
    item.invariants
        |> List.map .target
        |> List.foldl inType []
        |> (\found -> bodies |> List.foldl inExpr found)
        |> List.reverse


inExpr : Expr -> List String -> List String
inExpr (Expr kind _ form) found =
    inForm form (inType kind found)


inForm : Form -> List String -> List String
inForm form found =
    case form of
        Constant _ ->
            found

        Local _ types ->
            types |> List.foldl inType found

        Global _ types ->
            types |> List.foldl inType found

        External _ types ->
            types |> List.foldl inType found

        Constructor _ types ->
            types |> List.foldl inType found

        Tuple items ->
            items |> List.foldl inExpr found

        ListOf items ->
            items |> List.foldl inExpr found

        Record fields ->
            fields |> List.foldl (Tuple.second >> inExpr) found

        Update target fields ->
            fields |> List.foldl (Tuple.second >> inExpr) (inExpr target found)

        Part target _ ->
            inExpr target found

        Lambda parameters body ->
            inParameters parameters found |> inExpr body

        Apply head items ->
            items |> List.foldl inExpr (inExpr head found)

        Negate item ->
            inExpr item found

        If condition yes no ->
            found |> inExpr condition |> inExpr yes |> inExpr no

        Let (Group _ bindings) body ->
            bindings |> List.foldl (\(Binding _ _ _ value) -> inExpr value) found |> inExpr body

        Match subject tree branches ->
            branches
                |> List.foldl (\(Branch parameters body) -> inParameters parameters >> inExpr body)
                    (inExpr subject found |> inTree tree)

        Impossible fault ->
            fault :: found


inParameters : List Parameter -> List String -> List String
inParameters parameters found =
    parameters |> List.foldl (.kind >> inType) found


inTree : Tree -> List String -> List String
inTree tree found =
    case tree of
        Leaf _ places ->
            places |> List.foldl inPlace found

        Switch place cases otherwise ->
            cases
                |> List.foldl (Tuple.second >> inTree) (inPlace place found)
                |> (\sofar -> otherwise |> Maybe.map (\last -> inTree last sofar) |> Maybe.withDefault sofar)

        Stuck fault ->
            fault :: found


inPlace : Place -> List String -> List String
inPlace place found =
    case place of
        SubjectPlace ->
            found

        PartPlace inner _ kind ->
            inPlace inner found |> inType kind


inType : Type -> List String -> List String
inType kind found =
    case kind of
        Checked.Named _ items ->
            items |> List.foldl inType found

        Checked.Function argument result ->
            inType argument found |> inType result

        Checked.Tuple items ->
            items |> List.foldl inType found

        Checked.Record fields _ ->
            fields |> Dict.foldl (\_ -> inType) found

        Checked.Poison problems ->
            List.reverse problems ++ found

        _ ->
            found
