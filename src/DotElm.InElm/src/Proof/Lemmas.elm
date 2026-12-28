module Proof.Lemmas exposing
    ( alwaysHolds
    , apply
    , boolType
    , conjoinAll
    , conjunction
    , findIndex
    , formOf
    , intType
    , intersectionOf
    , isBoolType
    , isComparison
    , isIntType
    , isIntegerText
    , isListName
    , isPlain
    , isPositiveIntegerText
    , isPrimitiveName
    , isStringName
    , itemAt
    , kindOf
    , reachable
    , sameType
    , settle
    , siteOf
    , truth
    )

{-| Small shared pieces of worked-out expressions, facts about recursive predicates, and walks down one argument.
-}

import Checked exposing (GlobalName, Type(..), TypeName, typeName)
import Core
    exposing
        ( Binding(..)
        , Branch(..)
        , Constant(..)
        , Definition
        , Expr(..)
        , Form(..)
        , Group(..)
        , Parameter
        , Place(..)
        , Tree(..)
        )
import Dict exposing (Dict)
import Proof.Contracts as Contracts
import Proof.Model as Model
import Set exposing (Set)
import Types


intType : Type
intType =
    Named { home = { package = "elm/core@1.0.5", name = [ "Basics" ] }, name = "Int" } []


boolType : Type
boolType =
    Named { home = { package = "elm/core@1.0.5", name = [ "Basics" ] }, name = "Bool" } []


intKey : String
intKey =
    Model.typeKey intType


boolKey : String
boolKey =
    Model.typeKey boolType


kindOf : Expr -> Type
kindOf (Expr kind _ _) =
    kind


siteOf : Expr -> Int
siteOf (Expr _ site _) =
    site


formOf : Expr -> Form
formOf (Expr _ _ form) =
    form


isIntType : Type -> Bool
isIntType kind =
    Model.typeKey kind == intKey


isBoolType : Type -> Bool
isBoolType kind =
    Model.typeKey kind == boolKey


sameType : Type -> Type -> Bool
sameType left right =
    Model.typeKey left == Model.typeKey right


isPrimitiveName : List String -> String -> GlobalName -> Bool
isPrimitiveName moduleName typeText name =
    String.startsWith "elm/core@" name.home.package
        && name.home.name
        == moduleName
        && name.name
        == typeText


isListName : GlobalName -> Bool
isListName name =
    isPrimitiveName [ "List" ] "List" name


isStringName : GlobalName -> Bool
isStringName name =
    isPrimitiveName [ "String" ] "String" name


isIntegerText : String -> Bool
isIntegerText text =
    not (String.contains "." text) && not (String.contains "e" text) && not (String.contains "E" text)


isPositiveIntegerText : String -> Bool
isPositiveIntegerText text =
    let
        letters =
            String.toList text
    in
    not (List.isEmpty letters)
        && List.all Char.isDigit letters
        && List.any (\letter -> letter /= '0') letters


truth : Int -> Expr
truth site =
    Expr boolType site (Constant (Bool True))


falseAt : Int -> Expr
falseAt site =
    Expr boolType site (Constant (Bool False))


conjunction : Int -> Expr -> Expr -> Expr
conjunction site left right =
    Expr boolType site (If left right (falseAt site))


conjoinAll : Int -> List Expr -> Result String Expr
conjoinAll site conditions =
    case conditions of
        [] ->
            Err "an empty conjunction"

        [ one ] ->
            Ok one

        first :: rest ->
            conjoinAll site rest |> Result.map (conjunction site first)


apply : Int -> Expr -> List Expr -> Result String Expr
apply site head arguments =
    let
        ( kinds, result ) =
            Types.split (kindOf head)
    in
    if List.length arguments > List.length kinds then
        Err "a call has more arguments than its function takes"

    else
        Ok (Expr (Checked.arrows (List.drop (List.length arguments) kinds) result) site (Apply head arguments))


itemAt : List item -> Int -> Maybe item
itemAt items index =
    items |> List.drop index |> List.head


findIndex : (item -> Bool) -> List item -> Maybe Int
findIndex test items =
    items
        |> List.indexedMap Tuple.pair
        |> List.filterMap
            (\( index, item ) ->
                if test item then
                    Just index

                else
                    Nothing
            )
        |> List.head


isComparison : GlobalName -> Bool
isComparison name =
    name.home.name
        == [ "Basics" ]
        && List.member name.name [ "lt", "le", "gt", "ge", "eq", "neq", "not", "and", "or" ]


isPlain : Expr -> Bool
isPlain item =
    case formOf item of
        Local _ _ ->
            True

        Constant (Bool _) ->
            True

        Constant (Number text) ->
            isIntegerText text

        _ ->
            False


intersectionOf : List (Set Int) -> Set Int
intersectionOf sets =
    case sets of
        [] ->
            Set.empty

        first :: rest ->
            List.foldl Set.intersect first rest


reachable : Dict TypeName Definition -> TypeName -> Set TypeName
reachable definitions start =
    let
        collect pending seen =
            case pending of
                [] ->
                    seen

                name :: rest ->
                    if Set.member name seen then
                        collect rest seen

                    else
                        let
                            next =
                                case Dict.get name definitions of
                                    Just definition ->
                                        Contracts.references definition.body |> Set.toList

                                    Nothing ->
                                        []
                        in
                        collect (next ++ rest) (Set.insert name seen)
    in
    collect [ start ] Set.empty



-- ALWAYS TRUE


plainAlways : Expr -> Bool
plainAlways item =
    case formOf item of
        Local _ _ ->
            True

        Part target _ ->
            plainAlways target

        _ ->
            False


alwaysHolds : Dict TypeName Definition -> Set TypeName -> Expr -> Bool
alwaysHolds definitions visiting item =
    case formOf item of
        Constant (Bool True) ->
            True

        If condition whenTrue _ ->
            alwaysHolds definitions visiting condition && alwaysHolds definitions visiting whenTrue

        Match subject _ branches ->
            plainAlways subject
                && List.all (\(Branch _ body) -> alwaysHolds definitions visiting body) branches

        Lambda _ body ->
            alwaysHolds definitions visiting body

        Apply head arguments ->
            case formOf head of
                Global name _ ->
                    List.all plainAlways arguments && alwaysCalled definitions visiting name

                _ ->
                    False

        Global name _ ->
            alwaysCalled definitions visiting name

        _ ->
            False


alwaysCalled : Dict TypeName Definition -> Set TypeName -> GlobalName -> Bool
alwaysCalled definitions visiting name =
    let
        key =
            typeName name
    in
    if Set.member key visiting then
        False

    else
        case Dict.get key definitions of
            Just predicate ->
                alwaysHolds definitions (Set.insert key visiting) predicate.body

            Nothing ->
                False


settle : Dict TypeName Definition -> Expr -> Expr
settle definitions item =
    let
        kind =
            kindOf item

        form =
            formOf item
    in
    if isBoolType kind && alwaysHolds definitions Set.empty item then
        Expr kind (siteOf item) (Constant (Bool True))

    else
        Expr kind (siteOf item) (settleForm definitions form)


settleForm : Dict TypeName Definition -> Form -> Form
settleForm definitions form =
    case form of
        Constant _ ->
            form

        Local _ _ ->
            form

        Global _ _ ->
            form

        External _ _ ->
            form

        Constructor _ _ ->
            form

        Impossible _ ->
            form

        _ ->
            settleCompoundForm definitions form


settleCompoundForm : Dict TypeName Definition -> Form -> Form
settleCompoundForm definitions form =
    case form of
        Core.Tuple items ->
            Core.Tuple (List.map (settle definitions) items)

        ListOf items ->
            ListOf (List.map (settle definitions) items)

        Core.Record fields ->
            Core.Record (List.map (\( label, value ) -> ( label, settle definitions value )) fields)

        Update target fields ->
            Update (settle definitions target)
                (List.map (\( label, value ) -> ( label, settle definitions value )) fields)

        Part target step ->
            Part (settle definitions target) step

        Lambda parameters body ->
            Lambda parameters (settle definitions body)

        Apply head items ->
            Apply (settle definitions head) (List.map (settle definitions) items)

        Negate target ->
            Negate (settle definitions target)

        If condition whenTrue whenFalse ->
            If (settle definitions condition)
                (settle definitions whenTrue)
                (settle definitions whenFalse)

        Let group body ->
            settleLetForm definitions group body

        Match subject tree branches ->
            settleMatchForm definitions subject tree branches

        Constant _ ->
            form

        Local _ _ ->
            form

        Global _ _ ->
            form

        External _ _ ->
            form

        Constructor _ _ ->
            form

        Impossible _ ->
            form


settleLetForm : Dict TypeName Definition -> Group -> Expr -> Form
settleLetForm definitions group body =
    case group of
        Group isRecursive bindings ->
            Let
                (Group isRecursive
                    (List.map
                        (\(Binding local name quantified value) ->
                            Binding local name quantified (settle definitions value)
                        )
                        bindings
                    )
                )
                (settle definitions body)


settleMatchForm : Dict TypeName Definition -> Expr -> Tree -> List Branch -> Form
settleMatchForm definitions subject tree branches =
    Match (settle definitions subject)
        tree
        (List.map (\(Branch parameters body) -> Branch parameters (settle definitions body)) branches)
