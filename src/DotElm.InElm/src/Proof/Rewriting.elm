module Proof.Rewriting exposing (Replacement, Replacing, RewriteState, rewriteExpr)

{-| Replaces recursive calls on strictly smaller arguments by calls to a fresh smaller function.
-}

import Checked exposing (GlobalName, Type(..), typeName)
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
import Proof.Lemmas as Lemmas
import Proof.Plans exposing (mapResultList)



-- REWRITING RECURSIVE CALLS


type alias RewriteState =
    { fresh : Int, work : Int, replaced : Int, unresolved : Bool }


type alias Replacement =
    Bool
    -> Int
    -> Parameter
    -> Expr
    -> List Expr
    -> Int
    -> Result String ( Form, Int )


type alias Replacing =
    { target : GlobalName
    , parameters : List Parameter
    , parameter : Parameter
    , index : Int
    , numeric : Bool
    , replaceCall : Replacement
    }


descendant : Dict Int Int -> Expr -> Maybe Int
descendant env item =
    case Lemmas.formOf item of
        Local local _ ->
            Dict.get local env

        Part target _ ->
            descendant env target |> Maybe.map ((+) 1)

        _ ->
            Nothing


numericDescent : Dict Int Int -> Expr -> Bool
numericDescent env next =
    case Lemmas.formOf next of
        Apply head arguments ->
            case ( Lemmas.formOf head, arguments ) of
                ( Global name _, [ before, step ] ) ->
                    name.home.name
                        == [ "Basics" ]
                        && name.name
                        == "sub"
                        && descendant env before
                        == Just 0
                        && (case Lemmas.formOf step of
                                Constant (Number text) ->
                                    Lemmas.isIntegerText text && Lemmas.isPositiveIntegerText text

                                _ ->
                                    False
                           )

                _ ->
                    False

        _ ->
            False


rewriteList :
    Replacing
    -> Int
    -> Dict Int Int
    -> List Expr
    -> RewriteState
    -> Result String ( List Expr, RewriteState )
rewriteList replacing depth env items state =
    mapResultList (rewriteExpr replacing depth env) items state


rewriteFields :
    Replacing
    -> Int
    -> Dict Int Int
    -> List ( String, Expr )
    -> RewriteState
    -> Result String ( List ( String, Expr ), RewriteState )
rewriteFields replacing depth env fields state =
    mapResultList
        (\( label, value ) nextState ->
            rewriteExpr replacing depth env value nextState
                |> Result.map (\( newValue, after ) -> ( ( label, newValue ), after ))
        )
        fields
        state


rewriteItemsForm :
    (List Expr -> Form)
    -> Replacing
    -> Int
    -> Dict Int Int
    -> Expr
    -> RewriteState
    -> List Expr
    -> Result String ( Expr, RewriteState )
rewriteItemsForm makeForm replacing depth env item state items =
    rewriteList replacing (depth + 1) env items state
        |> Result.map
            (\( newItems, next ) ->
                ( Expr (Lemmas.kindOf item) (Lemmas.siteOf item) (makeForm newItems), next )
            )


rewriteChild :
    (Expr -> Form)
    -> Replacing
    -> Int
    -> Dict Int Int
    -> Expr
    -> RewriteState
    -> Expr
    -> Result String ( Expr, RewriteState )
rewriteChild makeForm replacing depth env item state child =
    rewriteExpr replacing (depth + 1) env child state
        |> Result.map
            (\( newChild, next ) ->
                ( Expr (Lemmas.kindOf item) (Lemmas.siteOf item) (makeForm newChild), next )
            )


rewriteIfForm :
    Replacing
    -> Int
    -> Dict Int Int
    -> Expr
    -> RewriteState
    -> Expr
    -> Expr
    -> Expr
    -> Result String ( Expr, RewriteState )
rewriteIfForm replacing depth env item state condition whenTrue whenFalse =
    rewriteList replacing (depth + 1) env [ condition, whenTrue, whenFalse ] state
        |> Result.andThen
            (\( newItems, next ) ->
                case newItems of
                    [ newCondition, newWhenTrue, newWhenFalse ] ->
                        Ok
                            ( Expr (Lemmas.kindOf item)
                                (Lemmas.siteOf item)
                                (If newCondition newWhenTrue newWhenFalse)
                            , next
                            )

                    _ ->
                        Err "a conditional lost its parts"
            )


rewriteTargetCall :
    Replacing
    -> Int
    -> Dict Int Int
    -> Expr
    -> RewriteState
    -> List Expr
    -> Result String ( Expr, RewriteState )
rewriteTargetCall replacing depth env item counted arguments =
    case Lemmas.itemAt arguments replacing.index of
        Nothing ->
            Err "a recursive call is missing the inducted argument"

        Just next ->
            let
                smaller =
                    if replacing.numeric then
                        numericDescent env next

                    else
                        case descendant env next of
                            Just level ->
                                level > 0

                            Nothing ->
                                False
            in
            if not smaller then
                Ok ( item, { counted | unresolved = True } )

            else
                let
                    marked =
                        { counted | replaced = counted.replaced + 1 }
                in
                rewriteList replacing (depth + 1) env arguments marked
                    |> Result.andThen
                        (\( newArguments, afterArguments ) ->
                            replacing.replaceCall
                                replacing.numeric
                                replacing.index
                                replacing.parameter
                                item
                                newArguments
                                afterArguments.fresh
                                |> Result.map
                                    (\( newForm, freshNext ) ->
                                        ( Expr (Lemmas.kindOf item) (Lemmas.siteOf item) newForm
                                        , { afterArguments | fresh = freshNext }
                                        )
                                    )
                        )


rewriteApply :
    Replacing
    -> Int
    -> Dict Int Int
    -> Expr
    -> RewriteState
    -> Expr
    -> List Expr
    -> Result String ( Expr, RewriteState )
rewriteApply replacing depth env item counted head arguments =
    case Lemmas.formOf head of
        Global name _ ->
            if name == replacing.target && List.length arguments == List.length replacing.parameters then
                rewriteTargetCall replacing depth env item counted arguments

            else
                rewriteExpr replacing (depth + 1) env head counted
                    |> Result.andThen
                        (\( newHead, afterHead ) ->
                            rewriteList replacing (depth + 1) env arguments afterHead
                                |> Result.map
                                    (\( newArguments, next ) ->
                                        ( Expr (Lemmas.kindOf item)
                                            (Lemmas.siteOf item)
                                            (Apply newHead newArguments)
                                        , next
                                        )
                                    )
                        )

        _ ->
            rewriteExpr replacing (depth + 1) env head counted
                |> Result.andThen
                    (\( newHead, afterHead ) ->
                        rewriteList replacing (depth + 1) env arguments afterHead
                            |> Result.map
                                (\( newArguments, next ) ->
                                    ( Expr (Lemmas.kindOf item)
                                        (Lemmas.siteOf item)
                                        (Apply newHead newArguments)
                                    , next
                                    )
                                )
                    )


rewriteBindings :
    Replacing
    -> Int
    -> Dict Int Int
    -> List Binding
    -> RewriteState
    -> Result String ( List Binding, Dict Int Int, RewriteState )
rewriteBindings replacing depth env bindings state =
    case bindings of
        [] ->
            Ok ( [], env, state )

        (Binding local name quantified bindingBody) :: rest ->
            rewriteExpr replacing depth env bindingBody state
                |> Result.andThen
                    (\( newBody, afterBody ) ->
                        let
                            scope =
                                case descendant env bindingBody of
                                    Just level ->
                                        if Lemmas.sameType (Lemmas.kindOf bindingBody) replacing.parameter.kind then
                                            Dict.insert local level env

                                        else
                                            env

                                    Nothing ->
                                        env
                        in
                        rewriteBindings replacing depth scope rest afterBody
                            |> Result.map
                                (\( others, finalScope, next ) ->
                                    ( Binding local name quantified newBody :: others, finalScope, next )
                                )
                    )


rewriteLet :
    Replacing
    -> Int
    -> Dict Int Int
    -> Expr
    -> RewriteState
    -> Group
    -> Expr
    -> Result String ( Expr, RewriteState )
rewriteLet replacing depth env item state group value =
    case group of
        Group recursive bindings ->
            rewriteBindings replacing (depth + 1) env bindings state
                |> Result.andThen
                    (\( newBindings, finalEnv, afterBindings ) ->
                        rewriteExpr replacing (depth + 1) finalEnv value afterBindings
                            |> Result.map
                                (\( newValue, next ) ->
                                    ( Expr (Lemmas.kindOf item)
                                        (Lemmas.siteOf item)
                                        (Let (Group recursive newBindings) newValue)
                                    , next
                                    )
                                )
                    )


updateBound : Int -> Maybe Int -> Dict Int (Maybe Int) -> Dict Int (Maybe Int)
updateBound local depthMaybe bound =
    case Dict.get local bound of
        Nothing ->
            Dict.insert local depthMaybe bound

        Just (Just before) ->
            case depthMaybe of
                Just depth ->
                    Dict.insert local (Just (min before depth)) bound

                Nothing ->
                    Dict.insert local Nothing bound

        Just Nothing ->
            Dict.insert local Nothing bound


boundAtPlace : Dict Int Int -> Expr -> Place -> Maybe Int
boundAtPlace env subject place =
    case place of
        Core.SubjectPlace ->
            descendant env subject

        Core.PartPlace parent _ _ ->
            boundAtPlace env subject parent |> Maybe.map ((+) 1)


boundFromTree :
    Dict Int Int
    -> Expr
    -> Type
    -> Tree
    -> List Branch
    -> Dict Int (Maybe Int)
boundFromTree env subject parameterKind tree branches =
    let
        leaves subtree bound =
            case subtree of
                Leaf index places ->
                    case Lemmas.itemAt branches index of
                        Nothing ->
                            bound

                        Just (Branch branchParameters _) ->
                            List.foldl
                                (\( parameter, place ) acc ->
                                    if Lemmas.sameType parameter.kind parameterKind then
                                        updateBound parameter.local (boundAtPlace env subject place) acc

                                    else
                                        acc
                                )
                                bound
                                (List.map2 Tuple.pair branchParameters places)

                Switch _ cases otherwise ->
                    let
                        afterCases =
                            List.foldl (\( _, child ) acc -> leaves child acc) bound cases
                    in
                    case otherwise of
                        Nothing ->
                            afterCases

                        Just child ->
                            leaves child afterCases

                Stuck _ ->
                    bound
    in
    leaves tree Dict.empty


rewriteBranches :
    Replacing
    -> Int
    -> Dict Int Int
    -> Dict Int (Maybe Int)
    -> List Branch
    -> RewriteState
    -> Result String ( List Branch, RewriteState )
rewriteBranches replacing depth env bound branches state =
    case branches of
        [] ->
            Ok ( [], state )

        (Branch branchParameters branchBody) :: rest ->
            let
                branchEnv =
                    List.foldl
                        (\parameter scope ->
                            case Dict.get parameter.local bound of
                                Just (Just level) ->
                                    Dict.insert parameter.local level scope

                                _ ->
                                    Dict.remove parameter.local scope
                        )
                        env
                        branchParameters
            in
            rewriteExpr replacing depth branchEnv branchBody state
                |> Result.andThen
                    (\( newBody, afterBody ) ->
                        rewriteBranches replacing depth env bound rest afterBody
                            |> Result.map
                                (\( others, next ) ->
                                    ( Branch branchParameters newBody :: others, next )
                                )
                    )


rewriteMatch :
    Replacing
    -> Int
    -> Dict Int Int
    -> Expr
    -> RewriteState
    -> Expr
    -> Tree
    -> List Branch
    -> Result String ( Expr, RewriteState )
rewriteMatch replacing depth env item state subject tree branches =
    let
        bound =
            boundFromTree env subject replacing.parameter.kind tree branches
    in
    rewriteBranches replacing (depth + 1) env bound branches state
        |> Result.andThen
            (\( newBranches, afterBranches ) ->
                rewriteExpr replacing (depth + 1) env subject afterBranches
                    |> Result.map
                        (\( newSubject, next ) ->
                            ( Expr (Lemmas.kindOf item)
                                (Lemmas.siteOf item)
                                (Match newSubject tree newBranches)
                            , next
                            )
                        )
            )


rewriteRecordForm :
    Replacing
    -> Int
    -> Dict Int Int
    -> Expr
    -> RewriteState
    -> List ( String, Expr )
    -> Result String ( Expr, RewriteState )
rewriteRecordForm replacing depth env item counted fields =
    rewriteFields replacing depth env fields counted
        |> Result.map
            (\( newFields, next ) ->
                ( Expr (Lemmas.kindOf item) (Lemmas.siteOf item) (Core.Record newFields), next )
            )


rewriteUpdateForm :
    Replacing
    -> Int
    -> Dict Int Int
    -> Expr
    -> RewriteState
    -> Expr
    -> List ( String, Expr )
    -> Result String ( Expr, RewriteState )
rewriteUpdateForm replacing depth env item counted target fields =
    rewriteExpr replacing (depth + 1) env target counted
        |> Result.andThen
            (\( newTarget, afterTarget ) ->
                rewriteFields replacing (depth + 1) env fields afterTarget
                    |> Result.map
                        (\( newFields, next ) ->
                            ( Expr (Lemmas.kindOf item)
                                (Lemmas.siteOf item)
                                (Update newTarget newFields)
                            , next
                            )
                        )
            )


rewriteExpr : Replacing -> Int -> Dict Int Int -> Expr -> RewriteState -> Result String ( Expr, RewriteState )
rewriteExpr replacing depth env item state =
    let
        counted =
            { state | work = state.work + 1 }
    in
    if depth > 128 || counted.work > 20000 then
        Err "the rewrite exceeds its bound"

    else
        rewriteForm replacing depth env item counted


rewriteForm : Replacing -> Int -> Dict Int Int -> Expr -> RewriteState -> Result String ( Expr, RewriteState )
rewriteForm replacing depth env item counted =
    case Lemmas.formOf item of
        Constant _ ->
            Ok ( item, counted )

        Local _ _ ->
            Ok ( item, counted )

        Global name _ ->
            Ok
                ( item
                , if name == replacing.target then
                    { counted | unresolved = True }

                  else
                    counted
                )

        External _ _ ->
            Ok ( item, counted )

        Constructor _ _ ->
            Ok ( item, counted )

        Impossible _ ->
            Ok ( item, counted )

        Apply head arguments ->
            rewriteApply replacing depth env item counted head arguments

        If condition whenTrue whenFalse ->
            rewriteIfForm replacing depth env item counted condition whenTrue whenFalse

        Lambda parameters body ->
            rewriteChild (Lambda parameters) replacing depth env item counted body

        Core.Tuple items ->
            rewriteItemsForm Core.Tuple replacing depth env item counted items

        ListOf items ->
            rewriteItemsForm ListOf replacing depth env item counted items

        Core.Record fields ->
            rewriteRecordForm replacing (depth + 1) env item counted fields

        Update target fields ->
            rewriteUpdateForm replacing depth env item counted target fields

        Part target step ->
            rewriteChild (\child -> Part child step) replacing depth env item counted target

        Negate target ->
            rewriteChild Negate replacing depth env item counted target

        Let group value ->
            rewriteLet replacing depth env item counted group value

        Match subject tree branches ->
            rewriteMatch replacing depth env item counted subject tree branches
