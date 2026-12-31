module Proof.CallbackInputs exposing (needed)

{-| What a function has to be given, so that what it gives keeps a rule.

In `Decode.map2 (\name line -> { name = name, line = line }) Decode.string lineFromJson` the rule of the line has to
come from `lineFromJson`. What is found here is only what to ask: it is asked of the other arguments of the call, and
the function is checked with no more than that known. So leaving something out makes a proof fail, and never makes one
false.

-}

import Checked exposing (Rule(..), Type(..), typeName)
import Core exposing (Binding(..), Definition, Expr(..), Form(..), Group(..), Parameter)
import Dict
import Proof.Handed as Handed
import Proof.Model as Model
import Proof.RulePlaces
    exposing
        ( Mark
        , Step(..)
        , below
        , constructorFields
        , flatten
        , kindOf
        , marksAt
        , pull
        , splitAt
        , spread
        , timesReceived
        )


{-| `marks` are the rules that the value has to keep. The answer has those of what the functions in it are given.
-}
needed : Model.Context -> Handed.Known -> Expr -> List Mark -> List Mark
needed context known value marks =
    let
        isWanted =
            List.any .wanted marks

        fromSignatures =
            if List.isEmpty marks then
                []

            else
                Handed.needsOf known value |> List.map (\mark -> { mark | wanted = isWanted })
    in
    fromSignatures ++ fromCode context value marks


fromCode : Model.Context -> Expr -> List Mark -> List Mark
fromCode context value marks =
    case flatten value [] of
        ( Expr _ _ (Constructor constructor _), [] ) ->
            ofConstructor context constructor marks

        ( Expr _ _ (Lambda parameters body), given ) ->
            ofParameters context (List.drop (List.length given) parameters) body marks

        ( Expr _ _ (Global name _), given ) ->
            case Dict.get (typeName name) context.definitions of
                Just definition ->
                    ofDefinition context definition given marks

                Nothing ->
                    []

        _ ->
            []


ofConstructor : Model.Context -> Core.Case -> List Mark -> List Mark
ofConstructor context constructor marks =
    let
        rules =
            Dict.get (typeName constructor.owner) context.types
                |> Maybe.andThen (.partRules >> List.drop constructor.index >> List.head)
                |> Maybe.withDefault []

        ofPart mark rule =
            case rule of
                InItem index inner ->
                    marksAt (Received :: List.repeat index Returned) inner
                        |> List.map (\found -> { found | wanted = mark.wanted })

                _ ->
                    []

        needs mark =
            if mark.rule == Inside constructor.owner && mark.path == List.repeat constructor.arity Returned then
                List.concatMap (ofPart mark) rules

            else
                []
    in
    List.concatMap needs marks


ofDefinition : Model.Context -> Definition -> List Expr -> List Mark -> List Mark
ofDefinition context definition given marks =
    case ( definition.quantified, definition.body ) of
        ( [], Expr _ _ (Lambda parameters body) ) ->
            ofParameters context (List.drop (List.length given) parameters) body marks

        ( [], _ ) ->
            []

        ( _, body ) ->
            let
                ( kinds, result ) =
                    splitAt (List.length given) (kindOf body)

                assignments =
                    List.filterMap (pull definition.quantified result) marks

                ofArgument kind argument =
                    fromCode context argument (List.concatMap (spread kind) assignments)
                        |> List.filterMap (pull definition.quantified kind)
            in
            -- What a function that works for every type gives, it was given.
            (assignments ++ List.concat (List.map2 ofArgument kinds given))
                |> List.concatMap (spread result)
                |> List.filter (timesReceived >> (==) 1)


ofParameters : Model.Context -> List Parameter -> Expr -> List Mark -> List Mark
ofParameters context parameters body marks =
    let
        result =
            parameters |> List.foldl (\_ -> below Returned) marks

        reached =
            reachedBy context body result

        ofParameter index parameter =
            reached
                |> List.filter (Tuple.first >> (==) parameter.local)
                |> List.map
                    (\( _, mark ) -> { mark | path = List.repeat index Returned ++ Received :: mark.path })
    in
    List.indexedMap ofParameter parameters |> List.concat


{-| The names that go into a value as they are, with the rules that they have to keep there. What stands in a branch is
left out, because the test before it can be what shows the rule.
-}
reachedBy : Model.Context -> Expr -> List Mark -> List ( Int, Mark )
reachedBy context value marks =
    let
        inParts step parts =
            parts |> List.concatMap (\( key, part ) -> reachedBy context part (below (step key) marks))
    in
    if List.isEmpty marks then
        []

    else
        case flatten value [] of
            ( Expr _ _ (Local local []), [] ) ->
                List.map (Tuple.pair local) marks

            ( Expr _ _ (Core.Record fields), [] ) ->
                inParts Field fields

            ( Expr _ _ (Core.Tuple items), [] ) ->
                inParts Item (List.indexedMap Tuple.pair items)

            ( Expr _ _ (ListOf items), [] ) ->
                items |> List.concatMap (\item -> reachedBy context item (below (Argument 0) marks))

            ( Expr _ _ (Let (Group False _) inner), [] ) ->
                reachedBy context inner marks

            ( Expr _ _ (Constructor constructor _), given ) ->
                Dict.get (typeName constructor.owner) context.types
                    |> Maybe.andThen (\kind -> constructorFields kind constructor.index marks)
                    |> Maybe.map (\parts -> List.map2 (reachedBy context) given parts |> List.concat)
                    |> Maybe.withDefault []

            ( Expr _ _ (Global name _), given ) ->
                case Dict.get (typeName name) context.definitions of
                    Just { quantified, body } ->
                        let
                            ( kinds, result ) =
                                splitAt (List.length given) (kindOf body)

                            assignments =
                                List.filterMap (pull quantified result) marks

                            ofArgument kind argument =
                                List.concatMap (spread kind) assignments |> reachedBy context argument
                        in
                        List.map2 ofArgument kinds given |> List.concat

                    Nothing ->
                        []

            _ ->
                []
