module Proof.CallbackInputs exposing (needed)

{-| What a function has to be given, so that what it gives keeps a rule.

In `Decode.map2 (\name line -> { name = name, line = line }) Decode.string lineFromJson` the rule of the line has to
come from `lineFromJson`. What is found here is only what to ask: it is asked of the other arguments of the call, and
the function is checked with no more than that known. So leaving something out makes a proof fail, and never makes one
false.

-}

import Checked exposing (Rule(..), Type(..), typeName)
import Core exposing (Branch(..), Definition, Expr(..), Form(..), Group(..), Parameter)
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
        , sameMark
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
        ( Expr _ _ (Constructor constructor _), given ) ->
            ofConstructor context constructor (List.length given) marks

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


{-| `given` is how many of its parts it has already.
-}
ofConstructor : Model.Context -> Core.Case -> Int -> List Mark -> List Mark
ofConstructor context constructor given marks =
    let
        rules =
            Dict.get (typeName constructor.owner) context.types
                |> Maybe.andThen (.partRules >> List.drop constructor.index >> List.head)
                |> Maybe.withDefault []

        ofPart mark rule =
            case rule of
                InItem index inner ->
                    if index < given then
                        []

                    else
                        marksAt (Received :: List.repeat (index - given) Returned) inner
                            |> List.map (\found -> { found | wanted = mark.wanted })

                _ ->
                    []

        whenComplete =
            List.repeat (constructor.arity - given) Returned

        needs mark =
            if mark.rule == Inside constructor.owner && mark.path == whenComplete then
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


{-| The names that go into a value as they are, with the rules that they have to keep there. What stands behind an `if`
is left out, because the test before it can be what shows the rule. A `case` only takes a value apart.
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

            ( Expr _ _ (Match subject tree branches), [] ) ->
                let
                    inBranch index (Branch parameters inner) =
                        List.map2 (ofPart (reachedBy context inner marks)) parameters (placesOf index tree)
                            |> List.concat

                    ofPart reached parameter place =
                        reached
                            |> List.filter (Tuple.first >> (==) parameter.local)
                            |> List.filterMap (Tuple.second >> ofWhole context place)
                in
                List.indexedMap inBranch branches |> List.concat |> reachedBy context subject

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


{-| Where the names of a branch come from in the value that is taken apart.
-}
placesOf : Int -> Core.Tree -> List Core.Place
placesOf wanted tree =
    case tree of
        Core.Leaf index places ->
            if index == wanted then
                places

            else
                []

        Core.Switch _ tests otherwise ->
            (List.map Tuple.second tests ++ (Maybe.map List.singleton otherwise |> Maybe.withDefault []))
                |> List.map (placesOf wanted)
                |> List.filter (not << List.isEmpty)
                |> List.head
                |> Maybe.withDefault []

        Core.Stuck _ ->
            []


{-| The rule that a value has to keep, so that this part of it keeps its own.
-}
ofWhole : Model.Context -> Core.Place -> Mark -> Maybe Mark
ofWhole context place mark =
    let
        within step =
            { mark | path = step :: mark.path }
    in
    case place of
        Core.SubjectPlace ->
            Just mark

        Core.PartPlace inner step _ ->
            (case step of
                Core.Item index ->
                    Just (within (Item index))

                Core.Label label ->
                    Just (within (Field label))

                Core.Head ->
                    Just (within (Argument 0))

                Core.Tail ->
                    Just mark

                Core.Argument constructor index ->
                    ofCase context constructor index mark
            )
                |> Maybe.andThen (ofWhole context inner)


ofCase : Model.Context -> Core.Case -> Int -> Mark -> Maybe Mark
ofCase context constructor index mark =
    let
        ofType { parameters, cases, partRules } =
            let
                field =
                    cases |> List.drop constructor.index |> List.head |> Maybe.map (Tuple.second >> List.drop index)

                rules =
                    partRules |> List.drop constructor.index |> List.head |> Maybe.withDefault []

                isAsked partRule =
                    case partRule of
                        InItem at inner ->
                            at == index && List.any (sameMark mark) (marksAt [] inner)

                        _ ->
                            False
            in
            case field of
                Just ((Variable id) :: _) ->
                    parameters
                        |> List.indexedMap Tuple.pair
                        |> List.filter (Tuple.second >> .id >> (==) id)
                        |> List.head
                        |> Maybe.map (\( at, _ ) -> { mark | path = Argument at :: mark.path })

                _ ->
                    if List.any isAsked rules then
                        Just { mark | path = [], rule = Inside constructor.owner, number = 1 }

                    else
                        Nothing
    in
    Dict.get (typeName constructor.owner) context.types |> Maybe.andThen ofType
