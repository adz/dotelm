module RuleNames exposing (around, belongsToRules, once, wordAt)

{-| The names that a definition gives for its rules, with `returns` and `let` above them.

Each rule becomes a `let` with the names that it uses, so that a `requires` can use those that don't need the result.

-}

import Changes
import Checked
import Dict
import Reports exposing (Reports)
import Set exposing (Set)
import Syntax exposing (..)


{-| What `returns` or one definition of a `let` gives names to, and which names it uses itself.
-}
type alias Part =
    { gives : Set String, uses : Set String, declaration : Located Declaration }


{-| The rules, each with the names around it that it uses. Names that no rule uses are around the last one, so that what
is wrong in them is found.
-}
around : List (Located Condition) -> List ( Range, ConditionKind, Located Expression )
around conditions =
    let
        parts =
            conditions |> List.concatMap partsOf

        rules =
            conditions |> List.filterMap ruleOf

        needed =
            rules |> List.map (\( _, _, body ) -> closed parts (mentions body))

        isIn names part =
            not (Set.isEmpty (Set.intersect names part.gives))

        left =
            parts |> List.filter (\part -> not (List.any (\names -> isIn names part) needed))

        withNames index names ( range, kind, (At at _) as body ) =
            case parts |> List.filter (\part -> isIn names part || (index == last && List.member part left)) of
                [] ->
                    ( range, kind, body )

                used ->
                    ( range, kind, At at (LetExpression (List.map .declaration used) body) )

        last =
            lastPlace rules
    in
    if List.isEmpty parts then
        rules

    else
        List.map2 Tuple.pair needed rules |> List.indexedMap (\index ( names, rule ) -> withNames index names rule)


{-| The last `ensures`, which can use the result, or else the last rule.
-}
lastPlace : List ( Range, ConditionKind, Located Expression ) -> Int
lastPlace rules =
    rules
        |> List.indexedMap (\index ( _, kind, _ ) -> ( kind == Ensures, index ))
        |> List.filter Tuple.first
        |> List.map Tuple.second
        |> List.maximum
        |> Maybe.withDefault (List.length rules - 1)


ruleOf : Located Condition -> Maybe ( Range, ConditionKind, Located Expression )
ruleOf (At range condition) =
    case condition of
        Condition kind body ->
            Just ( range, kind, body )

        _ ->
            Nothing


partsOf : Located Condition -> List Part
partsOf (At range condition) =
    case condition of
        Returns pattern ->
            [ { gives = patternNames pattern
              , uses = Set.singleton "result"
              , declaration = At range (ValueDeclaration (headOf pattern) (resultAt range))
              }
            ]

        Naming declarations ->
            declarations |> List.map partOf

        Condition _ _ ->
            []

        Needs _ ->
            []


{-| It stands at the word `returns`.
-}
resultAt : Range -> Located Expression
resultAt range =
    let
        word =
            wordAt "returns" range
    in
    At word (Reference (At word [ "result" ]))


{-| The place of the word that something begins with.
-}
wordAt : String -> Range -> Range
wordAt word (Range offset line column _ _ _) =
    Range offset line column (offset + String.length word) line (column + String.length word)


headOf : Located Pattern -> BindingHead
headOf ((At _ form) as pattern) =
    case form of
        VariablePattern name ->
            Named name []

        _ ->
            Destructuring pattern


partOf : Located Declaration -> Part
partOf ((At _ form) as declaration) =
    let
        uses =
            Changes.declarationChildren declaration
                |> List.foldl (mentions >> Set.union) Set.empty
    in
    case form of
        ValueDeclaration (Named (At _ name) _) _ ->
            { gives = Set.singleton name, uses = uses, declaration = declaration }

        ValueDeclaration (Destructuring pattern) _ ->
            { gives = patternNames pattern, uses = uses, declaration = declaration }

        TypeAnnotation (At _ name) _ ->
            { gives = Set.singleton name, uses = Set.empty, declaration = declaration }

        _ ->
            { gives = Set.empty, uses = uses, declaration = declaration }


{-| These names and those that they need in turn.
-}
closed : List Part -> Set String -> Set String
closed parts names =
    let
        step part found =
            if Set.isEmpty (Set.intersect found part.gives) then
                found

            else
                Set.union part.uses found

        more =
            parts |> List.foldl step names
    in
    if Set.size more == Set.size names then
        names

    else
        closed parts more


mentions : Located Expression -> Set String
mentions ((At _ form) as expression) =
    let
        own =
            case form of
                Reference (At _ (name :: _)) ->
                    Set.singleton name

                RecordUpdate (At _ name) _ ->
                    Set.singleton name

                _ ->
                    Set.empty
    in
    Changes.expressionChildren expression |> List.foldl (mentions >> Set.union) own


patternNames : Located Pattern -> Set String
patternNames (At _ pattern) =
    let
        ofAll =
            List.foldl (patternNames >> Set.union) Set.empty
    in
    case pattern of
        VariablePattern (At _ name) ->
            Set.singleton name

        ConstructorPattern _ arguments ->
            ofAll arguments

        TuplePattern items ->
            ofAll items

        ListPattern items ->
            ofAll items

        RecordPattern fields ->
            fields |> List.map (\(At _ name) -> name) |> Set.fromList

        ConsPattern first rest ->
            ofAll [ first, rest ]

        AliasPattern inner (At _ name) ->
            Set.insert name (patternNames inner)

        _ ->
            Set.empty


{-| Whether these rules have this name around them, which the body below them can't use.
-}
belongsToRules : List ( Range, ConditionKind, Located Expression ) -> String -> Bool
belongsToRules rules name =
    let
        isOne ( _, _, At _ body ) =
            case body of
                LetExpression declarations _ ->
                    declarations |> List.any (partOf >> .gives >> Set.member name)

                _ ->
                    False
    in
    List.any isOne rules


{-| A name around several rules was read once for each. This leaves one meaning of it, for an editor that looks for
where it is used. The number is how many mentions there were before the rules.
-}
once : Int -> Reports -> Reports
once before reports =
    let
        new =
            reports.mentions |> List.take (List.length reports.mentions - before) |> List.reverse

        placeOf { range } =
            case range of
                Range start _ _ stop _ _ ->
                    ( start, stop )

        first item found =
            case ( item.declares, item.meaning ) of
                ( True, Checked.Local id ) ->
                    case Dict.get (placeOf item) found.at of
                        Just known ->
                            { found | same = Dict.insert id known found.same }

                        Nothing ->
                            { found | at = Dict.insert (placeOf item) id found.at }

                _ ->
                    found

        { same } =
            new |> List.foldl first { at = Dict.empty, same = Dict.empty }

        keep item ( seen, kept ) =
            if Set.member (placeOf item) seen then
                ( seen, kept )

            else
                ( Set.insert (placeOf item) seen, { item | meaning = meaningOf item.meaning } :: kept )

        meaningOf meaning =
            case meaning of
                Checked.Local id ->
                    Checked.Local (Dict.get id same |> Maybe.withDefault id)

                _ ->
                    meaning
    in
    { reports
        | mentions =
            (new |> List.foldl keep ( Set.empty, [] ) |> Tuple.second) ++ List.drop (List.length new) reports.mentions
    }
