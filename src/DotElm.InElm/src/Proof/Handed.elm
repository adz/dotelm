module Proof.Handed exposing (Known, Owed, Use, inDefinition, knownOf, needsOf)

{-| Functions that are handed to a library inside a value that a proof can't look into, as `orderFrom` is in

    Decode.map2 orderFrom Decode.int lineFromJson

`orderFrom` needs a `Line` that keeps its rule. Nobody calls it here, so there is no call to ask about. But the type of
`map2` says where each of its arguments comes from: a function that has to work for every type can't make a value of
one, so the `Line` is one that `lineFromJson` gave. What is owed is then that `lineFromJson` keeps the rule.

This finds those functions and what is owed for each. `Contracts` asks nothing more about them, and `Kept` asks for what
is owed. So both have to use what is found here, and it depends on the program alone.

-}

import Checked exposing (Signature, Type(..), TypeName, typeName)
import Core exposing (Definition, Expr(..), Form(..), Module)
import Dict exposing (Dict)
import Proof.Model exposing (Modules)
import Proof.RulePlaces as RulePlaces
    exposing
        ( Mark
        , Step
        , Taking
        , kindOf
        , marksAt
        , pullOf
        , splitAt
        , spread
        , spreadOf
        , takingOf
        , timesReceived
        )
import Set exposing (Set)
import Syntax exposing (ConditionKind(..))


{-| `signatures` are those of functions that need nothing but the rules of the types that they name.
-}
type alias Known =
    { definitions : Dict TypeName Definition
    , signatures : Dict TypeName Signature
    , hidden : Set TypeName
    , taking : Taking
    }


{-| The function that is handed on, and the site of its name there.
-}
type alias Use =
    ( TypeName, Int )


{-| The argument with this index, of the call whose function is named at `call`, has to keep the rule of `mark`. That is
enough when the functions in `through` really treat all types alike.
-}
type alias Owed =
    { use : Use, call : Int, argument : Int, mark : Mark, through : List TypeName }


type alias Need =
    { use : Use, mark : Mark, through : List TypeName }


{-| `open` is what whoever uses the value has to keep. `lost` are functions of which that can't be followed, and `seen`
are those that were met inside a hidden type.
-}
type alias Found =
    { open : List Need, owed : List Owed, lost : List Use, seen : List Use }


nothing : Found
nothing =
    { open = [], owed = [], lost = [], seen = [] }


both : Found -> Found -> Found
both first second =
    { open = first.open ++ second.open
    , owed = first.owed ++ second.owed
    , lost = first.lost ++ second.lost
    , seen = first.seen ++ second.seen
    }


knownOf : Modules -> Known
knownOf modules =
    let
        owners =
            Dict.values modules
    in
    { definitions =
        owners
            |> List.concatMap (.definitions >> List.concatMap Tuple.second)
            |> List.map (\definition -> ( typeName definition.name, definition ))
            |> Dict.fromList
    , signatures = owners |> List.map plainSignatures |> List.foldl Dict.union Dict.empty
    , hidden = owners |> List.concatMap hiddenTypes |> Set.fromList
    , taking = owners |> List.concatMap .types |> takingOf
    }


plainSignatures : Module -> Dict TypeName Signature
plainSignatures owner =
    let
        written =
            owner.conditions
                |> List.filter (\condition -> condition.kind == Requires && not condition.isFromName)
                |> List.map (.function >> typeName)
                |> Set.fromList
    in
    owner.signatures
        |> Dict.filter
            (\name signature -> not (Set.member name written) && List.any (not << List.isEmpty) signature.takes)


{-| Types whose module shows none of their constructors.
-}
hiddenTypes : Module -> List TypeName
hiddenTypes owner =
    owner.types
        |> List.filter
            (\{ cases } ->
                not (List.isEmpty cases)
                    && List.all (\( constructor, _ ) -> not (Set.member constructor.name owner.exports)) cases
            )
        |> List.map (.name >> typeName)


{-| What is owed for the functions that this definition hands on, for those where all of it can be followed.
-}
inDefinition : Known -> Definition -> List Owed
inDefinition known { body } =
    if Dict.isEmpty known.signatures then
        []

    else
        let
            found =
                inValue known body

            -- What is open here is for others to keep, and nothing tells them.
            lost =
                List.map .use found.open ++ found.lost |> Set.fromList

            seen =
                Set.fromList found.seen

            -- Two names at one site could not be told apart.
            sites =
                siteCounts body Dict.empty

            isAlone site =
                Dict.get site sites == Just 1

            isFollowed use =
                Set.member use seen && not (Set.member use lost) && isAlone (Tuple.second use)

            isAsked { call } =
                isAlone call

            unasked =
                found.owed |> List.filter (not << isAsked) |> List.map .use |> Set.fromList
        in
        found.owed |> List.filter (\{ use } -> isFollowed use && not (Set.member use unasked))


siteCounts : Expr -> Dict Int Int -> Dict Int Int
siteCounts (Expr _ site form) counts =
    case form of
        Global _ _ ->
            Dict.update site (Maybe.withDefault 0 >> (+) 1 >> Just) counts

        _ ->
            Core.children form |> List.foldl siteCounts counts


inValue : Known -> Expr -> Found
inValue known ((Expr _ _ form) as value) =
    case RulePlaces.flatten value [] of
        ( Expr _ site (Global name _), arguments ) ->
            let
                key =
                    typeName name
            in
            case ( Dict.get key known.signatures, Dict.get key known.definitions ) of
                ( Just signature, _ ) ->
                    handedOn ( key, site ) signature.takes arguments
                        |> both (List.map (inValue known >> closed) arguments |> List.foldl both nothing)

                ( Nothing, Just definition ) ->
                    if List.isEmpty definition.quantified then
                        arguments |> List.map (inValue known >> closed) |> List.foldl both nothing

                    else
                        inCall known site definition arguments

                _ ->
                    arguments |> List.map (inValue known >> closed) |> List.foldl both nothing

        _ ->
            Core.children form |> List.map (inValue known >> closed) |> List.foldl both nothing


{-| What is still open goes to a place where it isn't followed.
-}
closed : Found -> Found
closed found =
    { found | open = [], lost = List.map .use found.open ++ found.lost }


{-| A function that has not got all of its arguments. With all of them it is a call, which `Contracts` asks about.
-}
handedOn : Use -> List (List Checked.Rule) -> List Expr -> Found
handedOn (( _, site ) as use) takes arguments =
    let
        given =
            List.length arguments

        ( now, later ) =
            ( List.take given takes, List.drop given takes )

        need mark =
            { use = use, mark = mark, through = [] }

        owe index =
            List.concatMap (marksAt []) >> List.map (\mark -> Owed use site index mark [])

        ( here, inFunctions ) =
            List.indexedMap owe now |> List.concat |> List.partition (.mark >> timesReceived >> (==) 0)
    in
    if List.all List.isEmpty later then
        nothing

    else if List.isEmpty inFunctions then
        { nothing
            | open = RulePlaces.marksOf later |> List.filter (timesReceived >> isOdd) |> List.map need
            , owed = here
        }

    else
        { nothing | lost = [ use ] }


{-| A call of a function with type variables. Values of the type that a variable stands for only go from one place with
that variable to another.
-}
inCall : Known -> Int -> Definition -> List Expr -> Found
inCall known site definition arguments =
    let
        ( kinds, result ) =
            splitAt (List.length arguments) (kindOf definition.body)

        ofArgument kind argument =
            let
                found =
                    inValue known argument
            in
            List.map (follow kind) found.open |> List.foldl both { found | open = [] }

        follow kind need =
            case pullOf known.taking definition.quantified kind need.mark of
                Just assignment ->
                    placed { need | through = typeName definition.name :: need.through } assignment

                Nothing ->
                    { nothing | lost = [ need.use ] }

        placed need assignment =
            let
                given =
                    kinds |> List.indexedMap (inArgument need assignment) |> List.foldl both nothing

                after =
                    spreadOf known.taking result assignment |> List.filter (timesReceived >> isOdd)
            in
            if List.any (\mark -> timesReceived mark > 1) after then
                { nothing | lost = [ need.use ] }

            else
                { given | open = List.map (\mark -> { need | mark = mark }) after }

        inArgument { use, through } assignment index kind =
            let
                -- What a function is given twice removed is something that it hands on itself.
                producing =
                    spread kind assignment |> List.filter (timesReceived >> isOdd >> not)
            in
            if List.any (\mark -> timesReceived mark > 0) producing then
                { nothing | lost = [ use ] }

            else
                { nothing
                    | owed = producing |> List.map (\mark -> Owed use site index mark through)
                    , seen =
                        if List.any (.path >> isHidden known kind) producing then
                            [ use ]

                        else
                            []
                }
    in
    if List.length kinds == List.length arguments then
        List.map2 ofArgument kinds arguments |> List.foldl both nothing

    else
        arguments |> List.map (inValue known >> closed) |> List.foldl both nothing


isOdd : Int -> Bool
isOdd number =
    modBy 2 number == 1


{-| Whether this way into a value goes through a type that a proof can't look into.
-}
isHidden : Known -> Type -> List Step -> Bool
isHidden known kind path =
    case path of
        [] ->
            False

        first :: rest ->
            let
                here =
                    case kind of
                        Named name _ ->
                            Set.member (typeName name) known.hidden

                        _ ->
                            False

                inside =
                    RulePlaces.pieces kind
                        |> List.filter (Tuple.first >> (==) first)
                        |> List.head
                        |> Maybe.map (\( _, part ) -> isHidden known part rest)
                        |> Maybe.withDefault False
            in
            here || inside


{-| What a value needs from whoever uses it, because of the functions in it.
-}
needsOf : Known -> Expr -> List Mark
needsOf known value =
    inValue known value |> .open |> List.map .mark
