module Proof.Handed exposing (Known, Owed, Use, inDefinition, isNamed, isProgram, keeps, knownOf, needsOf)

{-| Functions that are handed to a library inside a value that a proof can't look into, as `orderFrom` is in

    Decode.map2 orderFrom Decode.int lineFromJson

`orderFrom` needs a `Line` that keeps its rule. Nobody calls it here, so there is no call to ask about. But the type of
`map2` says where each of its arguments comes from: a function that has to work for every type can't make a value of
one, so the `Line` is one that `lineFromJson` gave. What is owed is then that `lineFromJson` keeps the rule.

This finds those functions and what is owed for each. `Contracts` asks nothing more about them, and `Kept` asks for what
is owed. So both have to use what is found here, and it depends on the program alone.

-}

import Checked exposing (Signature, Type(..), TypeName, typeName)
import Core exposing (Binding(..), Branch(..), Definition, Expr(..), Form(..), Group(..), Module, TypeDefinition)
import Dict exposing (Dict)
import Proof.Model exposing (Modules)
import Proof.RulePlaces as RulePlaces
    exposing
        ( Mark
        , Step(..)
        , Taking
        , kindOf
        , marksAt
        , piecesOf
        , pullOf
        , sameMark
        , splitAt
        , spread
        , spreadOf
        , takingOf
        , timesReceived
        )
import Set exposing (Set)
import Syntax exposing (ConditionKind(..))


{-| `signatures` are those of functions that need nothing but the rules of the types that they name, and `named` are
those of all definitions without a written `requires`. `unkept` are arguments that a function does more with than can be
followed.
-}
type alias Known =
    { definitions : Dict TypeName Definition
    , signatures : Dict TypeName Signature
    , named : Dict TypeName Signature
    , hidden : Set TypeName
    , taking : Taking
    , types : Dict TypeName TypeDefinition
    , unkept : Set ( TypeName, Int )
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


{-| What the names around a value need from whoever uses them.
-}
type alias Around =
    Dict Int (List Need)


{-| `open` is what whoever uses the value has to keep. `lost` are functions of which that can't be followed, and `seen`
are those that were met inside a hidden type, or whose rule a signature names for others to keep.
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


all : List Found -> Found
all =
    List.foldl both nothing


knownOf : Modules -> Known
knownOf modules =
    let
        owners =
            Dict.values modules

        first =
            { definitions =
                owners
                    |> List.concatMap (.definitions >> List.concatMap Tuple.second)
                    |> List.map (\definition -> ( typeName definition.name, definition ))
                    |> Dict.fromList
            , signatures = owners |> List.map plainSignatures |> List.foldl Dict.union Dict.empty
            , named = owners |> List.map namedSignatures |> List.foldl Dict.union Dict.empty
            , hidden = owners |> List.concatMap hiddenTypes |> Set.fromList
            , taking =
                owners
                    |> List.concatMap .types
                    |> takingOf
            , types =
                owners
                    |> List.concatMap .types
                    |> List.map (\definition -> ( typeName definition.name, definition ))
                    |> Dict.fromList
            , unkept = Set.empty
            }
    in
    withUnkept first


{-| What a function does with an argument can depend on what others do with theirs. So this goes on until it finds no
more.
-}
withUnkept : Known -> Known
withUnkept known =
    let
        unkeptIn name =
            Dict.get name known.definitions
                |> Maybe.map (inDefinition known >> .unkept >> List.map (Tuple.pair name))
                |> Maybe.withDefault []

        found =
            known.named
                |> Dict.filter (\_ signature -> List.any (not << List.isEmpty) signature.takes)
                |> Dict.keys
                |> List.concatMap unkeptIn
                |> Set.fromList
    in
    if Set.isEmpty (Set.diff found known.unkept) then
        known

    else
        withUnkept { known | unkept = Set.union found known.unkept }


{-| Whether a function sees to all that its argument with this index needs.
-}
keeps : Known -> TypeName -> Int -> Bool
keeps known name index =
    isNamed known name && not (Set.member ( name, index ) known.unkept)


{-| Whether the signature says all that there is to keep.
-}
isNamed : Known -> TypeName -> Bool
isNamed known name =
    Dict.member name known.named


namedSignatures : Module -> Dict TypeName Signature
namedSignatures owner =
    let
        written =
            owner.conditions
                |> List.filter (\condition -> condition.kind == Requires && not condition.isFromName)
                |> List.map (.function >> typeName)
                |> Set.fromList
    in
    owner.signatures |> Dict.filter (\name _ -> not (Set.member name written))


plainSignatures : Module -> Dict TypeName Signature
plainSignatures owner =
    namedSignatures owner |> Dict.filter (\_ signature -> List.any (not << List.isEmpty) signature.takes)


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


{-| `owed` is what is asked for the functions and values that a definition hands on, and `followed` are the functions
about which nothing more has to be asked. `lost` are values, such as a codec, of which nobody knows what is done with
them, and `unkept` the arguments of which that is so.
-}
type alias Handing =
    { owed : List Owed, followed : Set Use, lost : List Use, unkept : List Int }


inDefinition : Known -> Definition -> Handing
inDefinition known ({ name, body } as definition) =
    if Dict.isEmpty known.signatures && Dict.isEmpty known.named then
        { owed = [], followed = Set.empty, lost = [], unkept = [] }

    else
        let
            signature =
                Dict.get (typeName name) known.named |> Maybe.withDefault { takes = [], gives = [] }

            found =
                ofDefinition known signature definition

            lost =
                Set.fromList found.lost

            seen =
                Set.fromList found.seen

            -- Two names at one site could not be told apart.
            sites =
                siteCounts body Dict.empty

            isAlone site =
                Dict.get site sites == Just 1

            isFollowed use =
                not (Set.member use lost)
                    && (isValue use || (Set.member use seen && isAlone (Tuple.second use)))

            isAsked { call } =
                isAlone call

            unasked =
                found.owed |> List.filter (not << isAsked) |> List.map .use |> Set.fromList

            isKept use =
                isFollowed use && not (Set.member use unasked)

            covered =
                List.filter (\use -> not (List.any (.use >> (==) use) found.owed)) found.seen

            ( unkept, others ) =
                Set.union lost unasked |> Set.toList |> List.filter isValue |> List.partition isArgument
        in
        { owed = found.owed |> List.filter (.use >> isKept)
        , followed =
            (List.map .use found.owed ++ covered)
                |> List.filter (\use -> isKept use && not (isValue use))
                |> Set.fromList
        , lost = others
        , unkept = List.map argumentOf unkept
        }


{-| A value whose signature names the rule, such as `lineCodec : Codec Line`. The use of a function has the package of
the function, and this has none.
-}
valueUse : String -> Int -> Use
valueUse name site =
    ( ( ( "", [] ), name ), site )


isValue : Use -> Bool
isValue ( ( ( package, _ ), _ ), _ ) =
    package == ""


{-| Arguments have no site, and are counted down from -1.
-}
argumentUse : String -> Int -> Use
argumentUse name index =
    valueUse name (-1 - index)


argumentOf : Use -> Int
argumentOf ( _, site ) =
    -1 - site


isArgument : Use -> Bool
isArgument ( _, site ) =
    site < 0


{-| What is still open when the definition is done is for others to keep, and only its signature tells them.
-}
ofDefinition : Known -> Signature -> Definition -> Found
ofDefinition known { takes, gives } definition =
    let
        ( parameters, body ) =
            case definition.body of
                Expr _ _ (Lambda named inner) ->
                    ( named, inner )

                other ->
                    ( [], other )

        needOf index parameter mark =
            { use = argumentUse parameter.name index, mark = mark, through = [] }

        ofParameter index ( parameter, rules ) =
            ( parameter.local, neededOf known parameter.kind rules |> List.map (needOf index parameter) )

        around =
            List.map2 Tuple.pair parameters takes |> List.indexedMap ofParameter |> Dict.fromList

        later =
            List.drop (List.length parameters) takes

        told =
            RulePlaces.marksOf later
                ++ List.concatMap (marksAt (List.map (\_ -> Returned) later)) gives
                |> List.concatMap (waysOf known (kindOf body))
    in
    inValue known around body |> keptBy told (\need -> { nothing | lost = [ need.use ] })


{-| `told` are the rules that a signature names, and `otherwise` is for what is still open without them.
-}
keptBy : List Mark -> (Need -> Found) -> Found -> Found
keptBy told otherwise found =
    let
        ( kept, left ) =
            List.partition (\{ mark } -> List.any (sameMark mark) told) found.open
    in
    { found | open = [], seen = List.map .use kept ++ found.seen }
        :: List.map otherwise left
        |> all


{-| What a value of this type needs from others when a signature names these rules for it: values for the functions in
it.
-}
neededOf : Known -> Type -> List Checked.Rule -> List Mark
neededOf known kind rules =
    rules |> List.concatMap (marksAt []) |> List.concatMap (waysOf known kind) |> List.filter (timesReceived >> isOdd)


{-| A signature says `Codec Line`, which is about all that a codec has to do with a `Line`. Here what goes in is apart
from what comes out.
-}
waysOf : Known -> Type -> Mark -> List Mark
waysOf known kind mark =
    let
        onward step part rest =
            waysOf known part { mark | path = rest }
                |> List.map (\way -> { way | path = step :: way.path })

        isWay first ( step, _ ) =
            case ( first, step ) of
                ( Argument index, Taken at _ ) ->
                    index == at

                _ ->
                    first == step
    in
    case mark.path of
        [] ->
            [ mark ]

        first :: rest ->
            piecesOf known.taking kind
                |> List.filter (isWay first)
                |> List.concatMap (\( step, part ) -> onward step part rest)


inValue : Known -> Around -> Expr -> Found
inValue known around value =
    let
        each =
            List.map (inValue known around)

        closedIn =
            each >> List.map closed >> all

        under step part =
            inValue known around part |> lifted step
    in
    case RulePlaces.flatten value [] of
        ( Expr _ site (Global name _), arguments ) ->
            case Dict.get (typeName name) known.definitions of
                Just definition ->
                    inCall known site definition arguments (each arguments)

                Nothing ->
                    closedIn arguments

        ( Expr _ site (Local local _), arguments ) ->
            Dict.get local around
                |> Maybe.withDefault []
                |> List.map (calledWith site (List.length arguments) 0)
                |> all
                |> both (closedIn arguments)

        ( Expr _ _ form, [] ) ->
            case form of
                Core.Record fields ->
                    fields |> List.map (\( label, part ) -> under (Field label) part) |> all

                Core.Update target fields ->
                    let
                        found =
                            inValue known around target

                        isLeft { mark } =
                            not (List.any (\( label, _ ) -> List.head mark.path == Just (Field label)) fields)
                    in
                    { found | open = List.filter isLeft found.open }
                        :: List.map (\( label, part ) -> under (Field label) part) fields
                        |> all

                Core.Tuple items ->
                    items |> List.indexedMap (\index part -> under (Item index) part) |> all

                ListOf items ->
                    items |> List.map (under (Argument 0)) |> all

                If test yes no ->
                    closedIn [ test ] |> both (inValue known around yes) |> both (inValue known around no)

                Part target step ->
                    let
                        found =
                            inValue known around target
                    in
                    { found | open = List.concatMap (partOf known step) found.open }

                Let (Group False bindings) body ->
                    let
                        ( found, inside ) =
                            List.foldl (inBinding known) ( nothing, around ) bindings
                    in
                    both found (inValue known inside body)

                Match subject tree branches ->
                    let
                        ({ open } as found) =
                            inValue known around subject

                        inBranch index (Branch parameters body) =
                            let
                                named =
                                    List.map2 (\{ local } place -> ( local, List.concatMap (atPlace known place) open ))
                                        parameters
                                        (RulePlaces.placesOf index tree)
                            in
                            if List.length named == List.length parameters then
                                inValue known (Dict.union (Dict.fromList named) around) body

                            else
                                both (closed found) (inValue known around body)
                    in
                    { found | open = [] } :: List.indexedMap inBranch branches |> all

                _ ->
                    closedIn (Core.children form)

        ( head, arguments ) ->
            closedIn (head :: arguments)


{-| The names of a `let` need what they stand for needs.
-}
inBinding : Known -> Binding -> ( Found, Around ) -> ( Found, Around )
inBinding known (Binding local _ variables bound) ( before, around ) =
    let
        found =
            inValue known around bound
    in
    if List.isEmpty variables then
        ( both before { found | open = [] }, Dict.insert local found.open around )

    else
        ( both before (closed found), around )


lifted : Step -> Found -> Found
lifted step found =
    let
        within need =
            { need | mark = withStep step need.mark }
    in
    { found | open = List.map within found.open }


withStep : Step -> Mark -> Mark
withStep step mark =
    { mark | path = step :: mark.path }


{-| What a name needs of the arguments that it is called with here.
-}
calledWith : Int -> Int -> Int -> Need -> Found
calledWith site count index ({ use, through } as need) =
    let
        mark =
            need.mark

        onward path =
            { mark | path = path }
    in
    if index == count then
        { nothing | open = [ need ] }

    else
        case mark.path of
            Returned :: rest ->
                calledWith site count (index + 1) { need | mark = onward rest }

            Received :: rest ->
                if timesReceived (onward rest) == 0 then
                    { nothing | owed = [ Owed use site index (onward rest) through ] }

                else
                    { nothing | lost = [ use ] }

            _ ->
                { nothing | lost = [ use ] }


{-| What a part of a value needs, of all that the value needs.
-}
atPlace : Known -> Core.Place -> Need -> List Need
atPlace known place need =
    case place of
        Core.SubjectPlace ->
            [ need ]

        Core.PartPlace inner step _ ->
            atPlace known inner need |> List.concatMap (partOf known step)


partOf : Known -> Core.Step -> Need -> List Need
partOf known step need =
    let
        mark =
            need.mark

        without first =
            RulePlaces.below first [ mark ]

        inField ( assignment, field ) =
            spreadOf known.taking field assignment
    in
    (case step of
        Core.Item index ->
            without (Item index)

        Core.Label label ->
            without (Field label)

        Core.Head ->
            without (Argument 0)

        Core.Tail ->
            [ mark ]

        Core.Argument constructor index ->
            case Dict.get (typeName constructor.owner) known.types of
                Just kind ->
                    let
                        whole =
                            Named kind.name (List.map (.id >> Variable) kind.parameters)

                        field =
                            kind.cases
                                |> List.drop constructor.index
                                |> List.head
                                |> Maybe.andThen (Tuple.second >> List.drop index >> List.head)
                    in
                    Maybe.map2 Tuple.pair (pullOf known.taking kind.parameters whole mark) field
                        |> Maybe.map inField
                        |> Maybe.withDefault []

                Nothing ->
                    []
    )
        |> List.filter (timesReceived >> isOdd)
        |> List.map (\part -> { need | mark = part })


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


{-| The signature of a function says what it keeps for its arguments. What it doesn't say is followed when the function
has type variables: values of the type that a variable stands for only go from one place with that variable to another.
`founds` is what was found in the arguments.
-}
inCall : Known -> Int -> Definition -> List Expr -> List Found -> Found
inCall known site definition arguments founds =
    let
        key =
            typeName definition.name

        count =
            List.length arguments

        { takes, gives } =
            Dict.get key known.named |> Maybe.withDefault { takes = [], gives = [] }

        ( kinds, result ) =
            splitAt count (kindOf definition.body)

        own =
            if Dict.member key known.signatures then
                handedOn ( key, site ) takes arguments

            else
                nothing

        ofValue =
            let
                later =
                    List.drop count takes

                needs =
                    neededOf known (Tuple.second (splitAt (List.length takes) (kindOf definition.body))) gives

                use =
                    valueUse definition.name.name site

                need mark =
                    { use = use, mark = List.foldl (\_ -> withStep Returned) mark later, through = [] }
            in
            if List.isEmpty needs then
                nothing

            else if count > List.length takes then
                { nothing | lost = [ use ] }

            else
                { nothing | open = List.map need needs }

        told index kind =
            if Set.member ( key, index ) known.unkept then
                []

            else
                List.drop index takes |> List.head |> Maybe.withDefault [] |> neededOf known kind

        isFollowed =
            not (List.isEmpty definition.quantified) && List.length kinds == count

        ofArgument index ( kind, found ) =
            keptBy (told index kind)
                (if isFollowed then
                    follow known site definition kinds result kind

                 else
                    \need -> { nothing | lost = [ need.use ] }
                )
                found
    in
    -- What the functions of a program make together is asked elsewhere, with what each may count on.
    if List.length kinds == count && not (isProgram result) then
        own :: ofValue :: (List.map2 Tuple.pair kinds founds |> List.indexedMap ofArgument) |> all

    else
        own :: ofValue :: List.map closed founds |> all


isProgram : Type -> Bool
isProgram kind =
    case kind of
        Named { home, name } _ ->
            home.name == [ "Platform" ] && name == "Program"

        _ ->
            False


follow : Known -> Int -> Definition -> List Type -> Type -> Type -> Need -> Found
follow known site definition kinds result kind need =
    let
        through =
            typeName definition.name :: need.through

        placed assignment =
            let
                asked =
                    kinds |> List.indexedMap (inArgument assignment) |> all

                after =
                    spreadOf known.taking result assignment |> List.filter (timesReceived >> isOdd)
            in
            if List.any (\mark -> timesReceived mark > 1) after then
                { nothing | lost = [ need.use ] }

            else
                { asked | open = List.map (\mark -> { need | mark = mark, through = through }) after }

        inArgument assignment index part =
            let
                -- What a function is given twice removed is something that it hands on itself.
                producing =
                    spread part assignment |> List.filter (timesReceived >> isOdd >> not)
            in
            if List.any (\mark -> timesReceived mark > 0) producing then
                { nothing | lost = [ need.use ] }

            else
                { nothing
                    | owed = producing |> List.map (\mark -> Owed need.use site index mark through)
                    , seen =
                        if List.any (.path >> isHidden known part) producing then
                            [ need.use ]

                        else
                            []
                }
    in
    pullOf known.taking definition.quantified kind need.mark
        |> Maybe.map placed
        |> Maybe.withDefault { nothing | lost = [ need.use ] }


siteCounts : Expr -> Dict Int Int -> Dict Int Int
siteCounts (Expr _ site form) counts =
    case form of
        Global _ _ ->
            Dict.update site (Maybe.withDefault 0 >> (+) 1 >> Just) counts

        Local _ _ ->
            Dict.update site (Maybe.withDefault 0 >> (+) 1 >> Just) counts

        _ ->
            Core.children form |> List.foldl siteCounts counts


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
    inValue known Dict.empty value |> .open |> List.map .mark
