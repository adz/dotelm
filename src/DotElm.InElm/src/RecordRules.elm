module RecordRules exposing (conditions, isRule, keeps, meant, partsOf)

{-| What a signature promises by naming a type alias that has invariants: a condition for each part of an
argument or of the result that keeps one.
-}

import Checked exposing (GlobalName, Rule(..), Signature, Type, TypeInfo, TypeShape(..))
import Core exposing (Expr(..))
import Dict
import Syntax exposing (ConditionKind(..))
import Types exposing (split)


type alias Found =
    { kind : ConditionKind, predicate : Expr, text : String }


{-| `local` is the next free number for a name. `arity` is how many arguments the conditions written by hand take, as
all the conditions of a function take the same ones.
-}
type alias Start =
    { site : Int, local : Int, names : List (Maybe String), arity : Maybe Int }


type alias Conditions =
    { conditions : List Found, local : Int }


{-| Whether this function was made from an invariant. It has to work for values that break it.
-}
isRule : String -> Bool
isRule name =
    String.startsWith "$rule/" name


conditions : Start -> Signature -> Type -> Conditions
conditions start rules kind =
    let
        ( every, last ) =
            split kind

        arity =
            start.arity |> Maybe.withDefault (List.length every)

        given =
            every |> List.take arity |> List.indexedMap (parameter start)

        afterGiven =
            start.local + List.length every

        result =
            { local = afterGiven, name = "result", kind = last }

        requires =
            List.map2 Tuple.pair given rules.takes
                |> List.concatMap (\( one, kept ) -> kept |> List.map (asked start.site Requires given one))

        ensures =
            if arity == List.length every then
                rules.gives |> List.map (asked start.site Ensures (given ++ [ result ]) result)

            else
                []

        add one now =
            let
                ( made, next ) =
                    one now.local
            in
            { conditions = made ++ now.conditions, local = next }

        all =
            (requires ++ ensures) |> List.foldl add { conditions = [], local = afterGiven + 1 }
    in
    { all | conditions = List.reverse all.conditions }


parameter : Start -> Int -> Type -> Core.Parameter
parameter start index kind =
    { local = start.local + index
    , name =
        start.names
            |> List.drop index
            |> List.head
            |> Maybe.andThen identity
            |> Maybe.withDefault ("argument " ++ String.fromInt (index + 1))
    , kind = kind
    }


{-| One condition for each invariant of the name, the last one first.
-}
asked : Int -> ConditionKind -> List Core.Parameter -> Core.Parameter -> Rule -> Int -> ( List Found, Int )
asked site kind parameters subject rule next =
    let
        { name, count, place } =
            meant subject.name rule

        one number ( made, now ) =
            case keeps site number rule (Expr subject.kind site (Core.Local subject.local [])) now of
                Just ( body, after ) ->
                    ( { kind = kind
                      , predicate =
                            Expr
                                (parameters |> List.foldr (\each rest -> Checked.Function each.kind rest) bool)
                                site
                                (Core.Lambda parameters body)
                      , text = String.concat [ name number, " of ", place ]
                      }
                        :: made
                    , after
                    )

                Nothing ->
                    ( made, now )
    in
    List.range 1 count |> List.foldl one ( [], next )


{-| What a rule is called in a message, how many invariants it has and where the values lie.
-}
meant : String -> Rule -> { name : Int -> String, count : Int, place : String }
meant place rule =
    case rule of
        Holds { name } count ->
            { name = \number -> name ++ ".invariant" ++ String.fromInt number, count = count, place = place }

        Inside { name } ->
            { name = \_ -> "the invariants inside " ++ name, count = 1, place = place }

        Given _ ->
            { name = \_ -> "", count = 0, place = place }

        InField label inner ->
            if String.contains " " place then
                meant (label ++ " of " ++ place) inner

            else
                meant (place ++ "." ++ label) inner

        InItem index inner ->
            meant ("item " ++ String.fromInt (index + 1) ++ " of " ++ place) inner

        InArgument _ inner ->
            meant place inner

        InInput inner ->
            meant ("argument of " ++ place) inner

        InOutput inner ->
            meant ("result of " ++ place) inner


{-| Asks one invariant of every value that lies there. `Nothing` where a type doesn't let its values be looked at.
-}
keeps : Int -> Int -> Rule -> Expr -> Int -> Maybe ( Expr, Int )
keeps site number rule ((Expr kind _ _) as value) next =
    let
        partOf step part =
            Expr part site (Core.Part value step)
    in
    case ( rule, kind ) of
        ( Holds { home, name } _, _ ) ->
            let
                function =
                    { home = home, name = String.concat [ "$rule/", name, ".invariant", String.fromInt number ] }
            in
            Just ( call site function [] [ value ] bool, next )

        ( Inside name, Checked.Named _ [] ) ->
            Just ( call site (partsName name) [] [ value ] bool, next )

        ( InField label inner, Checked.Record fields _ ) ->
            fields
                |> Dict.get label
                |> Maybe.andThen (\part -> keeps site number inner (partOf (Core.Label label) part) next)

        ( InItem index inner, Checked.Tuple items ) ->
            items
                |> List.drop index
                |> List.head
                |> Maybe.andThen (\part -> keeps site number inner (partOf (Core.Item index) part) next)

        ( InArgument index inner, Checked.Named name items ) ->
            items
                |> List.drop index
                |> List.head
                |> Maybe.andThen (\part -> within site number { owner = name, index = index } part inner value next)

        _ ->
            Nothing


within : Int -> Int -> { owner : GlobalName, index : Int } -> Type -> Rule -> Expr -> Int -> Maybe ( Expr, Int )
within site number { owner, index } part inner value next =
    let
        item =
            { local = next, name = "item", kind = part }

        asItem =
            keeps site number inner (Expr part site (Core.Local next [])) (next + 1)

        every list =
            asItem
                |> Maybe.map
                    (Tuple.mapFirst
                        (\body ->
                            call site
                                (core "List" "all")
                                [ part ]
                                [ Expr (Checked.Function part bool) site (Core.Lambda [ item ] body), list ]
                                bool
                        )
                    )

        inCase cases chosen =
            asItem |> Maybe.map (Tuple.mapFirst (caseOf site owner value item cases chosen))

        listed function =
            every (call site function types [ value ] (Checked.Named (core "List" "List") [ part ]))

        types =
            case value of
                Expr (Checked.Named _ given) _ _ ->
                    given

                _ ->
                    []
    in
    if owner.home.package /= "elm/core@1.0.5" then
        Nothing

    else
        case ( owner.name, index ) of
            ( "List", _ ) ->
                every value

            ( "Array", _ ) ->
                listed (core "Array" "toList")

            ( "Dict", 0 ) ->
                listed (core "Dict" "keys")

            ( "Dict", _ ) ->
                listed (core "Dict" "values")

            ( "Maybe", _ ) ->
                inCase [ ( "Just", 1 ), ( "Nothing", 0 ) ] 0

            ( "Result", _ ) ->
                inCase [ ( "Ok", 1 ), ( "Err", 1 ) ] (1 - index)

            _ ->
                Nothing


{-| Asks the body of what one of the cases holds. The others are right as they are.
-}
caseOf : Int -> GlobalName -> Expr -> Core.Parameter -> List ( String, Int ) -> Int -> Expr -> Expr
caseOf site owner value item cases chosen body =
    let
        test index ( name, arity ) =
            let
                one =
                    { owner = owner, index = index, name = name, arity = arity }
            in
            ( Core.CaseTest one
            , Core.Leaf index
                (if index == chosen then
                    [ Core.PartPlace Core.SubjectPlace (Core.Argument one 0) item.kind ]

                 else
                    []
                )
            )

        branch index _ =
            if index == chosen then
                Core.Branch [ item ] body

            else
                Core.Branch [] (truth site True)
    in
    Expr bool
        site
        (Core.Match value
            (Core.Switch Core.SubjectPlace (cases |> List.indexedMap test) Nothing)
            (cases |> List.indexedMap branch)
        )



-- WHAT A CUSTOM TYPE HOLDS


partsName : GlobalName -> GlobalName
partsName { home, name } =
    { home = home, name = String.concat [ "$rule/", name, ".parts" ] }


{-| For each custom type of a module with ruled values inside, the function that asks for all of them. A type can have
itself inside, so those that refer to one another are one group.
-}
partsOf : Int -> List TypeInfo -> Int -> ( List ( Bool, List Core.Definition ), Int )
partsOf site types next =
    let
        ( made, last ) =
            Checked.each (partsFunction site)
                (types |> List.filter (\info -> List.isEmpty info.parameters && not (List.isEmpty info.parts)))
                next

        needs known info =
            info.parts
                |> List.concat
                |> List.filterMap insideOf
                |> List.any (\name -> List.any (\( other, _ ) -> other.name == name) known)

        inOrder waiting done =
            case waiting |> List.partition (Tuple.first >> needs waiting) of
                ( [], ready ) ->
                    done ++ single ready

                ( stuck, [] ) ->
                    done ++ [ ( True, List.map Tuple.second stuck ) ]

                ( stuck, ready ) ->
                    inOrder stuck (done ++ single ready)

        single ready =
            ready |> List.map (\( _, definition ) -> ( False, [ definition ] ))
    in
    ( if List.isEmpty made then
        []

      else
        inOrder made []
    , last
    )


insideOf : Rule -> Maybe GlobalName
insideOf rule =
    case rule of
        Inside name ->
            Just name

        InField _ inner ->
            insideOf inner

        InItem _ inner ->
            insideOf inner

        InArgument _ inner ->
            insideOf inner

        InInput inner ->
            insideOf inner

        InOutput inner ->
            insideOf inner

        Holds _ _ ->
            Nothing

        Given _ ->
            Nothing


partsFunction : Int -> TypeInfo -> Int -> ( ( TypeInfo, Core.Definition ), Int )
partsFunction site info next =
    let
        kind =
            Checked.Named info.name []

        value =
            { local = next, name = "value", kind = kind }

        cases =
            case info.shape of
                Union found ->
                    found

                _ ->
                    []

        caseIn constructor =
            { owner = info.name
            , index = constructor.index
            , name = constructor.name.name
            , arity = List.length constructor.arguments
            }

        test constructor =
            ( Core.CaseTest (caseIn constructor)
            , Core.Leaf constructor.index
                (constructor.arguments
                    |> List.indexedMap
                        (\index -> Core.PartPlace Core.SubjectPlace (Core.Argument (caseIn constructor) index))
                )
            )

        branch ( constructor, rules ) now =
            let
                items =
                    constructor.arguments
                        |> List.indexedMap (\index item -> { local = now + index, name = "part", kind = item })
            in
            rules
                |> List.foldl (partHolds site items) ( Nothing, now + List.length items )
                |> Tuple.mapFirst (Maybe.withDefault (truth site True) >> Core.Branch items)

        ( branches, last ) =
            Checked.each branch (List.map2 Tuple.pair cases info.parts) (next + 1)
    in
    ( ( info
      , { name = partsName info.name
        , quantified = []
        , body =
            Expr (Checked.Function kind bool)
                site
                (Core.Lambda [ value ]
                    (Expr bool
                        site
                        (Core.Match (Expr kind site (Core.Local value.local []))
                            (Core.Switch Core.SubjectPlace (List.map test cases) Nothing)
                            branches
                        )
                    )
                )
        }
      )
    , last
    )


partHolds : Int -> List Core.Parameter -> Rule -> ( Maybe Expr, Int ) -> ( Maybe Expr, Int )
partHolds site items rule found =
    case rule of
        InItem index inner ->
            case items |> List.drop index |> List.head of
                Just item ->
                    List.range 1 (meant "" inner).count
                        |> List.foldl
                            (\number ( before, now ) ->
                                case keeps site number inner (Expr item.kind site (Core.Local item.local [])) now of
                                    Just ( body, after ) ->
                                        ( Just (both site before body), after )

                                    Nothing ->
                                        ( before, now )
                            )
                            found

                Nothing ->
                    found

        _ ->
            found


both : Int -> Maybe Expr -> Expr -> Expr
both site before body =
    case before of
        Just first ->
            Expr bool site (Core.If first body (truth site False))

        Nothing ->
            body


truth : Int -> Bool -> Expr
truth site value =
    Expr bool site (Core.Constant (Core.Bool value))


call : Int -> GlobalName -> List Type -> List Expr -> Type -> Expr
call site function types arguments result =
    let
        kind =
            arguments |> List.foldr (\(Expr one _ _) rest -> Checked.Function one rest) result
    in
    Expr result site (Core.Apply (Expr kind site (Core.Global function types)) arguments)


bool : Type
bool =
    Checked.Named (core "Basics" "Bool") []


core : String -> String -> GlobalName
core home name =
    { home = { package = "elm/core@1.0.5", name = [ home ] }, name = name }
