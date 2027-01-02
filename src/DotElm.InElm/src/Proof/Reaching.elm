module Proof.Reaching exposing (Inputs, World, inputsOf, isSafe, offered, reached)

{-| What of the program a rule can get to, and whether that may be run.
-}

import Checked exposing (GlobalName, ModuleId, Type, TypeName, typeName)
import Core exposing (Definition, Expr(..), Form(..), Module, TypeDefinition)
import Dict exposing (Dict)
import Proof.Model exposing (Explaining, Modules, Reason(..))
import Set exposing (Set)
import Types


{-| What the prover may know beside the program. `make` writes a .NET program of these modules, in which these functions
can
be called.
-}
type alias World =
    { isCheck : ModuleId -> Bool

    -- Where the source of a module is.
    , pathOf : ModuleId -> String
    , trusted : Set String

    -- Functions of the libraries that only calculate. A proof may not know what they do, but running them shows it.
    , runnable : Set String
    , reviewed : Set String

    -- Types that are written in .NET, but not by us.
    , foreign : Set TypeName

    -- Dict and its like: written in Elm, tried with lists of items, and equal when their items are. They are among the
    -- foreign ones too.
    , listed : Set TypeName

    -- Those that .NET has a class for.
    , outside : Set TypeName

    -- To find what a rule reaches when it only has to be proved.
    , runsAll : Bool
    , make : List Module -> List GlobalName -> String
    , explaining : Maybe Explaining
    }


type alias Inputs =
    { modules : Modules
    , definitions : Dict TypeName Definition
    , types : Dict TypeName TypeDefinition
    , rules : Dict String (List Expr)
    , opaque : Set TypeName
    }


inputsOf : World -> Modules -> Dict String (List Expr) -> Inputs
inputsOf world modules rules =
    let
        owners =
            Dict.values modules
    in
    { modules = modules
    , definitions =
        owners
            |> List.concatMap (.definitions >> List.concatMap Tuple.second)
            |> List.map (\definition -> ( typeName definition.name, definition ))
            |> Dict.fromList
    , types =
        owners
            |> List.concatMap (\owner -> owner.types |> List.map (withoutPlaceholder world owner))
            |> List.map (\definition -> ( typeName definition.name, definition ))
            |> List.filter (\( name, _ ) -> not (Set.member name world.foreign))
            |> Dict.fromList
    , rules = rules
    , opaque = owners |> List.concatMap (hidden world) |> Set.fromList |> Set.union world.foreign
    }


{-| What modules offer. Such functions can make values of a type whose constructors its module hides.
-}
offered : Inputs -> Dict TypeName Definition
offered { modules, definitions } =
    let
        isOffered ( home, name ) _ =
            Dict.get home modules |> Maybe.map (.exports >> Set.member name) |> Maybe.withDefault False
    in
    Dict.filter isOffered definitions


{-| A type of a library whose values .NET makes is written in Elm with one constructor that nobody can use, such as
`type Value = Value` in elm/json. Taken as it is written it would have one value, and any two would be equal.
-}
withoutPlaceholder : World -> Module -> Core.TypeDefinition -> Core.TypeDefinition
withoutPlaceholder world owner definition =
    case definition.cases of
        [ ( constructor, [] ) ] ->
            let
                isHidden =
                    not (Set.member constructor.name owner.exports)
            in
            if isHidden && Set.member (typeName definition.name) world.outside then
                { definition | cases = [] }

            else
                definition

        _ ->
            definition


{-| Types whose constructors their module hides, so that only its functions make values of them. elm/core hides those of
the language's own types too.
-}
hidden : World -> Module -> List TypeName
hidden world owner =
    owner.types
        |> List.filter
            (\{ name, cases } ->
                List.all (\( constructor, _ ) -> not (Set.member constructor.name owner.exports)) cases
                    && not (isPrimitive name)
                    && (not (List.isEmpty cases)
                            || Set.member (typeName name) world.outside
                            || Set.member (typeName name) world.foreign
                       )
            )
        |> List.map (.name >> typeName)


isPrimitive : GlobalName -> Bool
isPrimitive { home, name } =
    String.startsWith "elm/core@" home.package
        && List.member ( home.name, name )
            [ ( [ "Basics" ], "Int" )
            , ( [ "Basics" ], "Float" )
            , ( [ "Basics" ], "Bool" )
            , ( [ "Basics" ], "Never" )
            , ( [ "Char" ], "Char" )
            , ( [ "String" ], "String" )
            ]


{-| `work` is how many expressions one run evaluates at least. One of a function that calls itself counts little.
-}
type alias Walk =
    { found : Set TypeName, active : Set TypeName, costs : Dict TypeName Int }


maximumNesting : Int
maximumNesting =
    128


maximumWork : Int
maximumWork =
    200000


{-| Why a rule can't be run: the function that says so, the site there, the .NET function that it calls if that is why,
and the reason.
-}
type alias Stop =
    { owner : GlobalName, site : Int, view : Maybe String, reason : Reason }


{-| Every function that a rule, or what makes its inputs, can get to.
-}
reached : World -> Inputs -> List TypeName -> Result Stop (Set TypeName)
reached world inputs roots =
    roots
        |> List.foldl
            (\root -> Result.andThen (inDefinition world inputs 0 root >> Result.map Tuple.second))
            (Ok { found = Set.empty, active = Set.empty, costs = Dict.empty })
        |> Result.map .found


inDefinition : World -> Inputs -> Int -> TypeName -> Walk -> Result Stop ( Int, Walk )
inDefinition world inputs depth name walk =
    case ( Set.member name walk.active, Dict.get name walk.costs, Dict.get name inputs.definitions ) of
        ( True, _, _ ) ->
            Ok ( 4, walk )

        ( _, Just cost, _ ) ->
            Ok ( cost, walk )

        ( _, _, Nothing ) ->
            Ok ( 1, walk )

        ( _, _, Just definition ) ->
            { walk | active = Set.insert name walk.active, found = Set.insert name walk.found }
                |> inExpression world inputs definition.name depth definition.body
                |> Result.map
                    (\( cost, after ) ->
                        ( cost
                        , { after
                            | active = Set.remove name after.active
                            , costs = Dict.insert name cost after.costs
                          }
                        )
                    )


inExpression :
    World
    -> Inputs
    -> GlobalName
    -> Int
    -> Expr
    -> Walk
    -> Result Stop ( Int, Walk )
inExpression world inputs owner depth (Expr kind site form) walk =
    if depth > maximumNesting then
        Err (Stop owner site Nothing (Unsupported "core nesting exceeds the checker's 128-level work bound"))

    else
        case form of
            Global name _ ->
                inDefinition world inputs (depth + 1) (typeName name) walk

            External view _ ->
                if mayRun world inputs view kind then
                    Ok ( 1, walk )

                else
                    Unsupported ("a check does not run the foreign function " ++ view)
                        |> Stop owner site (Just view)
                        |> Err

            _ ->
                Core.children form |> inAll world inputs owner depth ( 1, walk )


inAll :
    World
    -> Inputs
    -> GlobalName
    -> Int
    -> ( Int, Walk )
    -> List Expr
    -> Result Stop ( Int, Walk )
inAll world inputs owner depth ( cost, walk ) children =
    case children of
        [] ->
            Ok ( cost, walk )

        ((Expr _ site _) as child) :: rest ->
            case inExpression world inputs owner (depth + 1) child walk of
                Err problem ->
                    Err problem

                Ok ( more, after ) ->
                    if cost + more > maximumWork then
                        Unsupported "expanded computation exceeds the 200000-expression sampling bound"
                            |> Stop owner site Nothing
                            |> Err

                    else
                        inAll world inputs owner depth ( cost + more, after ) rest


mayRun : World -> Inputs -> String -> Type -> Bool
mayRun world inputs view kind =
    let
        isOpaque result =
            case result of
                Checked.Named name _ ->
                    Set.member (typeName name) inputs.opaque

                _ ->
                    False
    in
    world.runsAll
        || Set.member view world.trusted
        || Set.member view world.runnable
        || (Set.member view world.reviewed && isOpaque (Tuple.second (Types.split kind)))


{-| Whether these functions make no data that holds functions, and call none that they are given or that call
themselves. A
rule that gets to anything else might never end, so it runs where it can be stopped.
-}
isSafe : Inputs -> Set TypeName -> Bool
isSafe inputs names =
    names
        |> Set.toList
        |> List.filterMap (\name -> Dict.get name inputs.definitions)
        |> List.all (\definition -> isCalm inputs (typeName definition.name) definition.body)
        |> (&&) (not (isRecursive inputs names))


isCalm : Inputs -> TypeName -> Expr -> Bool
isCalm inputs current (Expr kind _ form) =
    let
        ( arguments, result ) =
            Types.split kind

        inside =
            Core.children form |> List.all (isCalm inputs current)
    in
    List.all (isData inputs Set.empty) (result :: arguments)
        && (case form of
                Global name _ ->
                    typeName name /= current

                Apply (Expr _ _ (Global _ _)) _ ->
                    inside

                Apply (Expr _ _ (External _ _)) _ ->
                    inside

                Apply (Expr _ _ (Constructor _ _)) _ ->
                    inside

                Apply (Expr _ _ (Lambda _ _)) _ ->
                    inside

                Apply _ _ ->
                    False

                Lambda parameters _ ->
                    inside && List.all (.kind >> isData inputs Set.empty) parameters

                Let (Core.Group isGroupRecursive _) _ ->
                    inside && not isGroupRecursive

                _ ->
                    inside
           )


isData : Inputs -> Set TypeName -> Type -> Bool
isData inputs active kind =
    case kind of
        Checked.Function _ _ ->
            False

        Checked.Tuple items ->
            List.all (isData inputs active) items

        Checked.Record fields Nothing ->
            Dict.values fields |> List.all (isData inputs active)

        Checked.Record _ (Just _) ->
            False

        Checked.Poison _ ->
            False

        Checked.Unit ->
            True

        Checked.Variable _ ->
            True

        Checked.Named name given ->
            case ( Set.member (typeName name) active, Dict.get (typeName name) inputs.types ) of
                ( True, _ ) ->
                    False

                ( _, Just definition ) ->
                    definition.cases
                        |> List.concatMap Tuple.second
                        |> List.map (Types.instantiate definition.parameters given)
                        |> List.all (isData inputs (Set.insert (typeName name) active))

                ( _, Nothing ) ->
                    True


{-| Whether one of them gets back to itself.
-}
isRecursive : Inputs -> Set TypeName -> Bool
isRecursive inputs names =
    let
        next name =
            Dict.get name inputs.definitions |> Maybe.map (.body >> used) |> Maybe.withDefault []

        visit name ( isFound, active, done ) =
            if isFound || Set.member name active then
                ( True, active, done )

            else if Set.member name done then
                ( False, active, done )

            else
                next name
                    |> List.foldl visit ( False, Set.insert name active, done )
                    |> (\( found, _, after ) -> ( found, active, Set.insert name after ))
    in
    Set.toList names
        |> List.foldl visit ( False, Set.empty, Set.empty )
        |> (\( found, _, _ ) -> found)


used : Expr -> List TypeName
used (Expr _ _ form) =
    case form of
        Global name _ ->
            [ typeName name ]

        _ ->
            Core.children form |> List.concatMap used
