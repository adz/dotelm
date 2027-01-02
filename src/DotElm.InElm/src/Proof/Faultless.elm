module Proof.Faultless exposing (isLibrary, reasonAgainst)

{-| Whether a definition can never fault, as far as that shows without a solver: nothing that it can reach does anything
that can fault. A rule of a result says that too, and the solver can't look into a decoder that holds functions.

It is on the safe side. `number - 1` can fault, also behind a test that says that it won't.

-}

import Checked exposing (GlobalName, Type(..), TypeName, typeName)
import Core exposing (Definition, Expr(..), Form(..))
import Dict
import Proof.Model exposing (Context)
import Proof.Primitives as Primitives exposing (Operation(..))
import Proof.RulePlaces exposing (kindOf, pieces, splitAt)
import Set exposing (Set)
import Types


{-| `shown` has the definitions of which this is proved already. What they are given is still looked at.
-}
reasonAgainst : Context -> Set TypeName -> Definition -> Maybe String
reasonAgainst context shown { body } =
    let
        ( taken, _ ) =
            splitAt 255 (kindOf body)
    in
    case List.filterMap (runs context Set.empty) taken of
        name :: _ ->
            Just ("nothing is known of the " ++ name ++ " that it is given, which can fault")

        [] ->
            reached context shown [ body ]


reached : Context -> Set TypeName -> List Expr -> Maybe String
reached context seen left =
    case left of
        [] ->
            Nothing

        (Expr kind _ form) :: others ->
            case form of
                External view _ ->
                    if isTotal context view kind then
                        reached context seen others

                    else
                        Just ("it uses " ++ String.replace "Elm.Kernel." "" view ++ ", which can fault")

                Global name _ ->
                    let
                        key =
                            typeName name

                        isCore =
                            String.startsWith "elm/core@" name.home.package

                        -- Only a calculation with whole numbers can go outside of what fits.
                        isFloat used =
                            List.member ( name.home.name, name.name ) calculating
                                && (Types.split used |> Tuple.first |> List.all isFloatType)
                    in
                    if isCore && List.member ( name.home.name, name.name ) comparing then
                        if Types.split kind |> Tuple.first |> List.all (isComparable context Set.empty) then
                            reached context seen others

                        else
                            Just "it compares values that can hold functions, which can fault"

                    else if Set.member key seen || isCore && isFloat kind || isLibrary name then
                        reached context seen others

                    else
                        case Dict.get key context.definitions of
                            Just { body } ->
                                reached context (Set.insert key seen) (body :: others)

                            Nothing ->
                                Just ("there is no definition of " ++ name.name)

                _ ->
                    reached context seen (Core.children form ++ others)


isTotal : Context -> String -> Type -> Bool
isTotal context view kind =
    let
        ( taken, result ) =
            Types.split kind

        isOpaque given =
            case given of
                Named name _ ->
                    Set.member (typeName name) context.opaque

                _ ->
                    False
    in
    if Set.member view context.trusted then
        case Dict.get view Primitives.byView of
            Just operation ->
                List.member operation [ Not, And, Or, Xor, Cons, AnyResult ] || isComparison operation

            Nothing ->
                False

    else
        -- The review of the library says so of its functions that are opaque to a proof.
        Set.member view context.reviewed && List.any isOpaque (result :: taken)


isComparison : Operation -> Bool
isComparison operation =
    case operation of
        Compare _ _ ->
            True

        _ ->
            False


{-| The name of a type in here whose values run what they hold, such as a decoder.
-}
runs : Context -> Set TypeName -> Type -> Maybe String
runs context seen kind =
    let
        inside after =
            List.filterMap (runs context after) >> List.head
    in
    case kind of
        Named name given ->
            let
                key =
                    typeName name
            in
            if String.startsWith "elm/core@" name.home.package && List.member name.name [ "Dict", "Set", "Array" ] then
                -- They hold what they are given and run nothing.
                inside seen given

            else if Set.member key context.opaque then
                if List.isEmpty given then
                    Nothing

                else
                    Just name.name

            else if Set.member key seen then
                inside seen given

            else
                inside (Set.insert key seen) (given ++ held context key)

        _ ->
            inside seen (List.map Tuple.second (pieces kind))


{-| The functions of elm/core that use `==` on values of any type.
-}
comparing : List ( List String, String )
comparing =
    [ ( [ "Basics" ], "eq" ), ( [ "Basics" ], "neq" ), ( [ "List" ], "member" ) ]


isFloatType : Type -> Bool
isFloatType kind =
    case kind of
        Named { home, name } [] ->
            home.name == [ "Basics" ] && name == "Float"

        _ ->
            False


calculating : List ( List String, String )
calculating =
    [ "add", "sub", "mul", "negate", "abs" ] |> List.map (Tuple.pair [ "Basics" ])


{-| The functions of the libraries that never fault themselves, whatever they are given. When they are given a function
they call it, so that one is looked at too. They were read for this. Those that are left out calculate with a number
that they are given: `List.sum` can go outside of what fits.
-}
isLibrary : GlobalName -> Bool
isLibrary { home, name } =
    let
        except names =
            not (List.member name names)
    in
    if String.startsWith "elm/core@" home.package then
        case home.name of
            [ "List" ] ->
                except [ "sum", "product", "range", "rangeHelp" ]

            [ "String" ] ->
                except
                    ([ "slice", "left", "right", "dropLeft", "dropRight" ]
                        ++ [ "repeat", "repeatHelp", "pad", "padLeft", "padRight" ]
                    )

            [ part ] ->
                List.member part [ "Maybe", "Result", "Tuple", "Dict", "Set" ]

            _ ->
                False

    else if String.startsWith "elm/json@" home.package then
        home.name == [ "Json", "Decode" ] || home.name == [ "Json", "Encode" ] && except [ "encode" ]

    else
        False


{-| Whether values of this type can be compared: no function is in them.
-}
isComparable : Context -> Set TypeName -> Type -> Bool
isComparable context seen kind =
    case kind of
        Function _ _ ->
            False

        Variable _ ->
            -- Inside a type it is a parameter, and what that stands for is looked at where the type is named.
            not (Set.isEmpty seen)

        Poison _ ->
            False

        Named name given ->
            let
                key =
                    typeName name
            in
            not (Set.member key context.opaque)
                && List.all (isComparable context seen) given
                && (Set.member key seen
                        || List.all (isComparable context (Set.insert key seen)) (held context key)
                   )

        _ ->
            List.all (Tuple.second >> isComparable context seen) (pieces kind)


held : Context -> TypeName -> List Type
held context key =
    Dict.get key context.types |> Maybe.map (.cases >> List.concatMap Tuple.second) |> Maybe.withDefault []
