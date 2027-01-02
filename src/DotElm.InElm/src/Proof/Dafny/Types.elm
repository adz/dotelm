module Proof.Dafny.Types exposing (Known, declaration, holdsFunction, knownOf, nameOf, reached, textOf, typesIn)

{-| Types as Dafny has them. A value of each is one of Dafny's own data, for which `==` means the same as in Elm.
-}

import Checked exposing (GlobalName, Type(..), TypeName, typeName)
import Core exposing (TypeDefinition)
import Dict exposing (Dict)
import Set exposing (Set)


{-| The types of the program that are written out and why the others are not, and the type variables that stand for an
`Int`: a function for every kind of number is only written out for that one.
-}
type alias Known =
    { types : Dict TypeName TypeDefinition, refused : Dict TypeName String, ints : Set Int }


{-| What can be written of these types. One that .NET or the compiler provides has no cases, or one that stands for
nothing: with that in Dafny, all its values would be equal. Those in `ruled` have rules for their values.
-}
knownOf : Set TypeName -> List TypeDefinition -> Known
knownOf ruled definitions =
    let
        provided { name } =
            (String.startsWith "elm/" name.home.package || String.startsWith "elm-explorations/" name.home.package)
                && not (isOrdinary name)

        unable definition =
            if provided definition || List.isEmpty definition.cases then
                Just (notYet definition.name)

            else if Set.member (typeName definition.name) ruled then
                Just (definition.name.name ++ " is not written out yet, because it has rules")

            else
                Nothing

        ( refused, types ) =
            definitions
                |> List.map (\definition -> ( typeName definition.name, definition ))
                |> List.partition (Tuple.second >> unable >> (/=) Nothing)
    in
    { types = Dict.fromList types
    , refused =
        refused
            |> List.filterMap (\( name, definition ) -> unable definition |> Maybe.map (Tuple.pair name))
            |> Dict.fromList
    , ints = Set.empty
    }
        |> declared
        |> withValues


{-| Without the types that have a part which can't be written.
-}
declared : Known -> Known
declared known =
    let
        reasonOf definition =
            case declaration known definition of
                Ok _ ->
                    Nothing

                Err reason ->
                    Just reason
    in
    without reasonOf declared known


{-| Without the types of which Dafny finds no value: each would need another one first.
-}
withValues : Known -> Known
withValues known =
    let
        hasValue found kind =
            case kind of
                Named name arguments ->
                    isBuiltIn name
                        || (Set.member (typeName name) found && List.all (hasValue found) arguments)

                Tuple items ->
                    List.all (hasValue found) items

                _ ->
                    True

        grown found =
            let
                next =
                    Dict.filter (\_ { cases } -> List.any (Tuple.second >> List.all (hasValue found)) cases) known.types
                        |> Dict.keys
                        |> Set.fromList
            in
            if next == found then
                found

            else
                grown next

        all =
            grown Set.empty

        reasonOf { name } =
            if Set.member (typeName name) all then
                Nothing

            else
                Just (name.name ++ " is not written out, because no first value of it is found")
    in
    without reasonOf declared known


{-| Goes on with the rest as long as there are reasons against one of them.
-}
without : (TypeDefinition -> Maybe String) -> (Known -> Known) -> Known -> Known
without reasonOf further known =
    let
        found =
            Dict.toList known.types
                |> List.filterMap (\( name, definition ) -> reasonOf definition |> Maybe.map (Tuple.pair name))
                |> Dict.fromList
    in
    if Dict.isEmpty found then
        known

    else
        further { known | types = Dict.diff known.types found, refused = Dict.union known.refused found }


notYet : GlobalName -> String
notYet { name } =
    case name of
        "String" ->
            "texts are not written out yet"

        "Char" ->
            "characters are not written out yet"

        _ ->
            name ++ " is not written out yet"


{-| These of elm/core are what they look like.
-}
isOrdinary : GlobalName -> Bool
isOrdinary { home, name } =
    String.startsWith "elm/core@" home.package
        && List.member ( home.name, name )
            [ ( [ "Maybe" ], "Maybe" ), ( [ "Result" ], "Result" ), ( [ "Basics" ], "Order" ) ]


{-| A name with its module, which no other has: a line under a name is written twice.
-}
nameOf : GlobalName -> String
nameOf { home, name } =
    String.join "_" (home.name ++ [ String.replace "_" "__" name ])


{-| Dafny has its own of these, or the prelude does.
-}
isBuiltIn : GlobalName -> Bool
isBuiltIn { home, name } =
    String.startsWith "elm/core@" home.package
        && List.member ( home.name, name ) [ ( [ "Basics" ], "Int" ), ( [ "Basics" ], "Bool" ), ( [ "List" ], "List" ) ]


{-| elm/core's containers can have the same items in two ways, and are equal then.
-}
hasOwnEquality : GlobalName -> Bool
hasOwnEquality { home, name } =
    String.startsWith "elm/core@" home.package
        && List.member ( home.name, name ) [ ( [ "Dict" ], "Dict" ), ( [ "Set" ], "Set" ), ( [ "Array" ], "Array" ) ]


textOf : Known -> Type -> Result String String
textOf known kind =
    case kind of
        Variable number ->
            if Set.member number known.ints then
                Ok "Int"

            else
                Ok ("a" ++ String.fromInt number)

        Function argument result ->
            Result.map2 (\from to -> "(" ++ from ++ " -> " ++ to ++ ")") (textOf known argument) (textOf known result)

        Unit ->
            Ok "()"

        Tuple items ->
            allOf known items |> Result.map (\texts -> "(" ++ String.join ", " texts ++ ")")

        Record _ _ ->
            Err "records are not written out yet"

        Poison _ ->
            Err "its type is not known"

        Named name arguments ->
            named known name arguments


named : Known -> GlobalName -> List Type -> Result String String
named known name arguments =
    let
        given =
            allOf known arguments
                |> Result.map
                    (\texts ->
                        if List.isEmpty texts then
                            ""

                        else
                            "<" ++ String.join ", " texts ++ ">"
                    )
    in
    if List.any holdsFunction arguments then
        Err "a function inside other data is not written out"

    else if isBuiltIn name then
        Result.map
            (\texts ->
                (if name.name == "Bool" then
                    "bool"

                 else
                    name.name
                )
                    ++ texts
            )
            given

    else if hasOwnEquality name then
        Err (name.name ++ " is not written out, because its == compares the items")

    else if Dict.member (typeName name) known.types then
        Result.map (\texts -> nameOf name ++ texts) given

    else
        Dict.get (typeName name) known.refused |> Maybe.withDefault (notYet name) |> Err


allOf : Known -> List Type -> Result String (List String)
allOf known kinds =
    List.foldr (\kind found -> Result.map2 (::) (textOf known kind) found) (Ok []) kinds


holdsFunction : Type -> Bool
holdsFunction kind =
    case kind of
        Function _ _ ->
            True

        Named _ arguments ->
            List.any holdsFunction arguments

        Tuple items ->
            List.any holdsFunction items

        _ ->
            False


{-| The types that a type mentions.
-}
typesIn : Type -> Set TypeName
typesIn kind =
    case kind of
        Named name arguments ->
            let
                own =
                    if isBuiltIn name then
                        Set.empty

                    else
                        Set.singleton (typeName name)
            in
            List.map typesIn arguments |> List.foldl Set.union own

        Function argument result ->
            Set.union (typesIn argument) (typesIn result)

        Tuple items ->
            List.map typesIn items |> List.foldl Set.union Set.empty

        _ ->
            Set.empty


{-| These types and all that they are made of, as far as the program declares them.
-}
reached : Dict TypeName TypeDefinition -> List TypeName -> Dict TypeName TypeDefinition
reached types names =
    let
        step name found =
            case ( Dict.member name found, Dict.get name types ) of
                ( False, Just definition ) ->
                    definition.cases
                        |> List.concatMap Tuple.second
                        |> List.concatMap (typesIn >> Set.toList)
                        |> List.foldl step (Dict.insert name definition found)

                _ ->
                    found
    in
    List.foldl step Dict.empty names


{-| A part of a case has the name of the case and its number, such as `Node_0`.
-}
declaration : Known -> TypeDefinition -> Result String String
declaration known { name, parameters, cases } =
    let
        part constructor index kind =
            if holdsFunction kind then
                Err "a function inside other data is not written out"

            else
                textOf known kind |> Result.map (\text -> constructor ++ "_" ++ String.fromInt index ++ ": " ++ text)

        written ( constructor, kinds ) =
            List.indexedMap (part constructor.name) kinds
                |> List.foldr (Result.map2 (::)) (Ok [])
                |> Result.map
                    (\parts ->
                        if List.isEmpty parts then
                            constructor.name

                        else
                            constructor.name ++ "(" ++ String.join ", " parts ++ ")"
                    )

        given =
            if List.isEmpty parameters then
                ""

            else
                "<" ++ String.join ", " (List.map (\{ id } -> "a" ++ String.fromInt id) parameters) ++ ">"
    in
    List.map written cases
        |> List.foldr (Result.map2 (::)) (Ok [])
        |> Result.map (\texts -> "datatype " ++ nameOf name ++ given ++ " = " ++ String.join " | " texts ++ "\n")
