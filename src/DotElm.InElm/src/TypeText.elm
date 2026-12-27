module TypeText exposing (mono, monoAll, primitive, short)

{-| Writes types as a reader would, with names that never depend on the order the solver made its variables.
-}

import Checked exposing (Constraint(..), GlobalName, Type(..), VariableInfo, each)
import Dict exposing (Dict)


{-| The names given so far, and how many of each sort.
-}
type alias Names =
    { given : Dict Int String, counts : Dict String Int }


type Place
    = Anywhere
    | BeforeArrow
    | Argument


mono : List VariableInfo -> Type -> String
mono variables kind =
    monoAll variables [ kind ] |> String.concat


{-| Several types in one message, in which one name means one variable.
-}
monoAll : List VariableInfo -> List Type -> List String
monoAll variables kinds =
    let
        known =
            variables |> List.map (\variable -> ( variable.id, variable )) |> Dict.fromList
    in
    { given = Dict.empty, counts = Dict.empty } |> each (write known Anywhere) kinds |> Tuple.first


{-| Whether a name is one of the language's own types.
-}
primitive : GlobalName -> Bool
primitive { home, name } =
    String.startsWith "elm/core@" home.package && List.member ( home.name, name ) primitives


{-| The type for someone who looks at it, without what is inside records more than three deep. A type does not say what
its records are called, so a record of records of records is written out in full each time. For the state of a program
that can be more text than there is memory.
-}
short : Type -> Type
short =
    shortened 3


shortened : Int -> Type -> Type
shortened depth kind =
    case kind of
        Named name arguments ->
            Named name (List.map (shortened depth) arguments)

        Function argument result ->
            Function (shortened depth argument) (shortened depth result)

        Tuple items ->
            Tuple (List.map (shortened depth) items)

        Record fields tail ->
            if depth > 0 then
                Record (Dict.map (\_ -> shortened (depth - 1)) fields) tail

            else
                leftOut

        _ ->
            kind


leftOut : Type
leftOut =
    Named { home = { package = "", name = [] }, name = "{ … }" } []


typeName : GlobalName -> String
typeName name =
    if primitive name || List.isEmpty name.home.name then
        name.name

    else
        String.join "." name.home.name ++ "." ++ name.name


primitives : List ( List String, String )
primitives =
    [ ( [ "Basics" ], "Int" )
    , ( [ "Basics" ], "Float" )
    , ( [ "Basics" ], "Bool" )
    , ( [ "Char" ], "Char" )
    , ( [ "String" ], "String" )
    , ( [ "List" ], "List" )
    ]


{-| The text for a number: the letters in turn, and then the same with 1, 2 and so on behind them.
-}
nameAt : String -> Int -> String
nameAt letters index =
    let
        count =
            String.length letters

        place =
            modBy count index
    in
    String.slice place (place + 1) letters ++ numbered (index // count)


numbered : Int -> String
numbered count =
    if count == 0 then
        ""

    else
        String.fromInt count


variableName : Dict Int VariableInfo -> Int -> Names -> ( String, Names )
variableName variables id names =
    case Dict.get id names.given of
        Just name ->
            ( name, names )

        Nothing ->
            let
                variable =
                    variables
                        |> Dict.get id
                        |> Maybe.withDefault { id = id, constraint = Unconstrained, recordOnly = False }

                ( sort, naming ) =
                    sortOf variable

                index =
                    names.counts |> Dict.get sort |> Maybe.withDefault 0

                name =
                    naming index
            in
            ( name
            , { given = Dict.insert id name names.given, counts = Dict.insert sort (index + 1) names.counts }
            )


sortOf : VariableInfo -> ( String, Int -> String )
sortOf variable =
    case variable.constraint of
        Number ->
            ( "number", \index -> "number" ++ numbered index )

        Comparable ->
            ( "comparable", \index -> "comparable" ++ numbered index )

        Appendable ->
            ( "appendable", \index -> "appendable" ++ numbered index )

        CompAppend ->
            ( "compappend", \index -> "compappend" ++ numbered index )

        Unconstrained ->
            if variable.recordOnly then
                ( "row", nameAt "rst" )

            else
                ( "ordinary", nameAt "abcdefghijklmnopquvwxyz" )


bracketed : Bool -> String -> String
bracketed isNeeded text =
    if isNeeded then
        "(" ++ text ++ ")"

    else
        text


{-| Names follow first use from left to right, so each part is written before the next one starts.
-}
write : Dict Int VariableInfo -> Place -> Type -> Names -> ( String, Names )
write variables place kind names =
    case kind of
        Variable id ->
            variableName variables id names

        Named name [] ->
            ( typeName name, names )

        Named name arguments ->
            names
                |> each (write variables Argument) arguments
                |> Tuple.mapFirst
                    (\written -> bracketed (place == Argument) (String.join " " (typeName name :: written)))

        Function argument result ->
            let
                ( before, next ) =
                    write variables BeforeArrow argument names

                ( after, last ) =
                    write variables Anywhere result next
            in
            ( bracketed (place /= Anywhere) (before ++ " -> " ++ after), last )

        Unit ->
            ( "()", names )

        Tuple items ->
            names
                |> each (write variables Anywhere) items
                |> Tuple.mapFirst (\written -> "(" ++ String.join ", " written ++ ")")

        Record fields tail ->
            writeRecord variables (Dict.toList fields) tail names

        Poison _ ->
            ( "?", names )


writeRecord : Dict Int VariableInfo -> List ( String, Type ) -> Maybe Int -> Names -> ( String, Names )
writeRecord variables fields tail names =
    let
        ( before, next ) =
            case tail of
                Just id ->
                    variableName variables id names

                Nothing ->
                    ( "", names )

        field ( name, kind ) now =
            write variables Anywhere kind now |> Tuple.mapFirst (\written -> name ++ " : " ++ written)
    in
    case ( fields, tail ) of
        ( [], Nothing ) ->
            ( "{}", names )

        ( [], Just _ ) ->
            ( before, next )

        _ ->
            next
                |> each field fields
                |> Tuple.mapFirst
                    (\written -> "{ " ++ restBefore tail before ++ String.join ", " written ++ " }")


restBefore : Maybe Int -> String -> String
restBefore tail name =
    if tail == Nothing then
        ""

    else
        name ++ " | "
