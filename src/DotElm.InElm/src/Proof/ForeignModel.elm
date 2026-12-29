module Proof.ForeignModel exposing (Request, example, names, prepare)

{-| A view of one satisfiable model, not an example that has run in compiled code.
-}

import Array
import Core
import Dict
import Proof.Model exposing (ForeignExample)
import Proof.Terms exposing (Term(..), Terms)
import Proof.Values exposing (ForeignCall, LiteralValue(..), State, Value(..))
import Set exposing (Set)


type alias Request =
    { inputs : List ( String, Part )
    , calls : List Call
    , terms : Terms
    , violation : Term
    , branches : List String
    }


type alias Call =
    { name : String, path : Term, arguments : List Part, result : Part }


type Part
    = Fixed String
    | WholePart Term
    | BitPart Term
    | Group String String String (List Part)
    | Field String Part
    | ListPart (List Part) (Maybe Part)
    | Either Term Part Part


prepare : State -> List Value -> Term -> Request
prepare state inputs violation =
    let
        empty =
            { inputs = [], calls = [], terms = state.terms, violation = violation, branches = [] }
    in
    if List.isEmpty state.foreignCalls then
        empty

    else
        let
            used =
                dependencies (always Nothing) state.terms (termNames violation) Set.empty

            calls =
                state.foreignCalls
                    |> List.reverse
                    |> List.map (describeCall state)
                    |> List.filter (matters used)
        in
        if List.isEmpty calls then
            empty

        else
            { empty
                | inputs = List.map2 Tuple.pair (inputNames state.root.body) (List.map (describe state 6) inputs)
                , calls = calls
                , branches =
                    state.terms.choices
                        |> Dict.filter (\name _ -> Set.member name used)
                        |> Dict.values
                        |> List.concatMap (\( condition, _, _ ) -> termNames condition)
            }


describeCall : State -> ForeignCall -> Call
describeCall state call =
    { name = call.view |> String.words |> List.reverse |> List.head |> Maybe.withDefault call.view
    , path = call.path
    , arguments = List.map (describe state 6) call.arguments
    , result = describe state 6 call.result
    }


matters : Set String -> Call -> Bool
matters used call =
    List.any (\name -> Set.member name used) (partNames call.result)


inputNames : Core.Expr -> List String
inputNames (Core.Expr _ _ form) =
    case form of
        Core.Lambda parameters body ->
            List.map .name parameters ++ inputNames body

        _ ->
            []


{-| Definitions of solver steps are in order, and their operands are either names or literals. Follow the steps from
only the violated rule: a result looked up while translating an unused binding need not be shown. In a model, follow
only the chosen arm of a conditional.
-}
dependencies : (String -> Maybe String) -> Terms -> List String -> Set String -> Set String
dependencies read terms pending seen =
    case pending of
        [] ->
            seen

        name :: rest ->
            if Set.member name seen then
                dependencies read terms rest seen

            else
                dependencies read terms (operandsOf read terms name ++ rest) (Set.insert name seen)


operandsOf : (String -> Maybe String) -> Terms -> String -> List String
operandsOf read terms name =
    case Dict.get name terms.choices of
        Just ( condition, yes, no ) ->
            termNames condition
                ++ (case readTerm read condition of
                        Just "true" ->
                            termNames yes

                        Just "false" ->
                            termNames no

                        _ ->
                            termNames yes ++ termNames no
                   )

        Nothing ->
            if String.startsWith "s" name then
                String.dropLeft 1 name
                    |> String.toInt
                    |> Maybe.andThen (\index -> Array.get index terms.steps)
                    |> Maybe.map (Tuple.second >> String.replace "(" " " >> String.replace ")" " " >> String.words)
                    |> Maybe.withDefault []

            else
                []


describe : State -> Int -> Value -> Part
describe state depth value =
    let
        inside =
            describe state (depth - 1)
    in
    if depth <= 0 then
        Fixed "…"

    else
        case value of
            Number term ->
                WholePart term

            Boolean term ->
                BitPart term

            Unit ->
                Fixed "()"

            Product items ->
                Group "(" ", " ")" (List.map inside items)

            Record fields ->
                Group "{ " ", " " }" (Dict.toList fields |> List.map (\( name, part ) -> Field name (inside part)))

            Case constructor items ->
                Group constructor.name " " "" (List.map inside items)

            List items ->
                ListPart (List.map inside (List.take 8 items))
                    (if List.length items > 8 then
                        Just (Fixed "…")

                     else
                        Nothing
                    )

            Cons head tail ->
                ListPart [ inside head ] (Just (inside tail))

            Choice condition yes no ->
                Either condition (inside yes) (inside no)

            Opaque identity ->
                case Dict.get identity state.openedLists of
                    Just opened ->
                        inside opened

                    Nothing ->
                        Fixed (opaqueName state identity)

            Literal literal ->
                Fixed (literalText literal)

            Function _ _ _ ->
                Fixed "unknown function"


opaqueName : State -> Int -> String
opaqueName state identity =
    if Set.member identity state.texts then
        "unknown text"

    else if Dict.member identity state.listsOf then
        "unknown list"

    else
        "unknown value"


literalText : LiteralValue -> String
literalText literal =
    case literal of
        TextValue text ->
            "\"" ++ escape "\"" text ++ "\""

        FloatValue significand exponent ->
            significand ++ "e" ++ exponent

        CharacterValue letter ->
            "'" ++ escape "'" letter ++ "'"


escape : String -> String -> String
escape quote text =
    text
        |> String.replace "\\" "\\\\"
        |> String.replace quote ("\\" ++ quote)
        |> String.replace "\n" "\\n"
        |> String.replace "\u{000D}" "\\r"
        |> String.replace "\t" "\\t"


termNames : Term -> List String
termNames term =
    case term of
        Name name ->
            [ name ]

        _ ->
            []


partNames : Part -> List String
partNames part =
    case part of
        WholePart term ->
            termNames term

        BitPart term ->
            termNames term

        Group _ _ _ parts ->
            List.concatMap partNames parts

        Field _ value ->
            partNames value

        ListPart items tail ->
            List.concatMap partNames items ++ (Maybe.map partNames tail |> Maybe.withDefault [])

        Either condition yes no ->
            termNames condition ++ partNames yes ++ partNames no

        Fixed _ ->
            []


names : Request -> List String
names request =
    if List.isEmpty request.calls then
        []

    else
        let
            selection =
                request.branches ++ List.concatMap (termNames << .path) request.calls |> Set.fromList

            details =
                List.concatMap (partNames << .result) request.calls
                    ++ List.concatMap (partNames << Tuple.second) request.inputs
                    ++ List.concatMap (.arguments >> List.concatMap partNames) request.calls
        in
        Set.toList selection
            ++ (details |> Set.fromList |> (\all -> Set.diff all selection) |> Set.toList |> List.take 1024)


example : (String -> Maybe String) -> Request -> Maybe ForeignExample
example read request =
    if List.isEmpty request.calls then
        Nothing

    else
        let
            used =
                dependencies read request.terms (termNames request.violation) Set.empty

            calls =
                request.calls |> List.filter (\call -> readTerm read call.path == Just "true" && matters used call)
        in
        if List.isEmpty calls then
            Nothing

        else
            Just
                { inputs = List.map (\( name, value ) -> name ++ " " ++ show read value) request.inputs
                , calls = List.take 3 calls |> List.map (showCall read)
                , omitsCalls = List.length calls > 3
                }


showCall : (String -> Maybe String) -> Call -> { name : String, arguments : List String, result : String }
showCall read call =
    { name = call.name, arguments = List.map (show read) call.arguments, result = show read call.result }


readTerm : (String -> Maybe String) -> Term -> Maybe String
readTerm read term =
    case term of
        Yes ->
            Just "true"

        No ->
            Just "false"

        Whole number ->
            Just number

        Name name ->
            read name


choose : (String -> Maybe String) -> Term -> Part -> Part -> Maybe Part
choose read condition yes no =
    case readTerm read condition of
        Just "true" ->
            Just yes

        Just "false" ->
            Just no

        _ ->
            Nothing


show : (String -> Maybe String) -> Part -> String
show read part =
    case part of
        Fixed text ->
            text

        WholePart term ->
            readTerm read term |> Maybe.withDefault "unknown number"

        BitPart term ->
            case readTerm read term of
                Just "true" ->
                    "True"

                Just "false" ->
                    "False"

                _ ->
                    "unknown Bool"

        Field name value ->
            name ++ " = " ++ show read value

        Group first separator last items ->
            if last == "" && not (List.isEmpty items) then
                first ++ " " ++ String.join separator (List.map (showArgument read) items)

            else
                first ++ String.join separator (List.map (show read) items) ++ last

        Either condition yes no ->
            choose read condition yes no |> Maybe.map (show read) |> Maybe.withDefault "unknown case"

        ListPart _ _ ->
            "[" ++ String.join ", " (showItems read part) ++ "]"


showArgument : (String -> Maybe String) -> Part -> String
showArgument read part =
    case part of
        Either condition yes no ->
            choose read condition yes no |> Maybe.map (showArgument read) |> Maybe.withDefault "(unknown case)"

        Group _ _ "" (_ :: _) ->
            "(" ++ show read part ++ ")"

        WholePart _ ->
            let
                text =
                    show read part
            in
            if String.startsWith "-" text then
                "(" ++ text ++ ")"

            else
                text

        _ ->
            show read part


showItems : (String -> Maybe String) -> Part -> List String
showItems read part =
    case part of
        ListPart items tail ->
            List.map (show read) items ++ (Maybe.map (showItems read) tail |> Maybe.withDefault [])

        Either condition yes no ->
            choose read condition yes no |> Maybe.map (showItems read) |> Maybe.withDefault [ "…" ]

        _ ->
            [ "…" ]
