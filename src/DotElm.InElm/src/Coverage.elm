module Coverage exposing (check)

{-| Finds cases that no branch handles, branches that can never be chosen, and numbers that are too large for an Int.
-}

import Checked exposing (..)
import Context exposing (Context)
import Dict
import Infer exposing (Typed)
import Reports exposing (Diagnostic, Reports)
import Resolve exposing (ResolvedModule)
import Resolved exposing (Binding(..), Expr(..), Group(..), Head(..), Pattern(..))
import Syntax exposing (Range)


{-| What is outermost in a value. A case has its type, its index in it, its name and its number of arguments.
-}
type Shape
    = TupleShape Int
    | NilShape
    | ConsShape
    | CaseShape GlobalName Int String Int
    | LiteralShape Resolved.Literal


{-| A part of a row: anything at all, or a pattern that is looked into only when its column is reached.
-}
type Part
    = Any
    | Look (Pattern Type)


type alias Row =
    List Part


{-| All that the search needs to know about the module.
-}
type alias Env =
    { context : Context, resolved : ResolvedModule, typed : Typed }


arity : Shape -> Int
arity shape =
    case shape of
        TupleShape count ->
            count

        CaseShape _ _ _ count ->
            count

        ConsShape ->
            2

        NilShape ->
            0

        LiteralShape _ ->
            0


{-| What a part asks for, with the parts inside it, or nothing if it accepts everything.
-}
shapeOf : Part -> Maybe ( Shape, Row )
shapeOf part =
    case part of
        Any ->
            Nothing

        Look (Pattern _ _ _ form) ->
            case form of
                Resolved.AliasPattern inner _ ->
                    shapeOf (Look inner)

                Resolved.LiteralPattern (Resolved.Number digits) ->
                    Just ( LiteralShape (Resolved.Number (decimal digits)), [] )

                Resolved.LiteralPattern value ->
                    Just ( LiteralShape value, [] )

                Resolved.TuplePattern items ->
                    Just ( TupleShape (List.length items), List.map Look items )

                Resolved.NilPattern ->
                    Just ( NilShape, [] )

                Resolved.ConsPattern head tail ->
                    Just ( ConsShape, [ Look head, Look tail ] )

                Resolved.ConstructorPattern info items ->
                    case info.kind of
                        Constructor owner index ->
                            Just ( CaseShape owner index info.name.name (List.length items), List.map Look items )

                        -- Nothing else can be written here.
                        _ ->
                            Nothing

                _ ->
                    Nothing


anything : Int -> Row
anything count =
    List.repeat count Any


{-| The rows that still apply once the first column is known to have this shape, with its parts as new columns.
-}
specialise : Shape -> List Row -> List Row
specialise shape rows =
    let
        one row =
            case row of
                first :: rest ->
                    case shapeOf first of
                        Nothing ->
                            Just (anything (arity shape) ++ rest)

                        Just ( other, parts ) ->
                            if other == shape then
                                Just (parts ++ rest)

                            else
                                Nothing

                [] ->
                    Nothing
    in
    rows |> List.filterMap one


{-| The rows that apply to a first column with none of the shapes they mention.
-}
otherwise : List Row -> List Row
otherwise rows =
    let
        one row =
            case row of
                first :: rest ->
                    if shapeOf first == Nothing then
                        Just rest

                    else
                        Nothing

                [] ->
                    Nothing
    in
    rows |> List.filterMap one


shapesOf : List Row -> List Shape
shapesOf rows =
    let
        add row found =
            case row |> List.head |> Maybe.andThen shapeOf of
                Just ( shape, _ ) ->
                    if List.member shape found then
                        found

                    else
                        shape :: found

                Nothing ->
                    found
    in
    rows |> List.foldl add [] |> List.reverse


{-| Every shape that the type of this one has, or nothing when there are too many to list.
-}
siblings : Env -> Shape -> Maybe (List Shape)
siblings env shape =
    case shape of
        TupleShape _ ->
            Just [ shape ]

        NilShape ->
            Just [ NilShape, ConsShape ]

        ConsShape ->
            Just [ NilShape, ConsShape ]

        LiteralShape _ ->
            Nothing

        CaseShape owner _ _ _ ->
            casesOf env owner
                |> List.map (\item -> CaseShape owner item.index item.name.name (List.length item.arguments))
                |> Just


casesOf : Env -> GlobalName -> List ConstructorInfo
casesOf { context, resolved } owner =
    let
        info =
            if owner.home == context.home then
                Dict.get owner.name resolved.types

            else
                case Dict.get ( owner.home.package, owner.home.name ) context.dependencies of
                    Just (Ready contract) ->
                        Dict.get owner.name contract.types

                    _ ->
                        Nothing
    in
    case info |> Maybe.map .shape of
        Just (Union cases) ->
            cases

        -- A type offers its cases wherever one of them can be written.
        _ ->
            []


{-| Every shape of the type, if these are all of them.
-}
complete : Env -> List Shape -> Maybe (List Shape)
complete env shapes =
    case shapes |> List.head |> Maybe.andThen (siblings env) of
        Just all ->
            if all |> List.all (\shape -> List.member shape shapes) then
                Just all

            else
                Nothing

        Nothing ->
            Nothing


{-| Whether some value reaches the row after passing every row before it. Any one of what is waiting is enough.
-}
useful : Env -> List ( List Row, Row ) -> Bool
useful env waiting =
    case waiting of
        [] ->
            False

        ( [], _ ) :: _ ->
            True

        ( _, [] ) :: later ->
            useful env later

        ( rows, first :: rest ) :: later ->
            case shapeOf first of
                Just ( shape, parts ) ->
                    useful env (( specialise shape rows, parts ++ rest ) :: later)

                Nothing ->
                    case complete env (shapesOf rows) of
                        Just all ->
                            useful env
                                (List.map (\shape -> ( specialise shape rows, anything (arity shape) ++ rest )) all
                                    ++ later
                                )

                        Nothing ->
                            useful env (( otherwise rows, rest ) :: later)


{-| A value that no row accepts: its shapes in reading order, the last first, with nothing for what does not matter.
-}
type alias Witness =
    List (Maybe Shape)


type alias Search =
    { rows : List Row, columns : Int, seen : Witness }


{-| Up to `limit` witnesses, the last first.
-}
missing : Env -> Int -> List Search -> List Witness -> List Witness
missing env limit waiting found =
    case waiting of
        [] ->
            found

        { rows, columns, seen } :: later ->
            if limit == 0 then
                found

            else if List.isEmpty rows then
                missing env (limit - 1) later ((List.repeat columns Nothing ++ seen) :: found)

            else if columns == 0 then
                missing env limit later found

            else
                let
                    shapes =
                        shapesOf rows

                    without parts =
                        { rows = otherwise rows, columns = columns - 1, seen = parts ++ seen }

                    next shape =
                        if List.member shape shapes then
                            { rows = specialise shape rows
                            , columns = arity shape + columns - 1
                            , seen = Just shape :: seen
                            }

                        else
                            without (List.repeat (arity shape) Nothing ++ [ Just shape ])
                in
                case shapes |> List.head |> Maybe.andThen (siblings env) of
                    Nothing ->
                        missing env limit (without [ Nothing ] :: later) found

                    Just all ->
                        missing env limit (List.map next all ++ later) found


{-| Read backwards, every shape comes after its parts, which are then the first of what is written, in reading order.
-}
write : Witness -> String
write witness =
    let
        step part written =
            case part of
                Nothing ->
                    ( "_", True ) :: written

                Just shape ->
                    writeShape shape
                        (List.take (arity shape) written)
                        :: List.drop (arity shape) written
    in
    case witness |> List.foldl step [] of
        ( text, _ ) :: _ ->
            text

        [] ->
            "_"


{-| A text with whether it can stand inside another without parentheses.
-}
writeShape : Shape -> List ( String, Bool ) -> ( String, Bool )
writeShape shape parts =
    let
        inside ( text, isSimple ) =
            if isSimple then
                text

            else
                "(" ++ text ++ ")"
    in
    case ( shape, parts ) of
        ( ConsShape, [ first, ( rest, _ ) ] ) ->
            ( inside first ++ " :: " ++ rest, False )

        ( TupleShape _, _ ) ->
            ( "(" ++ (parts |> List.map Tuple.first |> String.join ", ") ++ ")", True )

        ( CaseShape _ _ name _, _ ) ->
            ( name :: List.map inside parts |> String.join " ", List.isEmpty parts )

        _ ->
            ( "[]", True )



-- NUMBERS


{-| Reports a number that an Int cannot hold. One whose type is a variable that no use of a definition chooses is an
Int in the end.
-}
inRange : Env -> Type -> Range -> String -> Resolved.Literal -> Reports -> Reports
inRange env kind range sign value reports =
    case value of
        Resolved.Number digits ->
            -- Every shorter one fits.
            if String.length digits > 15 && isTooLarge sign digits && isInt env kind then
                reports
                    |> tell "T004"
                        range
                        "Int from -9223372036854775808 to 9223372036854775807"
                        (sign ++ decimal digits)

            else
                reports

        _ ->
            reports


isTooLarge : String -> String -> Bool
isTooLarge sign digits =
    let
        number =
            decimal digits

        largest =
            if sign == "-" then
                "9223372036854775808"

            else
                "9223372036854775807"
    in
    isWhole digits
        && (String.length number > 19 || (String.length number == 19 && number > largest))


isWhole : String -> Bool
isWhole digits =
    String.startsWith "0x" digits || String.all Char.isDigit digits


isInt : Env -> Type -> Bool
isInt { context, typed } kind =
    case kind of
        Variable id ->
            not (typed.quantifiers |> List.any (\( _, chosen ) -> List.member id chosen))

        Named name _ ->
            name == context.language.int

        _ ->
            False


{-| A whole number in decimal, whatever its size.
-}
decimal : String -> String
decimal digits =
    if String.startsWith "0x" digits then
        digits
            |> String.dropLeft 2
            |> String.toList
            |> List.foldl (\digit number -> timesSixteen (valueOf digit) number) []
            |> List.reverse
            |> List.map String.fromInt
            |> String.concat
            |> orZero

    else
        digits


orZero : String -> String
orZero text =
    if text == "" then
        "0"

    else
        text


valueOf : Char -> Int
valueOf digit =
    let
        code =
            Char.toCode (Char.toLower digit)
    in
    if code >= 97 then
        code - 87

    else
        code - 48


{-| A number is its decimal digits here, the last first.
-}
timesSixteen : Int -> List Int -> List Int
timesSixteen carried number =
    case number of
        [] ->
            if carried == 0 then
                []

            else
                modBy 10 carried :: timesSixteen (carried // 10) []

        digit :: rest ->
            let
                sum =
                    digit * 16 + carried
            in
            modBy 10 sum :: timesSixteen (sum // 10) rest



-- THE WHOLE MODULE


tell : String -> Range -> String -> String -> Reports -> Reports
tell code range expected found reports =
    reports |> Reports.report code range expected found [] |> Tuple.second


check : Context -> ResolvedModule -> Typed -> List Diagnostic
check context resolved typed =
    let
        env =
            { context = context, resolved = resolved, typed = typed }

        ( bodies, reports ) =
            ( [], Reports.empty context.path ) |> definitions env typed.groups
    in
    (expressions env bodies reports).errors |> List.reverse


{-| Checks what definitions take apart, and adds their bodies to what is waiting.
-}
definitions : Env -> List (Group Type) -> ( List (Expr Type), Reports ) -> ( List (Expr Type), Reports )
definitions env groups before =
    let
        one (Binding { head, body }) ( waiting, reports ) =
            ( body :: waiting
            , case head of
                Resolved.Function _ arguments ->
                    arguments |> List.foldl (irrefutable env) reports

                Destructure shape ->
                    reports |> irrefutable env shape
            )
    in
    groups |> List.foldl (\(Group { bindings }) now -> List.foldl one now bindings) before


expressions : Env -> List (Expr Type) -> Reports -> Reports
expressions env waiting reports =
    case waiting of
        [] ->
            reports

        (Expr _ range kind form) :: later ->
            let
                fields items =
                    items |> List.foldl (\( _, item ) rest -> item :: rest) later
            in
            case form of
                Resolved.Literal value ->
                    reports |> inRange env kind range "" value |> expressions env later

                -- The smallest Int can only be written with its sign.
                Resolved.Negate (Expr _ _ _ (Resolved.Literal value)) ->
                    reports |> inRange env kind range "-" value |> expressions env later

                Resolved.Negate inner ->
                    reports |> expressions env (inner :: later)

                Resolved.Tuple items ->
                    reports |> expressions env (List.foldl (::) later items)

                Resolved.ListOf items ->
                    reports |> expressions env (List.foldl (::) later items)

                Resolved.Record items ->
                    reports |> expressions env (fields items)

                Resolved.Update _ items ->
                    reports |> expressions env (fields items)

                Resolved.Access inner _ ->
                    reports |> expressions env (inner :: later)

                Resolved.Apply head items ->
                    reports |> expressions env (List.foldl (::) (head :: later) items)

                Resolved.Infix _ left right ->
                    reports |> expressions env (right :: left :: later)

                Resolved.If condition yes no ->
                    reports |> expressions env (no :: yes :: condition :: later)

                Resolved.Lambda arguments body ->
                    arguments |> List.foldl (irrefutable env) reports |> expressions env (body :: later)

                Resolved.Let groups body ->
                    let
                        ( bodies, after ) =
                            ( later, reports ) |> definitions env groups
                    in
                    after |> expressions env (body :: bodies)

                Resolved.Case subject items ->
                    items
                        |> List.foldl (\( shape, _ ) -> numbers env [ shape ])
                            (reports |> branches env subject (List.map Tuple.first items))
                        |> expressions env (items |> List.foldl (\( _, body ) rest -> body :: rest) (subject :: later))

                _ ->
                    reports |> expressions env later


numbers : Env -> List (Pattern Type) -> Reports -> Reports
numbers env waiting reports =
    case waiting of
        [] ->
            reports

        ((Pattern _ range kind form) as shape) :: later ->
            case form of
                Resolved.LiteralPattern value ->
                    reports |> inRange env kind range "" value |> numbers env later

                _ ->
                    reports |> numbers env (List.foldl (::) later (partsOf shape))


partsOf : Pattern t -> List (Pattern t)
partsOf (Pattern _ _ _ form) =
    case form of
        Resolved.TuplePattern items ->
            items

        Resolved.ConstructorPattern _ items ->
            items

        Resolved.ConsPattern head tail ->
            [ head, tail ]

        Resolved.AliasPattern item _ ->
            [ item ]

        _ ->
            []


{-| Whether nothing in these was left unknown by an error.
-}
healthy : List (Pattern Type) -> Bool
healthy waiting =
    case waiting of
        [] ->
            True

        ((Pattern _ _ kind form) as shape) :: later ->
            case ( kind, form ) of
                ( Poison _, _ ) ->
                    False

                ( _, Resolved.BrokenPattern _ ) ->
                    False

                _ ->
                    healthy (List.foldl (::) later (partsOf shape))


exhaustive : Env -> Range -> List Row -> Reports -> Reports
exhaustive env range rows reports =
    case missing env 4 [ { rows = rows, columns = 1, seen = [] } ] [] |> List.reverse of
        [] ->
            reports

        witnesses ->
            let
                more =
                    if List.length witnesses > 3 then
                        " and more"

                    else
                        ""
            in
            reports
                |> tell "C001"
                    range
                    "exhaustive patterns"
                    ("missing " ++ (witnesses |> List.take 3 |> List.map write |> String.join ", ") ++ more)


{-| A pattern with nowhere else to go must accept everything.
-}
irrefutable : Env -> Pattern Type -> Reports -> Reports
irrefutable env ((Pattern _ range _ form) as shape) reports =
    case form of
        Resolved.BindPattern _ ->
            reports

        _ ->
            if healthy [ shape ] then
                reports |> exhaustive env range [ [ Look shape ] ]

            else
                reports


branches : Env -> Expr Type -> List (Pattern Type) -> Reports -> Reports
branches env (Expr _ range kind _) shapes reports =
    let
        -- Both have the last first.
        one ((Pattern _ place _ _) as shape) ( rows, now ) =
            if useful env [ ( List.reverse rows, [ Look shape ] ) ] then
                ( [ Look shape ] :: rows, now )

            else
                ( rows, now |> tell "C002" place "useful pattern" "pattern already covered" )
    in
    case kind of
        Poison _ ->
            reports

        _ ->
            if healthy shapes then
                let
                    ( rows, after ) =
                        shapes |> List.foldl one ( [], reports )
                in
                after |> exhaustive env range (List.reverse rows)

            else
                reports
