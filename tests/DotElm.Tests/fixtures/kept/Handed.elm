module Handed exposing (..)

import Json
import Json.Decode as Decode exposing (Decoder)
import Task exposing (Task)


type alias Line =
    deriving Json
    invariant { count } -> count >= 1
    { name : String, count : Int }


type alias Order =
    deriving Json
    invariant { id } -> id >= 1
    { id : Int, held : Line }


type alias Two =
    { first : Line, second : { name : String, count : Int } }


type Payment =
    deriving Json
    | Goods Line
    | Split Int Payment


empty : { name : String, count : Int }
empty =
    { name = "", count = 0 }


unchecked : Decoder { name : String, count : Int }
unchecked =
    Decode.succeed empty


amount : Line -> Int
amount line =
    line.count


sum : Line -> Line -> Int
sum first second =
    first.count + second.count


makeTwo first second =
    { first = first, second = second }


given : Result String Order -> Task String Order
given made =
    case made of
        Ok order ->
            Task.succeed order

        Err problem ->
            Task.fail problem


handOver : ((item -> Decoder made) -> Decoder made) -> (item -> Decoder made) -> Decoder made
handOver run next =
    run next


wrapped : (item -> made) -> Decoder (item -> made)
wrapped change =
    Decode.succeed change



-- WHAT IS HANDED ON GETS WHAT IT NEEDS


rightMap : Decoder Int
rightMap =
    Decode.map amount lineFromJson


rightArgument : Decoder Line -> Decoder Int
rightArgument decoder =
    Decode.map amount decoder


rightTwice : Decoder Int
rightTwice =
    Decode.map2 sum lineFromJson lineFromJson


rightPartly : Decoder Int
rightPartly =
    Decode.map (sum { name = "", count = 1 }) lineFromJson


rightGuarded : Int -> Decoder Int
rightGuarded count =
    if count >= 1 then
        Decode.map amount (Decode.succeed { name = "", count = count })

    else
        Decode.fail ""


rightOrder : Decoder Order
rightOrder =
    Decode.map2 orderFrom Decode.int lineFromJson |> Json.checked


rightTask : Task String Order
rightTask =
    Task.map2 orderFrom (Task.succeed 1) (Task.succeed { name = "", count = 1 }) |> Task.andThen given


rightRecord : Decoder Two
rightRecord =
    Decode.map2 (\first second -> { first = first, second = second }) lineFromJson unchecked


rightPair : Decoder ( Line, Line )
rightPair =
    Decode.map2 Tuple.pair lineFromJson lineFromJson


rightThen : Decoder Line
rightThen =
    lineFromJson |> Decode.andThen (\line -> Decode.succeed line)


rightTested : Decoder Line
rightTested =
    unchecked
        |> Decode.andThen
            (\line ->
                if line.count >= 1 then
                    Decode.succeed line

                else
                    Decode.fail ""
            )


rightInItself : Decoder Payment
rightInItself =
    Decode.oneOf [ Decode.map2 Split Decode.int (Decode.lazy (\_ -> rightInItself)), Decode.map Goods lineFromJson ]



-- SOMETHING ELSE CAN GET THERE


wrongMap : Decoder Int
wrongMap =
    Decode.map amount unchecked


wrongInside : Decoder Int
wrongInside =
    Decode.map (\number -> number) (Decode.map amount unchecked)


wrongLater : Decoder Int
wrongLater =
    let
        made =
            Decode.succeed amount
    in
    Decode.map2 (\line function -> function line) unchecked made


wrongCallback : Decoder Int
wrongCallback =
    Decode.map (\function -> function empty) (Decode.succeed amount)


wrongEscape : Decoder ({ name : String, count : Int } -> Int)
wrongEscape =
    Decode.succeed amount


wrongUnsigned =
    Decode.succeed amount


wrongUnused : Decoder Int
wrongUnused =
    Decode.map2 (\_ right -> right) (Decode.map amount unchecked) (Decode.map amount lineFromJson)


wrongPartly : Decoder Int
wrongPartly =
    Decode.map (sum empty) lineFromJson


wrongSecond : Decoder Int
wrongSecond =
    Decode.map2 sum lineFromJson unchecked


wrongBranch : Bool -> Decoder Int
wrongBranch isRead =
    Decode.map amount
        (if isRead then
            lineFromJson

         else
            unchecked
        )


wrongTask : Task String Order
wrongTask =
    Task.map2 orderFrom (Task.succeed 1) (Task.succeed empty) |> Task.andThen given


wrongHandOver : Decoder Line
wrongHandOver =
    handOver (\next -> next empty) (\line -> Decode.succeed line)


wrongRecord : Decoder Two
wrongRecord =
    Decode.map2 (\first second -> { first = first, second = second }) unchecked lineFromJson


wrongMade : Decoder Two
wrongMade =
    Decode.map (makeTwo empty) lineFromJson


wrongChanged : Decoder Two
wrongChanged =
    Decode.map
        (\line ->
            let
                changed =
                    { line | count = 0 }
            in
            { first = changed, second = line }
        )
        lineFromJson


wrongPair : Decoder ( Line, Line )
wrongPair =
    Decode.map2 Tuple.pair lineFromJson unchecked


wrongList : Decoder (List Line)
wrongList =
    Decode.map2 (::) unchecked (Decode.list lineFromJson)


wrongWrapped : Decoder ({ name : String, count : Int } -> Line)
wrongWrapped =
    wrapped identity


wrongCase : Decoder Payment
wrongCase =
    Decode.succeed Split |> Json.and Decode.int |> Json.and (Decode.map Goods unchecked)


wrongInItself : Decoder Payment
wrongInItself =
    Decode.oneOf [ Decode.lazy (\_ -> wrongInItself), Decode.map Goods unchecked ]


wrongEachTime : Decoder Line
wrongEachTime =
    Decode.oneOf [ lineFromJson, Decode.lazy (\_ -> wrongEachTime) ]
        |> Decode.map (\line -> { line | count = line.count - 1 })
