module Reading exposing (..)

import Json
import Json.Decode as Decode exposing (Decoder)
import Task exposing (Task)


type alias Line =
    deriving Json
    invariant { count } -> count >= 1
    { name : String, count : Int }


type Box a
    = Box a


keep : a -> Box a
keep value =
    Box value


wrongUpdate : Decoder Line
wrongUpdate =
    lineFromJson |> Decode.map (\line -> { line | count = line.count - 1 })


wrongThen : Decoder Line
wrongThen =
    lineFromJson |> Decode.andThen (\line -> Decode.succeed { line | count = 0 })


wrongPlain : Decoder { name : String, count : Int }
wrongPlain =
    Decode.map2 (\name count -> { name = name, count = count }) Decode.string Decode.int


wrongThroughPlain : Decoder Line
wrongThroughPlain =
    wrongPlain


unsigned : Decoder { name : String, count : Int }
unsigned =
    Decode.map2 (\name count -> { name = name, count = count }) Decode.string Decode.int


wrongThroughUnsigned : Decoder Line
wrongThroughUnsigned =
    unsigned


wrongList : Decoder (List Line)
wrongList =
    Decode.list (Decode.map (\count -> { name = "", count = count }) Decode.int)


wrongMaybe : Decoder (Maybe Line)
wrongMaybe =
    Decode.maybe (Decode.succeed { name = "", count = 0 })


wrongOrElse : Task String Line
wrongOrElse =
    Task.fail "x" |> Task.onError (\_ -> Task.succeed { name = "", count = 0 })


wrongError : Task Line Int
wrongError =
    Task.succeed 1 |> Task.andThen (\_ -> Task.fail { name = "", count = -1 })


wrongFlag : Bool -> Decoder Line
wrongFlag flag =
    if flag then
        lineFromJson

    else
        Decode.succeed { name = "", count = 0 }


wrongLet : Decoder Line
wrongLet =
    let
        made count =
            { name = "", count = count }
    in
    Decode.map made Decode.int


wrongLazy : Decoder Line
wrongLazy =
    Decode.lazy (\_ -> Decode.oneOf [ lineFromJson, Decode.null { name = "", count = 0 } ])


wrongPipe : Decoder Line
wrongPipe =
    Decode.succeed (\name count -> { name = name, count = count })
        |> Decode.map2 (|>) Decode.string
        |> Decode.map2 (|>) Decode.int


wrongBox : Box Line
wrongBox =
    keep { name = "", count = 0 }


wrongPair : ( Decoder Line, Int )
wrongPair =
    ( Decode.succeed { name = "", count = 0 }, 1 )


wrongArgument : Int -> Task Never Line
wrongArgument count =
    Task.succeed { name = "", count = count }


rightList : Decoder (List Line)
rightList =
    Decode.list lineFromJson


rightField : Decoder Line
rightField =
    Decode.field "line" lineFromJson


rightChecked : Int -> Task String Line
rightChecked count =
    if count >= 1 then
        Task.succeed { name = "", count = count }

    else
        Task.fail "none"


rightThen : Decoder Line
rightThen =
    Decode.int
        |> Decode.andThen
            (\count ->
                if count >= 1 then
                    Decode.succeed { name = "", count = count }

                else
                    Decode.fail "none"
            )
