module Shared exposing (..)

import Carriers exposing (Codec, Writer)
import Json


type alias Line =
    deriving Json
    invariant { count } -> count >= 1
    { name : String, count : Int }


type alias Plain =
    { name : String, count : Int }


type alias Setup =
    { codec : Codec Line, name : String }


empty : Plain
empty =
    { name = "", count = 0 }


one : Plain
one =
    { name = "", count = 1 }


lineCodec : Codec Line
lineCodec =
    Carriers.codec lineFromJson lineToJson


lineWriter : Writer Line
lineWriter =
    Carriers.writer lineToJson


setup : Setup
setup =
    { codec = lineCodec, name = "" }
