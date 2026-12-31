module Deep exposing (..)

{-| Types that contain themselves, with a rule somewhere inside. A wrong one that only shows more than 60 steps down is
not found by trying it.
-}

import Dict exposing (Dict)
import Json
import Json.Decode as Decode exposing (Decoder)
import Json.Encode as Encode exposing (Value)


type alias Line =
    deriving Json
    invariant { count } -> count >= 1
    { name : String, count : Int }


type Payment =
    deriving Json
    | Goods Line
    | Split Int Payment


type Tree =
    deriving Json
    | Node Line (List Tree)


type Chain =
    deriving Json
    | End
    | Link Line Chain


type Both =
    deriving Json
    | Leaf Line
    | Pair Both Both
    | Perhaps (Maybe Both)


type Named =
    deriving Json
    | Single Line
    | Many (Dict String Named)


type alias Order =
    deriving Json
    invariant { id } -> id >= 1
    { id : Int, payment : Payment }


type alias Forest =
    deriving Json
    invariant { from, to } -> from <= to
    { from : Int, to : Int, trees : List Tree, chain : Chain, both : Maybe Both, named : Named }


type alias Outer =
    deriving Json
    invariant { id } -> id >= 1
    { id : Int, inner : Forest, order : Order }


type alias Stock =
    invariant { least } -> least >= 0
    { least : Int, lines : Dict String Line }


empty : { name : String, count : Int }
empty =
    { name = "", count = 0 }


one : { name : String, count : Int }
one =
    { name = "", count = 1 }


depth : Payment -> Int
depth payment =
    case payment of
        Goods _ ->
            0

        Split _ inner ->
            min 1000000 (depth inner + 1)


rightDeep : Decoder Payment
rightDeep =
    Decode.map (Split 2) paymentFromJson


rightInner : Decoder Payment
rightInner =
    Decode.map
        (\payment ->
            case payment of
                Split _ inner ->
                    inner

                Goods line ->
                    Goods { line | count = max 1 line.count }
        )
        paymentFromJson


rightLink : Decoder Chain
rightLink =
    Decode.map2 Link lineFromJson chainFromJson


rightTree : Decoder Tree
rightTree =
    Decode.map (\tree -> Node one [ tree, tree ]) treeFromJson


rightOrder : Decoder Order
rightOrder =
    Decode.map2 (\id payment -> { id = max 1 id, payment = payment }) Decode.int paymentFromJson


rightStock : Decoder Stock
rightStock =
    Decode.map2 (\least lines -> { least = max 0 least, lines = lines }) Decode.int (Decode.dict lineFromJson)


rightHand : Decoder Payment
rightHand =
    Decode.oneOf
        [ Decode.map Goods lineFromJson
        , Decode.map2 Split Decode.int (Decode.lazy (\_ -> rightHand))
        ]


rightWriter : Order -> Value
rightWriter order =
    orderToJson { order | payment = Split 1 order.payment }


rightGrow : Payment -> Payment
rightGrow payment =
    case payment of
        Goods line ->
            Goods { line | name = "a" }

        Split count inner ->
            Split count (rightGrow inner)


rightGrown : Decoder Payment
rightGrown =
    Decode.map rightGrow paymentFromJson


wrongDeep : Decoder Payment
wrongDeep =
    Decode.map (\_ -> Split 2 (Split 3 (Goods empty))) paymentFromJson


broken : Payment -> Payment
broken payment =
    case payment of
        Goods line ->
            Goods line

        Split count inner ->
            if depth payment > 60 then
                Split count (Goods empty)

            else
                Split count inner


wrongDeepOnly : Decoder Payment
wrongDeepOnly =
    Decode.map broken paymentFromJson


wrongDeepInPlace : Decoder Payment
wrongDeepInPlace =
    Decode.map
        (\payment ->
            if depth payment > 60 then
                Split 1 (Goods empty)

            else
                payment
        )
        paymentFromJson


wrongHand : Decoder Payment
wrongHand =
    Decode.oneOf
        [ Decode.map (\count -> Goods { name = "", count = count }) Decode.int
        , Decode.map2 Split Decode.int (Decode.lazy (\_ -> wrongHand))
        ]


wrongTree : Decoder Tree
wrongTree =
    Decode.map (\tree -> Node one [ tree, Node empty [] ]) treeFromJson


wrongLink : Decoder Chain
wrongLink =
    Decode.map (\chain -> Link one (Link empty chain)) chainFromJson


wrongOrder : Decoder Order
wrongOrder =
    Decode.map2 (\id payment -> { id = id, payment = payment }) Decode.int paymentFromJson


wrongOrderDeep : Decoder Order
wrongOrderDeep =
    Decode.map2 (\id payment -> { id = max 1 id, payment = broken payment }) Decode.int paymentFromJson


wrongWriter : Order -> Value
wrongWriter order =
    orderToJson { order | payment = broken order.payment }


wrongWriterId : Order -> Value
wrongWriterId order =
    if depth order.payment > 60 then
        orderToJson { order | id = 0 }

    else
        orderToJson order


wrongWritten : Payment -> Value
wrongWritten payment =
    paymentToJson (broken payment)


wrongSome : Decoder Both
wrongSome =
    Decode.map (\both -> Pair both (Perhaps (Just (Leaf empty)))) bothFromJson


wrongNamed : Decoder Named
wrongNamed =
    Decode.map (\named -> Many (Dict.fromList [ ( "", named ), ( "a", Single empty ) ])) namedFromJson
