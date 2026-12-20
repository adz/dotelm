module Fixture exposing (..)


type Chain a
    = Nil
    | Cons a (Chain a)


type Tree a
    = Empty
    | Node Int a (Tree a) (Tree a) Int


type alias Model =
    { f0 : Int, f1 : Int, f2 : Int, f3 : Int, f4 : Int, f5 : Int, f6 : Int, f7 : Int, f8 : Int, f9 : Int, f10 : Int, f11 : Int }


type Message
    = Msg0 Int
    | Msg1 Int
    | Msg2 Int
    | Msg3 Int
    | Msg4 Int
    | Msg5 Int
    | Msg6 Int
    | Msg7 Int
    | Msg8 Int
    | Msg9 Int
    | Msg10 Int
    | Msg11 Int
    | Msg12 Int
    | Msg13 Int
    | Msg14 Int


fixture0 : Chain a -> Chain a
fixture0 x =
    x


fixture1 : Int -> Int
fixture1 x =
    let
        delta =
            1
    in
    (\y -> delta + y) x


fixture2 : Model -> Model
fixture2 m =
    { m | f0 = 2 }


fixture3 : Message -> Int
fixture3 message =
    case message of
        Msg0 _ ->
            1

        Msg1 _ ->
            2

        _ ->
            3


fixture4 : Chain a -> Chain a
fixture4 x =
    x


fixture5 : Int -> Int
fixture5 x =
    let
        delta =
            5
    in
    (\y -> delta + y) x


fixture6 : Model -> Model
fixture6 m =
    { m | f0 = 6 }


fixture7 : Message -> Int
fixture7 message =
    case message of
        Msg0 _ ->
            1

        Msg1 _ ->
            2

        _ ->
            3


fixture8 : Chain a -> Chain a
fixture8 x =
    x


fixture9 : Int -> Int
fixture9 x =
    let
        delta =
            9
    in
    (\y -> delta + y) x


fixture10 : Model -> Model
fixture10 m =
    { m | f0 = 10 }


fixture11 : Message -> Int
fixture11 message =
    case message of
        Msg0 _ ->
            1

        Msg1 _ ->
            2

        _ ->
            3


fixture12 : Chain a -> Chain a
fixture12 x =
    x


fixture13 : Int -> Int
fixture13 x =
    let
        delta =
            13
    in
    (\y -> delta + y) x


fixture14 : Model -> Model
fixture14 m =
    { m | f0 = 14 }


fixture15 : Message -> Int
fixture15 message =
    case message of
        Msg0 _ ->
            1

        Msg1 _ ->
            2

        _ ->
            3


fixture16 : Chain a -> Chain a
fixture16 x =
    x


fixture17 : Int -> Int
fixture17 x =
    let
        delta =
            17
    in
    (\y -> delta + y) x


fixture18 : Model -> Model
fixture18 m =
    { m | f0 = 18 }


fixture19 : Message -> Int
fixture19 message =
    case message of
        Msg0 _ ->
            1

        Msg1 _ ->
            2

        _ ->
            3


fixture20 : Chain a -> Chain a
fixture20 x =
    x


fixture21 : Int -> Int
fixture21 x =
    let
        delta =
            21
    in
    (\y -> delta + y) x


fixture22 : Model -> Model
fixture22 m =
    { m | f0 = 22 }


fixture23 : Message -> Int
fixture23 message =
    case message of
        Msg0 _ ->
            1

        Msg1 _ ->
            2

        _ ->
            3


fixture24 : Chain a -> Chain a
fixture24 x =
    x


fixture25 : Int -> Int
fixture25 x =
    let
        delta =
            25
    in
    (\y -> delta + y) x


fixture26 : Model -> Model
fixture26 m =
    { m | f0 = 26 }


fixture27 : Message -> Int
fixture27 message =
    case message of
        Msg0 _ ->
            1

        Msg1 _ ->
            2

        _ ->
            3


fixture28 : Chain a -> Chain a
fixture28 x =
    x


fixture29 : Int -> Int
fixture29 x =
    let
        delta =
            29
    in
    (\y -> delta + y) x


fixture30 : Model -> Model
fixture30 m =
    { m | f0 = 30 }


fixture31 : Message -> Int
fixture31 message =
    case message of
        Msg0 _ ->
            1

        Msg1 _ ->
            2

        _ ->
            3


fixture32 : Chain a -> Chain a
fixture32 x =
    x


fixture33 : Int -> Int
fixture33 x =
    let
        delta =
            33
    in
    (\y -> delta + y) x


fixture34 : Model -> Model
fixture34 m =
    { m | f0 = 34 }


fixture35 : Message -> Int
fixture35 message =
    case message of
        Msg0 _ ->
            1

        Msg1 _ ->
            2

        _ ->
            3


fixture36 : Chain a -> Chain a
fixture36 x =
    x


fixture37 : Int -> Int
fixture37 x =
    let
        delta =
            37
    in
    (\y -> delta + y) x


fixture38 : Model -> Model
fixture38 m =
    { m | f0 = 38 }


fixture39 : Message -> Int
fixture39 message =
    case message of
        Msg0 _ ->
            1

        Msg1 _ ->
            2

        _ ->
            3


fixture40 : Chain a -> Chain a
fixture40 x =
    x


fixture41 : Int -> Int
fixture41 x =
    let
        delta =
            41
    in
    (\y -> delta + y) x


fixture42 : Model -> Model
fixture42 m =
    { m | f0 = 42 }


fixture43 : Message -> Int
fixture43 message =
    case message of
        Msg0 _ ->
            1

        Msg1 _ ->
            2

        _ ->
            3


fixture44 : Chain a -> Chain a
fixture44 x =
    x


fixture45 : Int -> Int
fixture45 x =
    let
        delta =
            45
    in
    (\y -> delta + y) x


fixture46 : Model -> Model
fixture46 m =
    { m | f0 = 46 }


fixture47 : Message -> Int
fixture47 message =
    case message of
        Msg0 _ ->
            1

        Msg1 _ ->
            2

        _ ->
            3


fixture48 : Chain a -> Chain a
fixture48 x =
    x


fixture49 : Int -> Int
fixture49 x =
    let
        delta =
            49
    in
    (\y -> delta + y) x


fixture50 : Model -> Model
fixture50 m =
    { m | f0 = 50 }


fixture51 : Message -> Int
fixture51 message =
    case message of
        Msg0 _ ->
            1

        Msg1 _ ->
            2

        _ ->
            3


fixture52 : Chain a -> Chain a
fixture52 x =
    x


fixture53 : Int -> Int
fixture53 x =
    let
        delta =
            53
    in
    (\y -> delta + y) x


fixture54 : Model -> Model
fixture54 m =
    { m | f0 = 54 }


fixture55 : Message -> Int
fixture55 message =
    case message of
        Msg0 _ ->
            1

        Msg1 _ ->
            2

        _ ->
            3


fixture56 : Chain a -> Chain a
fixture56 x =
    x


fixture57 : Int -> Int
fixture57 x =
    let
        delta =
            57
    in
    (\y -> delta + y) x


fixture58 : Model -> Model
fixture58 m =
    { m | f0 = 58 }


fixture59 : Message -> Int
fixture59 message =
    case message of
        Msg0 _ ->
            1

        Msg1 _ ->
            2

        _ ->
            3


fixture60 : Chain a -> Chain a
fixture60 x =
    x


fixture61 : Int -> Int
fixture61 x =
    let
        delta =
            61
    in
    (\y -> delta + y) x


fixture62 : Model -> Model
fixture62 m =
    { m | f0 = 62 }


fixture63 : Message -> Int
fixture63 message =
    case message of
        Msg0 _ ->
            1

        Msg1 _ ->
            2

        _ ->
            3


fixture64 : Chain a -> Chain a
fixture64 x =
    x


fixture65 : Int -> Int
fixture65 x =
    let
        delta =
            65
    in
    (\y -> delta + y) x


fixture66 : Model -> Model
fixture66 m =
    { m | f0 = 66 }


fixture67 : Message -> Int
fixture67 message =
    case message of
        Msg0 _ ->
            1

        Msg1 _ ->
            2

        _ ->
            3


fixture68 : Chain a -> Chain a
fixture68 x =
    x


fixture69 : Int -> Int
fixture69 x =
    let
        delta =
            69
    in
    (\y -> delta + y) x


fixture70 : Model -> Model
fixture70 m =
    { m | f0 = 70 }


fixture71 : Message -> Int
fixture71 message =
    case message of
        Msg0 _ ->
            1

        Msg1 _ ->
            2

        _ ->
            3


fixture72 : Chain a -> Chain a
fixture72 x =
    x


fixture73 : Int -> Int
fixture73 x =
    let
        delta =
            73
    in
    (\y -> delta + y) x


fixture74 : Model -> Model
fixture74 m =
    { m | f0 = 74 }


fixture75 : Message -> Int
fixture75 message =
    case message of
        Msg0 _ ->
            1

        Msg1 _ ->
            2

        _ ->
            3


fixture76 : Chain a -> Chain a
fixture76 x =
    x


fixture77 : Int -> Int
fixture77 x =
    let
        delta =
            77
    in
    (\y -> delta + y) x


fixture78 : Model -> Model
fixture78 m =
    { m | f0 = 78 }


fixture79 : Message -> Int
fixture79 message =
    case message of
        Msg0 _ ->
            1

        Msg1 _ ->
            2

        _ ->
            3


fixture80 : Chain a -> Chain a
fixture80 x =
    x


fixture81 : Int -> Int
fixture81 x =
    let
        delta =
            81
    in
    (\y -> delta + y) x


fixture82 : Model -> Model
fixture82 m =
    { m | f0 = 82 }


fixture83 : Message -> Int
fixture83 message =
    case message of
        Msg0 _ ->
            1

        Msg1 _ ->
            2

        _ ->
            3


fixture84 : Chain a -> Chain a
fixture84 x =
    x


fixture85 : Int -> Int
fixture85 x =
    let
        delta =
            85
    in
    (\y -> delta + y) x


fixture86 : Model -> Model
fixture86 m =
    { m | f0 = 86 }


fixture87 : Message -> Int
fixture87 message =
    case message of
        Msg0 _ ->
            1

        Msg1 _ ->
            2

        _ ->
            3


fixture88 : Chain a -> Chain a
fixture88 x =
    x


fixture89 : Int -> Int
fixture89 x =
    let
        delta =
            89
    in
    (\y -> delta + y) x


fixture90 : Model -> Model
fixture90 m =
    { m | f0 = 90 }


fixture91 : Message -> Int
fixture91 message =
    case message of
        Msg0 _ ->
            1

        Msg1 _ ->
            2

        _ ->
            3


fixture92 : Chain a -> Chain a
fixture92 x =
    x


fixture93 : Int -> Int
fixture93 x =
    let
        delta =
            93
    in
    (\y -> delta + y) x


fixture94 : Model -> Model
fixture94 m =
    { m | f0 = 94 }


fixture95 : Message -> Int
fixture95 message =
    case message of
        Msg0 _ ->
            1

        Msg1 _ ->
            2

        _ ->
            3


fixture96 : Chain a -> Chain a
fixture96 x =
    x


fixture97 : Int -> Int
fixture97 x =
    let
        delta =
            97
    in
    (\y -> delta + y) x


fixture98 : Model -> Model
fixture98 m =
    { m | f0 = 98 }


fixture99 : Message -> Int
fixture99 message =
    case message of
        Msg0 _ ->
            1

        Msg1 _ ->
            2

        _ ->
            3


fixture100 : Chain a -> Chain a
fixture100 x =
    x


fixture101 : Int -> Int
fixture101 x =
    let
        delta =
            101
    in
    (\y -> delta + y) x


fixture102 : Model -> Model
fixture102 m =
    { m | f0 = 102 }


fixture103 : Message -> Int
fixture103 message =
    case message of
        Msg0 _ ->
            1

        Msg1 _ ->
            2

        _ ->
            3


fixture104 : Chain a -> Chain a
fixture104 x =
    x


fixture105 : Int -> Int
fixture105 x =
    let
        delta =
            105
    in
    (\y -> delta + y) x


fixture106 : Model -> Model
fixture106 m =
    { m | f0 = 106 }


fixture107 : Message -> Int
fixture107 message =
    case message of
        Msg0 _ ->
            1

        Msg1 _ ->
            2

        _ ->
            3


fixture108 : Chain a -> Chain a
fixture108 x =
    x


fixture109 : Int -> Int
fixture109 x =
    let
        delta =
            109
    in
    (\y -> delta + y) x


fixture110 : Model -> Model
fixture110 m =
    { m | f0 = 110 }


fixture111 : Message -> Int
fixture111 message =
    case message of
        Msg0 _ ->
            1

        Msg1 _ ->
            2

        _ ->
            3


fixture112 : Chain a -> Chain a
fixture112 x =
    x


fixture113 : Int -> Int
fixture113 x =
    let
        delta =
            113
    in
    (\y -> delta + y) x


fixture114 : Model -> Model
fixture114 m =
    { m | f0 = 114 }


fixture115 : Message -> Int
fixture115 message =
    case message of
        Msg0 _ ->
            1

        Msg1 _ ->
            2

        _ ->
            3


fixture116 : Chain a -> Chain a
fixture116 x =
    x


fixture117 : Int -> Int
fixture117 x =
    let
        delta =
            117
    in
    (\y -> delta + y) x


fixture118 : Model -> Model
fixture118 m =
    { m | f0 = 118 }


fixture119 : Message -> Int
fixture119 message =
    case message of
        Msg0 _ ->
            1

        Msg1 _ ->
            2

        _ ->
            3


fixture120 : Chain a -> Chain a
fixture120 x =
    x


fixture121 : Int -> Int
fixture121 x =
    let
        delta =
            121
    in
    (\y -> delta + y) x


fixture122 : Model -> Model
fixture122 m =
    { m | f0 = 122 }


fixture123 : Message -> Int
fixture123 message =
    case message of
        Msg0 _ ->
            1

        Msg1 _ ->
            2

        _ ->
            3


fixture124 : Chain a -> Chain a
fixture124 x =
    x


fixture125 : Int -> Int
fixture125 x =
    let
        delta =
            125
    in
    (\y -> delta + y) x


fixture126 : Model -> Model
fixture126 m =
    { m | f0 = 126 }


fixture127 : Message -> Int
fixture127 message =
    case message of
        Msg0 _ ->
            1

        Msg1 _ ->
            2

        _ ->
            3


fixture128 : Chain a -> Chain a
fixture128 x =
    x


fixture129 : Int -> Int
fixture129 x =
    let
        delta =
            129
    in
    (\y -> delta + y) x


fixture130 : Model -> Model
fixture130 m =
    { m | f0 = 130 }


fixture131 : Message -> Int
fixture131 message =
    case message of
        Msg0 _ ->
            1

        Msg1 _ ->
            2

        _ ->
            3


fixture132 : Chain a -> Chain a
fixture132 x =
    x


fixture133 : Int -> Int
fixture133 x =
    let
        delta =
            133
    in
    (\y -> delta + y) x


fixture134 : Model -> Model
fixture134 m =
    { m | f0 = 134 }


fixture135 : Message -> Int
fixture135 message =
    case message of
        Msg0 _ ->
            1

        Msg1 _ ->
            2

        _ ->
            3


fixture136 : Chain a -> Chain a
fixture136 x =
    x


fixture137 : Int -> Int
fixture137 x =
    let
        delta =
            137
    in
    (\y -> delta + y) x


fixture138 : Model -> Model
fixture138 m =
    { m | f0 = 138 }


fixture139 : Message -> Int
fixture139 message =
    case message of
        Msg0 _ ->
            1

        Msg1 _ ->
            2

        _ ->
            3


fixture140 : Chain a -> Chain a
fixture140 x =
    x


fixture141 : Int -> Int
fixture141 x =
    let
        delta =
            141
    in
    (\y -> delta + y) x


fixture142 : Model -> Model
fixture142 m =
    { m | f0 = 142 }


fixture143 : Message -> Int
fixture143 message =
    case message of
        Msg0 _ ->
            1

        Msg1 _ ->
            2

        _ ->
            3


fixture144 : Chain a -> Chain a
fixture144 x =
    x


fixture145 : Int -> Int
fixture145 x =
    let
        delta =
            145
    in
    (\y -> delta + y) x


fixture146 : Model -> Model
fixture146 m =
    { m | f0 = 146 }


fixture147 : Message -> Int
fixture147 message =
    case message of
        Msg0 _ ->
            1

        Msg1 _ ->
            2

        _ ->
            3


fixture148 : Chain a -> Chain a
fixture148 x =
    x


fixture149 : Int -> Int
fixture149 x =
    let
        delta =
            149
    in
    (\y -> delta + y) x


fixture150 : Model -> Model
fixture150 m =
    { m | f0 = 150 }


fixture151 : Message -> Int
fixture151 message =
    case message of
        Msg0 _ ->
            1

        Msg1 _ ->
            2

        _ ->
            3


fixture152 : Chain a -> Chain a
fixture152 x =
    x


fixture153 : Int -> Int
fixture153 x =
    let
        delta =
            153
    in
    (\y -> delta + y) x


fixture154 : Model -> Model
fixture154 m =
    { m | f0 = 154 }


fixture155 : Message -> Int
fixture155 message =
    case message of
        Msg0 _ ->
            1

        Msg1 _ ->
            2

        _ ->
            3


fixture156 : Chain a -> Chain a
fixture156 x =
    x


fixture157 : Int -> Int
fixture157 x =
    let
        delta =
            157
    in
    (\y -> delta + y) x


fixture158 : Model -> Model
fixture158 m =
    { m | f0 = 158 }


fixture159 : Message -> Int
fixture159 message =
    case message of
        Msg0 _ ->
            1

        Msg1 _ ->
            2

        _ ->
            3



-- End fixture
