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


fixture160 : Chain a -> Chain a
fixture160 x =
    x


fixture161 : Int -> Int
fixture161 x =
    let
        delta =
            161
    in
    (\y -> delta + y) x


fixture162 : Model -> Model
fixture162 m =
    { m | f0 = 162 }


fixture163 : Message -> Int
fixture163 message =
    case message of
        Msg0 _ ->
            1

        Msg1 _ ->
            2

        _ ->
            3


fixture164 : Chain a -> Chain a
fixture164 x =
    x


fixture165 : Int -> Int
fixture165 x =
    let
        delta =
            165
    in
    (\y -> delta + y) x


fixture166 : Model -> Model
fixture166 m =
    { m | f0 = 166 }


fixture167 : Message -> Int
fixture167 message =
    case message of
        Msg0 _ ->
            1

        Msg1 _ ->
            2

        _ ->
            3


fixture168 : Chain a -> Chain a
fixture168 x =
    x


fixture169 : Int -> Int
fixture169 x =
    let
        delta =
            169
    in
    (\y -> delta + y) x


fixture170 : Model -> Model
fixture170 m =
    { m | f0 = 170 }


fixture171 : Message -> Int
fixture171 message =
    case message of
        Msg0 _ ->
            1

        Msg1 _ ->
            2

        _ ->
            3


fixture172 : Chain a -> Chain a
fixture172 x =
    x


fixture173 : Int -> Int
fixture173 x =
    let
        delta =
            173
    in
    (\y -> delta + y) x


fixture174 : Model -> Model
fixture174 m =
    { m | f0 = 174 }


fixture175 : Message -> Int
fixture175 message =
    case message of
        Msg0 _ ->
            1

        Msg1 _ ->
            2

        _ ->
            3


fixture176 : Chain a -> Chain a
fixture176 x =
    x


fixture177 : Int -> Int
fixture177 x =
    let
        delta =
            177
    in
    (\y -> delta + y) x


fixture178 : Model -> Model
fixture178 m =
    { m | f0 = 178 }


fixture179 : Message -> Int
fixture179 message =
    case message of
        Msg0 _ ->
            1

        Msg1 _ ->
            2

        _ ->
            3


fixture180 : Chain a -> Chain a
fixture180 x =
    x


fixture181 : Int -> Int
fixture181 x =
    let
        delta =
            181
    in
    (\y -> delta + y) x


fixture182 : Model -> Model
fixture182 m =
    { m | f0 = 182 }


fixture183 : Message -> Int
fixture183 message =
    case message of
        Msg0 _ ->
            1

        Msg1 _ ->
            2

        _ ->
            3


fixture184 : Chain a -> Chain a
fixture184 x =
    x


fixture185 : Int -> Int
fixture185 x =
    let
        delta =
            185
    in
    (\y -> delta + y) x


fixture186 : Model -> Model
fixture186 m =
    { m | f0 = 186 }


fixture187 : Message -> Int
fixture187 message =
    case message of
        Msg0 _ ->
            1

        Msg1 _ ->
            2

        _ ->
            3


fixture188 : Chain a -> Chain a
fixture188 x =
    x


fixture189 : Int -> Int
fixture189 x =
    let
        delta =
            189
    in
    (\y -> delta + y) x


fixture190 : Model -> Model
fixture190 m =
    { m | f0 = 190 }


fixture191 : Message -> Int
fixture191 message =
    case message of
        Msg0 _ ->
            1

        Msg1 _ ->
            2

        _ ->
            3


fixture192 : Chain a -> Chain a
fixture192 x =
    x


fixture193 : Int -> Int
fixture193 x =
    let
        delta =
            193
    in
    (\y -> delta + y) x


fixture194 : Model -> Model
fixture194 m =
    { m | f0 = 194 }


fixture195 : Message -> Int
fixture195 message =
    case message of
        Msg0 _ ->
            1

        Msg1 _ ->
            2

        _ ->
            3


fixture196 : Chain a -> Chain a
fixture196 x =
    x


fixture197 : Int -> Int
fixture197 x =
    let
        delta =
            197
    in
    (\y -> delta + y) x


fixture198 : Model -> Model
fixture198 m =
    { m | f0 = 198 }


fixture199 : Message -> Int
fixture199 message =
    case message of
        Msg0 _ ->
            1

        Msg1 _ ->
            2

        _ ->
            3


fixture200 : Chain a -> Chain a
fixture200 x =
    x


fixture201 : Int -> Int
fixture201 x =
    let
        delta =
            201
    in
    (\y -> delta + y) x


fixture202 : Model -> Model
fixture202 m =
    { m | f0 = 202 }


fixture203 : Message -> Int
fixture203 message =
    case message of
        Msg0 _ ->
            1

        Msg1 _ ->
            2

        _ ->
            3


fixture204 : Chain a -> Chain a
fixture204 x =
    x


fixture205 : Int -> Int
fixture205 x =
    let
        delta =
            205
    in
    (\y -> delta + y) x


fixture206 : Model -> Model
fixture206 m =
    { m | f0 = 206 }


fixture207 : Message -> Int
fixture207 message =
    case message of
        Msg0 _ ->
            1

        Msg1 _ ->
            2

        _ ->
            3


fixture208 : Chain a -> Chain a
fixture208 x =
    x


fixture209 : Int -> Int
fixture209 x =
    let
        delta =
            209
    in
    (\y -> delta + y) x


fixture210 : Model -> Model
fixture210 m =
    { m | f0 = 210 }


fixture211 : Message -> Int
fixture211 message =
    case message of
        Msg0 _ ->
            1

        Msg1 _ ->
            2

        _ ->
            3


fixture212 : Chain a -> Chain a
fixture212 x =
    x


fixture213 : Int -> Int
fixture213 x =
    let
        delta =
            213
    in
    (\y -> delta + y) x


fixture214 : Model -> Model
fixture214 m =
    { m | f0 = 214 }


fixture215 : Message -> Int
fixture215 message =
    case message of
        Msg0 _ ->
            1

        Msg1 _ ->
            2

        _ ->
            3


fixture216 : Chain a -> Chain a
fixture216 x =
    x


fixture217 : Int -> Int
fixture217 x =
    let
        delta =
            217
    in
    (\y -> delta + y) x


fixture218 : Model -> Model
fixture218 m =
    { m | f0 = 218 }


fixture219 : Message -> Int
fixture219 message =
    case message of
        Msg0 _ ->
            1

        Msg1 _ ->
            2

        _ ->
            3


fixture220 : Chain a -> Chain a
fixture220 x =
    x


fixture221 : Int -> Int
fixture221 x =
    let
        delta =
            221
    in
    (\y -> delta + y) x


fixture222 : Model -> Model
fixture222 m =
    { m | f0 = 222 }


fixture223 : Message -> Int
fixture223 message =
    case message of
        Msg0 _ ->
            1

        Msg1 _ ->
            2

        _ ->
            3


fixture224 : Chain a -> Chain a
fixture224 x =
    x


fixture225 : Int -> Int
fixture225 x =
    let
        delta =
            225
    in
    (\y -> delta + y) x


fixture226 : Model -> Model
fixture226 m =
    { m | f0 = 226 }


fixture227 : Message -> Int
fixture227 message =
    case message of
        Msg0 _ ->
            1

        Msg1 _ ->
            2

        _ ->
            3


fixture228 : Chain a -> Chain a
fixture228 x =
    x


fixture229 : Int -> Int
fixture229 x =
    let
        delta =
            229
    in
    (\y -> delta + y) x


fixture230 : Model -> Model
fixture230 m =
    { m | f0 = 230 }


fixture231 : Message -> Int
fixture231 message =
    case message of
        Msg0 _ ->
            1

        Msg1 _ ->
            2

        _ ->
            3


fixture232 : Chain a -> Chain a
fixture232 x =
    x


fixture233 : Int -> Int
fixture233 x =
    let
        delta =
            233
    in
    (\y -> delta + y) x


fixture234 : Model -> Model
fixture234 m =
    { m | f0 = 234 }


fixture235 : Message -> Int
fixture235 message =
    case message of
        Msg0 _ ->
            1

        Msg1 _ ->
            2

        _ ->
            3


fixture236 : Chain a -> Chain a
fixture236 x =
    x


fixture237 : Int -> Int
fixture237 x =
    let
        delta =
            237
    in
    (\y -> delta + y) x


fixture238 : Model -> Model
fixture238 m =
    { m | f0 = 238 }


fixture239 : Message -> Int
fixture239 message =
    case message of
        Msg0 _ ->
            1

        Msg1 _ ->
            2

        _ ->
            3


fixture240 : Chain a -> Chain a
fixture240 x =
    x


fixture241 : Int -> Int
fixture241 x =
    let
        delta =
            241
    in
    (\y -> delta + y) x


fixture242 : Model -> Model
fixture242 m =
    { m | f0 = 242 }


fixture243 : Message -> Int
fixture243 message =
    case message of
        Msg0 _ ->
            1

        Msg1 _ ->
            2

        _ ->
            3


fixture244 : Chain a -> Chain a
fixture244 x =
    x


fixture245 : Int -> Int
fixture245 x =
    let
        delta =
            245
    in
    (\y -> delta + y) x


fixture246 : Model -> Model
fixture246 m =
    { m | f0 = 246 }


fixture247 : Message -> Int
fixture247 message =
    case message of
        Msg0 _ ->
            1

        Msg1 _ ->
            2

        _ ->
            3


fixture248 : Chain a -> Chain a
fixture248 x =
    x


fixture249 : Int -> Int
fixture249 x =
    let
        delta =
            249
    in
    (\y -> delta + y) x


fixture250 : Model -> Model
fixture250 m =
    { m | f0 = 250 }


fixture251 : Message -> Int
fixture251 message =
    case message of
        Msg0 _ ->
            1

        Msg1 _ ->
            2

        _ ->
            3


fixture252 : Chain a -> Chain a
fixture252 x =
    x


fixture253 : Int -> Int
fixture253 x =
    let
        delta =
            253
    in
    (\y -> delta + y) x


fixture254 : Model -> Model
fixture254 m =
    { m | f0 = 254 }


fixture255 : Message -> Int
fixture255 message =
    case message of
        Msg0 _ ->
            1

        Msg1 _ ->
            2

        _ ->
            3


fixture256 : Chain a -> Chain a
fixture256 x =
    x


fixture257 : Int -> Int
fixture257 x =
    let
        delta =
            257
    in
    (\y -> delta + y) x


fixture258 : Model -> Model
fixture258 m =
    { m | f0 = 258 }


fixture259 : Message -> Int
fixture259 message =
    case message of
        Msg0 _ ->
            1

        Msg1 _ ->
            2

        _ ->
            3


fixture260 : Chain a -> Chain a
fixture260 x =
    x


fixture261 : Int -> Int
fixture261 x =
    let
        delta =
            261
    in
    (\y -> delta + y) x


fixture262 : Model -> Model
fixture262 m =
    { m | f0 = 262 }


fixture263 : Message -> Int
fixture263 message =
    case message of
        Msg0 _ ->
            1

        Msg1 _ ->
            2

        _ ->
            3


fixture264 : Chain a -> Chain a
fixture264 x =
    x


fixture265 : Int -> Int
fixture265 x =
    let
        delta =
            265
    in
    (\y -> delta + y) x


fixture266 : Model -> Model
fixture266 m =
    { m | f0 = 266 }


fixture267 : Message -> Int
fixture267 message =
    case message of
        Msg0 _ ->
            1

        Msg1 _ ->
            2

        _ ->
            3


fixture268 : Chain a -> Chain a
fixture268 x =
    x


fixture269 : Int -> Int
fixture269 x =
    let
        delta =
            269
    in
    (\y -> delta + y) x


fixture270 : Model -> Model
fixture270 m =
    { m | f0 = 270 }


fixture271 : Message -> Int
fixture271 message =
    case message of
        Msg0 _ ->
            1

        Msg1 _ ->
            2

        _ ->
            3


fixture272 : Chain a -> Chain a
fixture272 x =
    x


fixture273 : Int -> Int
fixture273 x =
    let
        delta =
            273
    in
    (\y -> delta + y) x


fixture274 : Model -> Model
fixture274 m =
    { m | f0 = 274 }


fixture275 : Message -> Int
fixture275 message =
    case message of
        Msg0 _ ->
            1

        Msg1 _ ->
            2

        _ ->
            3


fixture276 : Chain a -> Chain a
fixture276 x =
    x


fixture277 : Int -> Int
fixture277 x =
    let
        delta =
            277
    in
    (\y -> delta + y) x


fixture278 : Model -> Model
fixture278 m =
    { m | f0 = 278 }


fixture279 : Message -> Int
fixture279 message =
    case message of
        Msg0 _ ->
            1

        Msg1 _ ->
            2

        _ ->
            3


fixture280 : Chain a -> Chain a
fixture280 x =
    x


fixture281 : Int -> Int
fixture281 x =
    let
        delta =
            281
    in
    (\y -> delta + y) x


fixture282 : Model -> Model
fixture282 m =
    { m | f0 = 282 }


fixture283 : Message -> Int
fixture283 message =
    case message of
        Msg0 _ ->
            1

        Msg1 _ ->
            2

        _ ->
            3


fixture284 : Chain a -> Chain a
fixture284 x =
    x


fixture285 : Int -> Int
fixture285 x =
    let
        delta =
            285
    in
    (\y -> delta + y) x


fixture286 : Model -> Model
fixture286 m =
    { m | f0 = 286 }


fixture287 : Message -> Int
fixture287 message =
    case message of
        Msg0 _ ->
            1

        Msg1 _ ->
            2

        _ ->
            3


fixture288 : Chain a -> Chain a
fixture288 x =
    x


fixture289 : Int -> Int
fixture289 x =
    let
        delta =
            289
    in
    (\y -> delta + y) x


fixture290 : Model -> Model
fixture290 m =
    { m | f0 = 290 }


fixture291 : Message -> Int
fixture291 message =
    case message of
        Msg0 _ ->
            1

        Msg1 _ ->
            2

        _ ->
            3


fixture292 : Chain a -> Chain a
fixture292 x =
    x


fixture293 : Int -> Int
fixture293 x =
    let
        delta =
            293
    in
    (\y -> delta + y) x


fixture294 : Model -> Model
fixture294 m =
    { m | f0 = 294 }


fixture295 : Message -> Int
fixture295 message =
    case message of
        Msg0 _ ->
            1

        Msg1 _ ->
            2

        _ ->
            3


fixture296 : Chain a -> Chain a
fixture296 x =
    x


fixture297 : Int -> Int
fixture297 x =
    let
        delta =
            297
    in
    (\y -> delta + y) x


fixture298 : Model -> Model
fixture298 m =
    { m | f0 = 298 }


fixture299 : Message -> Int
fixture299 message =
    case message of
        Msg0 _ ->
            1

        Msg1 _ ->
            2

        _ ->
            3


fixture300 : Chain a -> Chain a
fixture300 x =
    x


fixture301 : Int -> Int
fixture301 x =
    let
        delta =
            301
    in
    (\y -> delta + y) x


fixture302 : Model -> Model
fixture302 m =
    { m | f0 = 302 }


fixture303 : Message -> Int
fixture303 message =
    case message of
        Msg0 _ ->
            1

        Msg1 _ ->
            2

        _ ->
            3


fixture304 : Chain a -> Chain a
fixture304 x =
    x


fixture305 : Int -> Int
fixture305 x =
    let
        delta =
            305
    in
    (\y -> delta + y) x


fixture306 : Model -> Model
fixture306 m =
    { m | f0 = 306 }


fixture307 : Message -> Int
fixture307 message =
    case message of
        Msg0 _ ->
            1

        Msg1 _ ->
            2

        _ ->
            3


fixture308 : Chain a -> Chain a
fixture308 x =
    x


fixture309 : Int -> Int
fixture309 x =
    let
        delta =
            309
    in
    (\y -> delta + y) x


fixture310 : Model -> Model
fixture310 m =
    { m | f0 = 310 }


fixture311 : Message -> Int
fixture311 message =
    case message of
        Msg0 _ ->
            1

        Msg1 _ ->
            2

        _ ->
            3


fixture312 : Chain a -> Chain a
fixture312 x =
    x


fixture313 : Int -> Int
fixture313 x =
    let
        delta =
            313
    in
    (\y -> delta + y) x


fixture314 : Model -> Model
fixture314 m =
    { m | f0 = 314 }


fixture315 : Message -> Int
fixture315 message =
    case message of
        Msg0 _ ->
            1

        Msg1 _ ->
            2

        _ ->
            3


fixture316 : Chain a -> Chain a
fixture316 x =
    x


fixture317 : Int -> Int
fixture317 x =
    let
        delta =
            317
    in
    (\y -> delta + y) x


fixture318 : Model -> Model
fixture318 m =
    { m | f0 = 318 }


fixture319 : Message -> Int
fixture319 message =
    case message of
        Msg0 _ ->
            1

        Msg1 _ ->
            2

        _ ->
            3


fixture320 : Chain a -> Chain a
fixture320 x =
    x


fixture321 : Int -> Int
fixture321 x =
    let
        delta =
            321
    in
    (\y -> delta + y) x


fixture322 : Model -> Model
fixture322 m =
    { m | f0 = 322 }


fixture323 : Message -> Int
fixture323 message =
    case message of
        Msg0 _ ->
            1

        Msg1 _ ->
            2

        _ ->
            3


fixture324 : Chain a -> Chain a
fixture324 x =
    x


fixture325 : Int -> Int
fixture325 x =
    let
        delta =
            325
    in
    (\y -> delta + y) x


fixture326 : Model -> Model
fixture326 m =
    { m | f0 = 326 }


fixture327 : Message -> Int
fixture327 message =
    case message of
        Msg0 _ ->
            1

        Msg1 _ ->
            2

        _ ->
            3


fixture328 : Chain a -> Chain a
fixture328 x =
    x


fixture329 : Int -> Int
fixture329 x =
    let
        delta =
            329
    in
    (\y -> delta + y) x


fixture330 : Model -> Model
fixture330 m =
    { m | f0 = 330 }


fixture331 : Message -> Int
fixture331 message =
    case message of
        Msg0 _ ->
            1

        Msg1 _ ->
            2

        _ ->
            3


fixture332 : Chain a -> Chain a
fixture332 x =
    x


fixture333 : Int -> Int
fixture333 x =
    let
        delta =
            333
    in
    (\y -> delta + y) x


fixture334 : Model -> Model
fixture334 m =
    { m | f0 = 334 }


fixture335 : Message -> Int
fixture335 message =
    case message of
        Msg0 _ ->
            1

        Msg1 _ ->
            2

        _ ->
            3


fixture336 : Chain a -> Chain a
fixture336 x =
    x


fixture337 : Int -> Int
fixture337 x =
    let
        delta =
            337
    in
    (\y -> delta + y) x


fixture338 : Model -> Model
fixture338 m =
    { m | f0 = 338 }


fixture339 : Message -> Int
fixture339 message =
    case message of
        Msg0 _ ->
            1

        Msg1 _ ->
            2

        _ ->
            3


fixture340 : Chain a -> Chain a
fixture340 x =
    x


fixture341 : Int -> Int
fixture341 x =
    let
        delta =
            341
    in
    (\y -> delta + y) x


fixture342 : Model -> Model
fixture342 m =
    { m | f0 = 342 }


fixture343 : Message -> Int
fixture343 message =
    case message of
        Msg0 _ ->
            1

        Msg1 _ ->
            2

        _ ->
            3


fixture344 : Chain a -> Chain a
fixture344 x =
    x


fixture345 : Int -> Int
fixture345 x =
    let
        delta =
            345
    in
    (\y -> delta + y) x


fixture346 : Model -> Model
fixture346 m =
    { m | f0 = 346 }


fixture347 : Message -> Int
fixture347 message =
    case message of
        Msg0 _ ->
            1

        Msg1 _ ->
            2

        _ ->
            3


fixture348 : Chain a -> Chain a
fixture348 x =
    x


fixture349 : Int -> Int
fixture349 x =
    let
        delta =
            349
    in
    (\y -> delta + y) x


fixture350 : Model -> Model
fixture350 m =
    { m | f0 = 350 }


fixture351 : Message -> Int
fixture351 message =
    case message of
        Msg0 _ ->
            1

        Msg1 _ ->
            2

        _ ->
            3


fixture352 : Chain a -> Chain a
fixture352 x =
    x


fixture353 : Int -> Int
fixture353 x =
    let
        delta =
            353
    in
    (\y -> delta + y) x


fixture354 : Model -> Model
fixture354 m =
    { m | f0 = 354 }


fixture355 : Message -> Int
fixture355 message =
    case message of
        Msg0 _ ->
            1

        Msg1 _ ->
            2

        _ ->
            3


fixture356 : Chain a -> Chain a
fixture356 x =
    x


fixture357 : Int -> Int
fixture357 x =
    let
        delta =
            357
    in
    (\y -> delta + y) x


fixture358 : Model -> Model
fixture358 m =
    { m | f0 = 358 }


fixture359 : Message -> Int
fixture359 message =
    case message of
        Msg0 _ ->
            1

        Msg1 _ ->
            2

        _ ->
            3


fixture360 : Chain a -> Chain a
fixture360 x =
    x


fixture361 : Int -> Int
fixture361 x =
    let
        delta =
            361
    in
    (\y -> delta + y) x


fixture362 : Model -> Model
fixture362 m =
    { m | f0 = 362 }


fixture363 : Message -> Int
fixture363 message =
    case message of
        Msg0 _ ->
            1

        Msg1 _ ->
            2

        _ ->
            3


fixture364 : Chain a -> Chain a
fixture364 x =
    x


fixture365 : Int -> Int
fixture365 x =
    let
        delta =
            365
    in
    (\y -> delta + y) x


fixture366 : Model -> Model
fixture366 m =
    { m | f0 = 366 }


fixture367 : Message -> Int
fixture367 message =
    case message of
        Msg0 _ ->
            1

        Msg1 _ ->
            2

        _ ->
            3


fixture368 : Chain a -> Chain a
fixture368 x =
    x


fixture369 : Int -> Int
fixture369 x =
    let
        delta =
            369
    in
    (\y -> delta + y) x


fixture370 : Model -> Model
fixture370 m =
    { m | f0 = 370 }


fixture371 : Message -> Int
fixture371 message =
    case message of
        Msg0 _ ->
            1

        Msg1 _ ->
            2

        _ ->
            3


fixture372 : Chain a -> Chain a
fixture372 x =
    x


fixture373 : Int -> Int
fixture373 x =
    let
        delta =
            373
    in
    (\y -> delta + y) x


fixture374 : Model -> Model
fixture374 m =
    { m | f0 = 374 }


fixture375 : Message -> Int
fixture375 message =
    case message of
        Msg0 _ ->
            1

        Msg1 _ ->
            2

        _ ->
            3


fixture376 : Chain a -> Chain a
fixture376 x =
    x


fixture377 : Int -> Int
fixture377 x =
    let
        delta =
            377
    in
    (\y -> delta + y) x


fixture378 : Model -> Model
fixture378 m =
    { m | f0 = 378 }


fixture379 : Message -> Int
fixture379 message =
    case message of
        Msg0 _ ->
            1

        Msg1 _ ->
            2

        _ ->
            3


fixture380 : Chain a -> Chain a
fixture380 x =
    x


fixture381 : Int -> Int
fixture381 x =
    let
        delta =
            381
    in
    (\y -> delta + y) x


fixture382 : Model -> Model
fixture382 m =
    { m | f0 = 382 }


fixture383 : Message -> Int
fixture383 message =
    case message of
        Msg0 _ ->
            1

        Msg1 _ ->
            2

        _ ->
            3


fixture384 : Chain a -> Chain a
fixture384 x =
    x


fixture385 : Int -> Int
fixture385 x =
    let
        delta =
            385
    in
    (\y -> delta + y) x


fixture386 : Model -> Model
fixture386 m =
    { m | f0 = 386 }


fixture387 : Message -> Int
fixture387 message =
    case message of
        Msg0 _ ->
            1

        Msg1 _ ->
            2

        _ ->
            3


fixture388 : Chain a -> Chain a
fixture388 x =
    x


fixture389 : Int -> Int
fixture389 x =
    let
        delta =
            389
    in
    (\y -> delta + y) x


fixture390 : Model -> Model
fixture390 m =
    { m | f0 = 390 }


fixture391 : Message -> Int
fixture391 message =
    case message of
        Msg0 _ ->
            1

        Msg1 _ ->
            2

        _ ->
            3


fixture392 : Chain a -> Chain a
fixture392 x =
    x


fixture393 : Int -> Int
fixture393 x =
    let
        delta =
            393
    in
    (\y -> delta + y) x


fixture394 : Model -> Model
fixture394 m =
    { m | f0 = 394 }


fixture395 : Message -> Int
fixture395 message =
    case message of
        Msg0 _ ->
            1

        Msg1 _ ->
            2

        _ ->
            3


fixture396 : Chain a -> Chain a
fixture396 x =
    x


fixture397 : Int -> Int
fixture397 x =
    let
        delta =
            397
    in
    (\y -> delta + y) x


fixture398 : Model -> Model
fixture398 m =
    { m | f0 = 398 }


fixture399 : Message -> Int
fixture399 message =
    case message of
        Msg0 _ ->
            1

        Msg1 _ ->
            2

        _ ->
            3


fixture400 : Chain a -> Chain a
fixture400 x =
    x


fixture401 : Int -> Int
fixture401 x =
    let
        delta =
            401
    in
    (\y -> delta + y) x


fixture402 : Model -> Model
fixture402 m =
    { m | f0 = 402 }


fixture403 : Message -> Int
fixture403 message =
    case message of
        Msg0 _ ->
            1

        Msg1 _ ->
            2

        _ ->
            3


fixture404 : Chain a -> Chain a
fixture404 x =
    x


fixture405 : Int -> Int
fixture405 x =
    let
        delta =
            405
    in
    (\y -> delta + y) x


fixture406 : Model -> Model
fixture406 m =
    { m | f0 = 406 }


fixture407 : Message -> Int
fixture407 message =
    case message of
        Msg0 _ ->
            1

        Msg1 _ ->
            2

        _ ->
            3


fixture408 : Chain a -> Chain a
fixture408 x =
    x


fixture409 : Int -> Int
fixture409 x =
    let
        delta =
            409
    in
    (\y -> delta + y) x


fixture410 : Model -> Model
fixture410 m =
    { m | f0 = 410 }


fixture411 : Message -> Int
fixture411 message =
    case message of
        Msg0 _ ->
            1

        Msg1 _ ->
            2

        _ ->
            3


fixture412 : Chain a -> Chain a
fixture412 x =
    x


fixture413 : Int -> Int
fixture413 x =
    let
        delta =
            413
    in
    (\y -> delta + y) x


fixture414 : Model -> Model
fixture414 m =
    { m | f0 = 414 }


fixture415 : Message -> Int
fixture415 message =
    case message of
        Msg0 _ ->
            1

        Msg1 _ ->
            2

        _ ->
            3


fixture416 : Chain a -> Chain a
fixture416 x =
    x


fixture417 : Int -> Int
fixture417 x =
    let
        delta =
            417
    in
    (\y -> delta + y) x


fixture418 : Model -> Model
fixture418 m =
    { m | f0 = 418 }


fixture419 : Message -> Int
fixture419 message =
    case message of
        Msg0 _ ->
            1

        Msg1 _ ->
            2

        _ ->
            3


fixture420 : Chain a -> Chain a
fixture420 x =
    x


fixture421 : Int -> Int
fixture421 x =
    let
        delta =
            421
    in
    (\y -> delta + y) x


fixture422 : Model -> Model
fixture422 m =
    { m | f0 = 422 }


fixture423 : Message -> Int
fixture423 message =
    case message of
        Msg0 _ ->
            1

        Msg1 _ ->
            2

        _ ->
            3


fixture424 : Chain a -> Chain a
fixture424 x =
    x


fixture425 : Int -> Int
fixture425 x =
    let
        delta =
            425
    in
    (\y -> delta + y) x


fixture426 : Model -> Model
fixture426 m =
    { m | f0 = 426 }


fixture427 : Message -> Int
fixture427 message =
    case message of
        Msg0 _ ->
            1

        Msg1 _ ->
            2

        _ ->
            3


fixture428 : Chain a -> Chain a
fixture428 x =
    x


fixture429 : Int -> Int
fixture429 x =
    let
        delta =
            429
    in
    (\y -> delta + y) x


fixture430 : Model -> Model
fixture430 m =
    { m | f0 = 430 }


fixture431 : Message -> Int
fixture431 message =
    case message of
        Msg0 _ ->
            1

        Msg1 _ ->
            2

        _ ->
            3


fixture432 : Chain a -> Chain a
fixture432 x =
    x


fixture433 : Int -> Int
fixture433 x =
    let
        delta =
            433
    in
    (\y -> delta + y) x


fixture434 : Model -> Model
fixture434 m =
    { m | f0 = 434 }


fixture435 : Message -> Int
fixture435 message =
    case message of
        Msg0 _ ->
            1

        Msg1 _ ->
            2

        _ ->
            3


fixture436 : Chain a -> Chain a
fixture436 x =
    x


fixture437 : Int -> Int
fixture437 x =
    let
        delta =
            437
    in
    (\y -> delta + y) x


fixture438 : Model -> Model
fixture438 m =
    { m | f0 = 438 }


fixture439 : Message -> Int
fixture439 message =
    case message of
        Msg0 _ ->
            1

        Msg1 _ ->
            2

        _ ->
            3


fixture440 : Chain a -> Chain a
fixture440 x =
    x


fixture441 : Int -> Int
fixture441 x =
    let
        delta =
            441
    in
    (\y -> delta + y) x


fixture442 : Model -> Model
fixture442 m =
    { m | f0 = 442 }


fixture443 : Message -> Int
fixture443 message =
    case message of
        Msg0 _ ->
            1

        Msg1 _ ->
            2

        _ ->
            3


fixture444 : Chain a -> Chain a
fixture444 x =
    x


fixture445 : Int -> Int
fixture445 x =
    let
        delta =
            445
    in
    (\y -> delta + y) x


fixture446 : Model -> Model
fixture446 m =
    { m | f0 = 446 }


fixture447 : Message -> Int
fixture447 message =
    case message of
        Msg0 _ ->
            1

        Msg1 _ ->
            2

        _ ->
            3


fixture448 : Chain a -> Chain a
fixture448 x =
    x


fixture449 : Int -> Int
fixture449 x =
    let
        delta =
            449
    in
    (\y -> delta + y) x


fixture450 : Model -> Model
fixture450 m =
    { m | f0 = 450 }


fixture451 : Message -> Int
fixture451 message =
    case message of
        Msg0 _ ->
            1

        Msg1 _ ->
            2

        _ ->
            3


fixture452 : Chain a -> Chain a
fixture452 x =
    x


fixture453 : Int -> Int
fixture453 x =
    let
        delta =
            453
    in
    (\y -> delta + y) x


fixture454 : Model -> Model
fixture454 m =
    { m | f0 = 454 }


fixture455 : Message -> Int
fixture455 message =
    case message of
        Msg0 _ ->
            1

        Msg1 _ ->
            2

        _ ->
            3


fixture456 : Chain a -> Chain a
fixture456 x =
    x


fixture457 : Int -> Int
fixture457 x =
    let
        delta =
            457
    in
    (\y -> delta + y) x


fixture458 : Model -> Model
fixture458 m =
    { m | f0 = 458 }


fixture459 : Message -> Int
fixture459 message =
    case message of
        Msg0 _ ->
            1

        Msg1 _ ->
            2

        _ ->
            3


fixture460 : Chain a -> Chain a
fixture460 x =
    x


fixture461 : Int -> Int
fixture461 x =
    let
        delta =
            461
    in
    (\y -> delta + y) x


fixture462 : Model -> Model
fixture462 m =
    { m | f0 = 462 }


fixture463 : Message -> Int
fixture463 message =
    case message of
        Msg0 _ ->
            1

        Msg1 _ ->
            2

        _ ->
            3


fixture464 : Chain a -> Chain a
fixture464 x =
    x


fixture465 : Int -> Int
fixture465 x =
    let
        delta =
            465
    in
    (\y -> delta + y) x


fixture466 : Model -> Model
fixture466 m =
    { m | f0 = 466 }


fixture467 : Message -> Int
fixture467 message =
    case message of
        Msg0 _ ->
            1

        Msg1 _ ->
            2

        _ ->
            3


fixture468 : Chain a -> Chain a
fixture468 x =
    x


fixture469 : Int -> Int
fixture469 x =
    let
        delta =
            469
    in
    (\y -> delta + y) x


fixture470 : Model -> Model
fixture470 m =
    { m | f0 = 470 }


fixture471 : Message -> Int
fixture471 message =
    case message of
        Msg0 _ ->
            1

        Msg1 _ ->
            2

        _ ->
            3


fixture472 : Chain a -> Chain a
fixture472 x =
    x


fixture473 : Int -> Int
fixture473 x =
    let
        delta =
            473
    in
    (\y -> delta + y) x


fixture474 : Model -> Model
fixture474 m =
    { m | f0 = 474 }


fixture475 : Message -> Int
fixture475 message =
    case message of
        Msg0 _ ->
            1

        Msg1 _ ->
            2

        _ ->
            3


fixture476 : Chain a -> Chain a
fixture476 x =
    x


fixture477 : Int -> Int
fixture477 x =
    let
        delta =
            477
    in
    (\y -> delta + y) x


fixture478 : Model -> Model
fixture478 m =
    { m | f0 = 478 }


fixture479 : Message -> Int
fixture479 message =
    case message of
        Msg0 _ ->
            1

        Msg1 _ ->
            2

        _ ->
            3


fixture480 : Chain a -> Chain a
fixture480 x =
    x


fixture481 : Int -> Int
fixture481 x =
    let
        delta =
            481
    in
    (\y -> delta + y) x


fixture482 : Model -> Model
fixture482 m =
    { m | f0 = 482 }


fixture483 : Message -> Int
fixture483 message =
    case message of
        Msg0 _ ->
            1

        Msg1 _ ->
            2

        _ ->
            3


fixture484 : Chain a -> Chain a
fixture484 x =
    x


fixture485 : Int -> Int
fixture485 x =
    let
        delta =
            485
    in
    (\y -> delta + y) x


fixture486 : Model -> Model
fixture486 m =
    { m | f0 = 486 }


fixture487 : Message -> Int
fixture487 message =
    case message of
        Msg0 _ ->
            1

        Msg1 _ ->
            2

        _ ->
            3


fixture488 : Chain a -> Chain a
fixture488 x =
    x


fixture489 : Int -> Int
fixture489 x =
    let
        delta =
            489
    in
    (\y -> delta + y) x


fixture490 : Model -> Model
fixture490 m =
    { m | f0 = 490 }


fixture491 : Message -> Int
fixture491 message =
    case message of
        Msg0 _ ->
            1

        Msg1 _ ->
            2

        _ ->
            3


fixture492 : Chain a -> Chain a
fixture492 x =
    x


fixture493 : Int -> Int
fixture493 x =
    let
        delta =
            493
    in
    (\y -> delta + y) x


fixture494 : Model -> Model
fixture494 m =
    { m | f0 = 494 }


fixture495 : Message -> Int
fixture495 message =
    case message of
        Msg0 _ ->
            1

        Msg1 _ ->
            2

        _ ->
            3


fixture496 : Chain a -> Chain a
fixture496 x =
    x


fixture497 : Int -> Int
fixture497 x =
    let
        delta =
            497
    in
    (\y -> delta + y) x


fixture498 : Model -> Model
fixture498 m =
    { m | f0 = 498 }


fixture499 : Message -> Int
fixture499 message =
    case message of
        Msg0 _ ->
            1

        Msg1 _ ->
            2

        _ ->
            3


fixture500 : Chain a -> Chain a
fixture500 x =
    x


fixture501 : Int -> Int
fixture501 x =
    let
        delta =
            501
    in
    (\y -> delta + y) x


fixture502 : Model -> Model
fixture502 m =
    { m | f0 = 502 }


fixture503 : Message -> Int
fixture503 message =
    case message of
        Msg0 _ ->
            1

        Msg1 _ ->
            2

        _ ->
            3


fixture504 : Chain a -> Chain a
fixture504 x =
    x


fixture505 : Int -> Int
fixture505 x =
    let
        delta =
            505
    in
    (\y -> delta + y) x


fixture506 : Model -> Model
fixture506 m =
    { m | f0 = 506 }


fixture507 : Message -> Int
fixture507 message =
    case message of
        Msg0 _ ->
            1

        Msg1 _ ->
            2

        _ ->
            3


fixture508 : Chain a -> Chain a
fixture508 x =
    x


fixture509 : Int -> Int
fixture509 x =
    let
        delta =
            509
    in
    (\y -> delta + y) x


fixture510 : Model -> Model
fixture510 m =
    { m | f0 = 510 }


fixture511 : Message -> Int
fixture511 message =
    case message of
        Msg0 _ ->
            1

        Msg1 _ ->
            2

        _ ->
            3


fixture512 : Chain a -> Chain a
fixture512 x =
    x


fixture513 : Int -> Int
fixture513 x =
    let
        delta =
            513
    in
    (\y -> delta + y) x


fixture514 : Model -> Model
fixture514 m =
    { m | f0 = 514 }


fixture515 : Message -> Int
fixture515 message =
    case message of
        Msg0 _ ->
            1

        Msg1 _ ->
            2

        _ ->
            3


fixture516 : Chain a -> Chain a
fixture516 x =
    x


fixture517 : Int -> Int
fixture517 x =
    let
        delta =
            517
    in
    (\y -> delta + y) x


fixture518 : Model -> Model
fixture518 m =
    { m | f0 = 518 }


fixture519 : Message -> Int
fixture519 message =
    case message of
        Msg0 _ ->
            1

        Msg1 _ ->
            2

        _ ->
            3


fixture520 : Chain a -> Chain a
fixture520 x =
    x


fixture521 : Int -> Int
fixture521 x =
    let
        delta =
            521
    in
    (\y -> delta + y) x


fixture522 : Model -> Model
fixture522 m =
    { m | f0 = 522 }


fixture523 : Message -> Int
fixture523 message =
    case message of
        Msg0 _ ->
            1

        Msg1 _ ->
            2

        _ ->
            3


fixture524 : Chain a -> Chain a
fixture524 x =
    x


fixture525 : Int -> Int
fixture525 x =
    let
        delta =
            525
    in
    (\y -> delta + y) x


fixture526 : Model -> Model
fixture526 m =
    { m | f0 = 526 }


fixture527 : Message -> Int
fixture527 message =
    case message of
        Msg0 _ ->
            1

        Msg1 _ ->
            2

        _ ->
            3


fixture528 : Chain a -> Chain a
fixture528 x =
    x


fixture529 : Int -> Int
fixture529 x =
    let
        delta =
            529
    in
    (\y -> delta + y) x


fixture530 : Model -> Model
fixture530 m =
    { m | f0 = 530 }


fixture531 : Message -> Int
fixture531 message =
    case message of
        Msg0 _ ->
            1

        Msg1 _ ->
            2

        _ ->
            3


fixture532 : Chain a -> Chain a
fixture532 x =
    x


fixture533 : Int -> Int
fixture533 x =
    let
        delta =
            533
    in
    (\y -> delta + y) x


fixture534 : Model -> Model
fixture534 m =
    { m | f0 = 534 }


fixture535 : Message -> Int
fixture535 message =
    case message of
        Msg0 _ ->
            1

        Msg1 _ ->
            2

        _ ->
            3


fixture536 : Chain a -> Chain a
fixture536 x =
    x


fixture537 : Int -> Int
fixture537 x =
    let
        delta =
            537
    in
    (\y -> delta + y) x


fixture538 : Model -> Model
fixture538 m =
    { m | f0 = 538 }


fixture539 : Message -> Int
fixture539 message =
    case message of
        Msg0 _ ->
            1

        Msg1 _ ->
            2

        _ ->
            3


fixture540 : Chain a -> Chain a
fixture540 x =
    x


fixture541 : Int -> Int
fixture541 x =
    let
        delta =
            541
    in
    (\y -> delta + y) x


fixture542 : Model -> Model
fixture542 m =
    { m | f0 = 542 }


fixture543 : Message -> Int
fixture543 message =
    case message of
        Msg0 _ ->
            1

        Msg1 _ ->
            2

        _ ->
            3


fixture544 : Chain a -> Chain a
fixture544 x =
    x


fixture545 : Int -> Int
fixture545 x =
    let
        delta =
            545
    in
    (\y -> delta + y) x


fixture546 : Model -> Model
fixture546 m =
    { m | f0 = 546 }


fixture547 : Message -> Int
fixture547 message =
    case message of
        Msg0 _ ->
            1

        Msg1 _ ->
            2

        _ ->
            3


fixture548 : Chain a -> Chain a
fixture548 x =
    x


fixture549 : Int -> Int
fixture549 x =
    let
        delta =
            549
    in
    (\y -> delta + y) x


fixture550 : Model -> Model
fixture550 m =
    { m | f0 = 550 }


fixture551 : Message -> Int
fixture551 message =
    case message of
        Msg0 _ ->
            1

        Msg1 _ ->
            2

        _ ->
            3


fixture552 : Chain a -> Chain a
fixture552 x =
    x


fixture553 : Int -> Int
fixture553 x =
    let
        delta =
            553
    in
    (\y -> delta + y) x


fixture554 : Model -> Model
fixture554 m =
    { m | f0 = 554 }


fixture555 : Message -> Int
fixture555 message =
    case message of
        Msg0 _ ->
            1

        Msg1 _ ->
            2

        _ ->
            3


fixture556 : Chain a -> Chain a
fixture556 x =
    x


fixture557 : Int -> Int
fixture557 x =
    let
        delta =
            557
    in
    (\y -> delta + y) x


fixture558 : Model -> Model
fixture558 m =
    { m | f0 = 558 }


fixture559 : Message -> Int
fixture559 message =
    case message of
        Msg0 _ ->
            1

        Msg1 _ ->
            2

        _ ->
            3


fixture560 : Chain a -> Chain a
fixture560 x =
    x


fixture561 : Int -> Int
fixture561 x =
    let
        delta =
            561
    in
    (\y -> delta + y) x


fixture562 : Model -> Model
fixture562 m =
    { m | f0 = 562 }


fixture563 : Message -> Int
fixture563 message =
    case message of
        Msg0 _ ->
            1

        Msg1 _ ->
            2

        _ ->
            3


fixture564 : Chain a -> Chain a
fixture564 x =
    x


fixture565 : Int -> Int
fixture565 x =
    let
        delta =
            565
    in
    (\y -> delta + y) x


fixture566 : Model -> Model
fixture566 m =
    { m | f0 = 566 }


fixture567 : Message -> Int
fixture567 message =
    case message of
        Msg0 _ ->
            1

        Msg1 _ ->
            2

        _ ->
            3


fixture568 : Chain a -> Chain a
fixture568 x =
    x


fixture569 : Int -> Int
fixture569 x =
    let
        delta =
            569
    in
    (\y -> delta + y) x


fixture570 : Model -> Model
fixture570 m =
    { m | f0 = 570 }


fixture571 : Message -> Int
fixture571 message =
    case message of
        Msg0 _ ->
            1

        Msg1 _ ->
            2

        _ ->
            3


fixture572 : Chain a -> Chain a
fixture572 x =
    x


fixture573 : Int -> Int
fixture573 x =
    let
        delta =
            573
    in
    (\y -> delta + y) x


fixture574 : Model -> Model
fixture574 m =
    { m | f0 = 574 }


fixture575 : Message -> Int
fixture575 message =
    case message of
        Msg0 _ ->
            1

        Msg1 _ ->
            2

        _ ->
            3


fixture576 : Chain a -> Chain a
fixture576 x =
    x


fixture577 : Int -> Int
fixture577 x =
    let
        delta =
            577
    in
    (\y -> delta + y) x


fixture578 : Model -> Model
fixture578 m =
    { m | f0 = 578 }


fixture579 : Message -> Int
fixture579 message =
    case message of
        Msg0 _ ->
            1

        Msg1 _ ->
            2

        _ ->
            3


fixture580 : Chain a -> Chain a
fixture580 x =
    x


fixture581 : Int -> Int
fixture581 x =
    let
        delta =
            581
    in
    (\y -> delta + y) x


fixture582 : Model -> Model
fixture582 m =
    { m | f0 = 582 }


fixture583 : Message -> Int
fixture583 message =
    case message of
        Msg0 _ ->
            1

        Msg1 _ ->
            2

        _ ->
            3


fixture584 : Chain a -> Chain a
fixture584 x =
    x


fixture585 : Int -> Int
fixture585 x =
    let
        delta =
            585
    in
    (\y -> delta + y) x


fixture586 : Model -> Model
fixture586 m =
    { m | f0 = 586 }


fixture587 : Message -> Int
fixture587 message =
    case message of
        Msg0 _ ->
            1

        Msg1 _ ->
            2

        _ ->
            3


fixture588 : Chain a -> Chain a
fixture588 x =
    x


fixture589 : Int -> Int
fixture589 x =
    let
        delta =
            589
    in
    (\y -> delta + y) x


fixture590 : Model -> Model
fixture590 m =
    { m | f0 = 590 }


fixture591 : Message -> Int
fixture591 message =
    case message of
        Msg0 _ ->
            1

        Msg1 _ ->
            2

        _ ->
            3


fixture592 : Chain a -> Chain a
fixture592 x =
    x


fixture593 : Int -> Int
fixture593 x =
    let
        delta =
            593
    in
    (\y -> delta + y) x


fixture594 : Model -> Model
fixture594 m =
    { m | f0 = 594 }


fixture595 : Message -> Int
fixture595 message =
    case message of
        Msg0 _ ->
            1

        Msg1 _ ->
            2

        _ ->
            3


fixture596 : Chain a -> Chain a
fixture596 x =
    x


fixture597 : Int -> Int
fixture597 x =
    let
        delta =
            597
    in
    (\y -> delta + y) x


fixture598 : Model -> Model
fixture598 m =
    { m | f0 = 598 }


fixture599 : Message -> Int
fixture599 message =
    case message of
        Msg0 _ ->
            1

        Msg1 _ ->
            2

        _ ->
            3


fixture600 : Chain a -> Chain a
fixture600 x =
    x


fixture601 : Int -> Int
fixture601 x =
    let
        delta =
            601
    in
    (\y -> delta + y) x


fixture602 : Model -> Model
fixture602 m =
    { m | f0 = 602 }


fixture603 : Message -> Int
fixture603 message =
    case message of
        Msg0 _ ->
            1

        Msg1 _ ->
            2

        _ ->
            3


fixture604 : Chain a -> Chain a
fixture604 x =
    x


fixture605 : Int -> Int
fixture605 x =
    let
        delta =
            605
    in
    (\y -> delta + y) x


fixture606 : Model -> Model
fixture606 m =
    { m | f0 = 606 }


fixture607 : Message -> Int
fixture607 message =
    case message of
        Msg0 _ ->
            1

        Msg1 _ ->
            2

        _ ->
            3


fixture608 : Chain a -> Chain a
fixture608 x =
    x


fixture609 : Int -> Int
fixture609 x =
    let
        delta =
            609
    in
    (\y -> delta + y) x


fixture610 : Model -> Model
fixture610 m =
    { m | f0 = 610 }


fixture611 : Message -> Int
fixture611 message =
    case message of
        Msg0 _ ->
            1

        Msg1 _ ->
            2

        _ ->
            3


fixture612 : Chain a -> Chain a
fixture612 x =
    x


fixture613 : Int -> Int
fixture613 x =
    let
        delta =
            613
    in
    (\y -> delta + y) x


fixture614 : Model -> Model
fixture614 m =
    { m | f0 = 614 }


fixture615 : Message -> Int
fixture615 message =
    case message of
        Msg0 _ ->
            1

        Msg1 _ ->
            2

        _ ->
            3


fixture616 : Chain a -> Chain a
fixture616 x =
    x


fixture617 : Int -> Int
fixture617 x =
    let
        delta =
            617
    in
    (\y -> delta + y) x


fixture618 : Model -> Model
fixture618 m =
    { m | f0 = 618 }


fixture619 : Message -> Int
fixture619 message =
    case message of
        Msg0 _ ->
            1

        Msg1 _ ->
            2

        _ ->
            3


fixture620 : Chain a -> Chain a
fixture620 x =
    x


fixture621 : Int -> Int
fixture621 x =
    let
        delta =
            621
    in
    (\y -> delta + y) x


fixture622 : Model -> Model
fixture622 m =
    { m | f0 = 622 }


fixture623 : Message -> Int
fixture623 message =
    case message of
        Msg0 _ ->
            1

        Msg1 _ ->
            2

        _ ->
            3


fixture624 : Chain a -> Chain a
fixture624 x =
    x


fixture625 : Int -> Int
fixture625 x =
    let
        delta =
            625
    in
    (\y -> delta + y) x


fixture626 : Model -> Model
fixture626 m =
    { m | f0 = 626 }


fixture627 : Message -> Int
fixture627 message =
    case message of
        Msg0 _ ->
            1

        Msg1 _ ->
            2

        _ ->
            3


fixture628 : Chain a -> Chain a
fixture628 x =
    x


fixture629 : Int -> Int
fixture629 x =
    let
        delta =
            629
    in
    (\y -> delta + y) x


fixture630 : Model -> Model
fixture630 m =
    { m | f0 = 630 }


fixture631 : Message -> Int
fixture631 message =
    case message of
        Msg0 _ ->
            1

        Msg1 _ ->
            2

        _ ->
            3


fixture632 : Chain a -> Chain a
fixture632 x =
    x


fixture633 : Int -> Int
fixture633 x =
    let
        delta =
            633
    in
    (\y -> delta + y) x


fixture634 : Model -> Model
fixture634 m =
    { m | f0 = 634 }


fixture635 : Message -> Int
fixture635 message =
    case message of
        Msg0 _ ->
            1

        Msg1 _ ->
            2

        _ ->
            3


fixture636 : Chain a -> Chain a
fixture636 x =
    x


fixture637 : Int -> Int
fixture637 x =
    let
        delta =
            637
    in
    (\y -> delta + y) x


fixture638 : Model -> Model
fixture638 m =
    { m | f0 = 638 }


fixture639 : Message -> Int
fixture639 message =
    case message of
        Msg0 _ ->
            1

        Msg1 _ ->
            2

        _ ->
            3


fixture640 : Chain a -> Chain a
fixture640 x =
    x


fixture641 : Int -> Int
fixture641 x =
    let
        delta =
            641
    in
    (\y -> delta + y) x


fixture642 : Model -> Model
fixture642 m =
    { m | f0 = 642 }


fixture643 : Message -> Int
fixture643 message =
    case message of
        Msg0 _ ->
            1

        Msg1 _ ->
            2

        _ ->
            3


fixture644 : Chain a -> Chain a
fixture644 x =
    x


fixture645 : Int -> Int
fixture645 x =
    let
        delta =
            645
    in
    (\y -> delta + y) x


fixture646 : Model -> Model
fixture646 m =
    { m | f0 = 646 }


fixture647 : Message -> Int
fixture647 message =
    case message of
        Msg0 _ ->
            1

        Msg1 _ ->
            2

        _ ->
            3


fixture648 : Chain a -> Chain a
fixture648 x =
    x


fixture649 : Int -> Int
fixture649 x =
    let
        delta =
            649
    in
    (\y -> delta + y) x


fixture650 : Model -> Model
fixture650 m =
    { m | f0 = 650 }


fixture651 : Message -> Int
fixture651 message =
    case message of
        Msg0 _ ->
            1

        Msg1 _ ->
            2

        _ ->
            3


fixture652 : Chain a -> Chain a
fixture652 x =
    x


fixture653 : Int -> Int
fixture653 x =
    let
        delta =
            653
    in
    (\y -> delta + y) x


fixture654 : Model -> Model
fixture654 m =
    { m | f0 = 654 }


fixture655 : Message -> Int
fixture655 message =
    case message of
        Msg0 _ ->
            1

        Msg1 _ ->
            2

        _ ->
            3


fixture656 : Chain a -> Chain a
fixture656 x =
    x


fixture657 : Int -> Int
fixture657 x =
    let
        delta =
            657
    in
    (\y -> delta + y) x


fixture658 : Model -> Model
fixture658 m =
    { m | f0 = 658 }


fixture659 : Message -> Int
fixture659 message =
    case message of
        Msg0 _ ->
            1

        Msg1 _ ->
            2

        _ ->
            3


fixture660 : Chain a -> Chain a
fixture660 x =
    x


fixture661 : Int -> Int
fixture661 x =
    let
        delta =
            661
    in
    (\y -> delta + y) x


fixture662 : Model -> Model
fixture662 m =
    { m | f0 = 662 }


fixture663 : Message -> Int
fixture663 message =
    case message of
        Msg0 _ ->
            1

        Msg1 _ ->
            2

        _ ->
            3


fixture664 : Chain a -> Chain a
fixture664 x =
    x


fixture665 : Int -> Int
fixture665 x =
    let
        delta =
            665
    in
    (\y -> delta + y) x


fixture666 : Model -> Model
fixture666 m =
    { m | f0 = 666 }


fixture667 : Message -> Int
fixture667 message =
    case message of
        Msg0 _ ->
            1

        Msg1 _ ->
            2

        _ ->
            3


fixture668 : Chain a -> Chain a
fixture668 x =
    x


fixture669 : Int -> Int
fixture669 x =
    let
        delta =
            669
    in
    (\y -> delta + y) x


fixture670 : Model -> Model
fixture670 m =
    { m | f0 = 670 }


fixture671 : Message -> Int
fixture671 message =
    case message of
        Msg0 _ ->
            1

        Msg1 _ ->
            2

        _ ->
            3


fixture672 : Chain a -> Chain a
fixture672 x =
    x


fixture673 : Int -> Int
fixture673 x =
    let
        delta =
            673
    in
    (\y -> delta + y) x


fixture674 : Model -> Model
fixture674 m =
    { m | f0 = 674 }


fixture675 : Message -> Int
fixture675 message =
    case message of
        Msg0 _ ->
            1

        Msg1 _ ->
            2

        _ ->
            3


fixture676 : Chain a -> Chain a
fixture676 x =
    x


fixture677 : Int -> Int
fixture677 x =
    let
        delta =
            677
    in
    (\y -> delta + y) x


fixture678 : Model -> Model
fixture678 m =
    { m | f0 = 678 }


fixture679 : Message -> Int
fixture679 message =
    case message of
        Msg0 _ ->
            1

        Msg1 _ ->
            2

        _ ->
            3


fixture680 : Chain a -> Chain a
fixture680 x =
    x


fixture681 : Int -> Int
fixture681 x =
    let
        delta =
            681
    in
    (\y -> delta + y) x


fixture682 : Model -> Model
fixture682 m =
    { m | f0 = 682 }


fixture683 : Message -> Int
fixture683 message =
    case message of
        Msg0 _ ->
            1

        Msg1 _ ->
            2

        _ ->
            3


fixture684 : Chain a -> Chain a
fixture684 x =
    x


fixture685 : Int -> Int
fixture685 x =
    let
        delta =
            685
    in
    (\y -> delta + y) x


fixture686 : Model -> Model
fixture686 m =
    { m | f0 = 686 }


fixture687 : Message -> Int
fixture687 message =
    case message of
        Msg0 _ ->
            1

        Msg1 _ ->
            2

        _ ->
            3


fixture688 : Chain a -> Chain a
fixture688 x =
    x


fixture689 : Int -> Int
fixture689 x =
    let
        delta =
            689
    in
    (\y -> delta + y) x


fixture690 : Model -> Model
fixture690 m =
    { m | f0 = 690 }


fixture691 : Message -> Int
fixture691 message =
    case message of
        Msg0 _ ->
            1

        Msg1 _ ->
            2

        _ ->
            3


fixture692 : Chain a -> Chain a
fixture692 x =
    x


fixture693 : Int -> Int
fixture693 x =
    let
        delta =
            693
    in
    (\y -> delta + y) x


fixture694 : Model -> Model
fixture694 m =
    { m | f0 = 694 }


fixture695 : Message -> Int
fixture695 message =
    case message of
        Msg0 _ ->
            1

        Msg1 _ ->
            2

        _ ->
            3


fixture696 : Chain a -> Chain a
fixture696 x =
    x


fixture697 : Int -> Int
fixture697 x =
    let
        delta =
            697
    in
    (\y -> delta + y) x


fixture698 : Model -> Model
fixture698 m =
    { m | f0 = 698 }


fixture699 : Message -> Int
fixture699 message =
    case message of
        Msg0 _ ->
            1

        Msg1 _ ->
            2

        _ ->
            3


fixture700 : Chain a -> Chain a
fixture700 x =
    x


fixture701 : Int -> Int
fixture701 x =
    let
        delta =
            701
    in
    (\y -> delta + y) x


fixture702 : Model -> Model
fixture702 m =
    { m | f0 = 702 }


fixture703 : Message -> Int
fixture703 message =
    case message of
        Msg0 _ ->
            1

        Msg1 _ ->
            2

        _ ->
            3


fixture704 : Chain a -> Chain a
fixture704 x =
    x


fixture705 : Int -> Int
fixture705 x =
    let
        delta =
            705
    in
    (\y -> delta + y) x


fixture706 : Model -> Model
fixture706 m =
    { m | f0 = 706 }


fixture707 : Message -> Int
fixture707 message =
    case message of
        Msg0 _ ->
            1

        Msg1 _ ->
            2

        _ ->
            3


fixture708 : Chain a -> Chain a
fixture708 x =
    x


fixture709 : Int -> Int
fixture709 x =
    let
        delta =
            709
    in
    (\y -> delta + y) x


fixture710 : Model -> Model
fixture710 m =
    { m | f0 = 710 }


fixture711 : Message -> Int
fixture711 message =
    case message of
        Msg0 _ ->
            1

        Msg1 _ ->
            2

        _ ->
            3


fixture712 : Chain a -> Chain a
fixture712 x =
    x


fixture713 : Int -> Int
fixture713 x =
    let
        delta =
            713
    in
    (\y -> delta + y) x


fixture714 : Model -> Model
fixture714 m =
    { m | f0 = 714 }


fixture715 : Message -> Int
fixture715 message =
    case message of
        Msg0 _ ->
            1

        Msg1 _ ->
            2

        _ ->
            3


fixture716 : Chain a -> Chain a
fixture716 x =
    x


fixture717 : Int -> Int
fixture717 x =
    let
        delta =
            717
    in
    (\y -> delta + y) x


fixture718 : Model -> Model
fixture718 m =
    { m | f0 = 718 }


fixture719 : Message -> Int
fixture719 message =
    case message of
        Msg0 _ ->
            1

        Msg1 _ ->
            2

        _ ->
            3


fixture720 : Chain a -> Chain a
fixture720 x =
    x


fixture721 : Int -> Int
fixture721 x =
    let
        delta =
            721
    in
    (\y -> delta + y) x


fixture722 : Model -> Model
fixture722 m =
    { m | f0 = 722 }


fixture723 : Message -> Int
fixture723 message =
    case message of
        Msg0 _ ->
            1

        Msg1 _ ->
            2

        _ ->
            3


fixture724 : Chain a -> Chain a
fixture724 x =
    x


fixture725 : Int -> Int
fixture725 x =
    let
        delta =
            725
    in
    (\y -> delta + y) x


fixture726 : Model -> Model
fixture726 m =
    { m | f0 = 726 }


fixture727 : Message -> Int
fixture727 message =
    case message of
        Msg0 _ ->
            1

        Msg1 _ ->
            2

        _ ->
            3


fixture728 : Chain a -> Chain a
fixture728 x =
    x


fixture729 : Int -> Int
fixture729 x =
    let
        delta =
            729
    in
    (\y -> delta + y) x


fixture730 : Model -> Model
fixture730 m =
    { m | f0 = 730 }


fixture731 : Message -> Int
fixture731 message =
    case message of
        Msg0 _ ->
            1

        Msg1 _ ->
            2

        _ ->
            3


fixture732 : Chain a -> Chain a
fixture732 x =
    x


fixture733 : Int -> Int
fixture733 x =
    let
        delta =
            733
    in
    (\y -> delta + y) x


fixture734 : Model -> Model
fixture734 m =
    { m | f0 = 734 }


fixture735 : Message -> Int
fixture735 message =
    case message of
        Msg0 _ ->
            1

        Msg1 _ ->
            2

        _ ->
            3


fixture736 : Chain a -> Chain a
fixture736 x =
    x


fixture737 : Int -> Int
fixture737 x =
    let
        delta =
            737
    in
    (\y -> delta + y) x


fixture738 : Model -> Model
fixture738 m =
    { m | f0 = 738 }


fixture739 : Message -> Int
fixture739 message =
    case message of
        Msg0 _ ->
            1

        Msg1 _ ->
            2

        _ ->
            3


fixture740 : Chain a -> Chain a
fixture740 x =
    x


fixture741 : Int -> Int
fixture741 x =
    let
        delta =
            741
    in
    (\y -> delta + y) x


fixture742 : Model -> Model
fixture742 m =
    { m | f0 = 742 }


fixture743 : Message -> Int
fixture743 message =
    case message of
        Msg0 _ ->
            1

        Msg1 _ ->
            2

        _ ->
            3


fixture744 : Chain a -> Chain a
fixture744 x =
    x


fixture745 : Int -> Int
fixture745 x =
    let
        delta =
            745
    in
    (\y -> delta + y) x


fixture746 : Model -> Model
fixture746 m =
    { m | f0 = 746 }


fixture747 : Message -> Int
fixture747 message =
    case message of
        Msg0 _ ->
            1

        Msg1 _ ->
            2

        _ ->
            3


fixture748 : Chain a -> Chain a
fixture748 x =
    x


fixture749 : Int -> Int
fixture749 x =
    let
        delta =
            749
    in
    (\y -> delta + y) x


fixture750 : Model -> Model
fixture750 m =
    { m | f0 = 750 }


fixture751 : Message -> Int
fixture751 message =
    case message of
        Msg0 _ ->
            1

        Msg1 _ ->
            2

        _ ->
            3


fixture752 : Chain a -> Chain a
fixture752 x =
    x


fixture753 : Int -> Int
fixture753 x =
    let
        delta =
            753
    in
    (\y -> delta + y) x


fixture754 : Model -> Model
fixture754 m =
    { m | f0 = 754 }


fixture755 : Message -> Int
fixture755 message =
    case message of
        Msg0 _ ->
            1

        Msg1 _ ->
            2

        _ ->
            3


fixture756 : Chain a -> Chain a
fixture756 x =
    x


fixture757 : Int -> Int
fixture757 x =
    let
        delta =
            757
    in
    (\y -> delta + y) x


fixture758 : Model -> Model
fixture758 m =
    { m | f0 = 758 }


fixture759 : Message -> Int
fixture759 message =
    case message of
        Msg0 _ ->
            1

        Msg1 _ ->
            2

        _ ->
            3


fixture760 : Chain a -> Chain a
fixture760 x =
    x


fixture761 : Int -> Int
fixture761 x =
    let
        delta =
            761
    in
    (\y -> delta + y) x


fixture762 : Model -> Model
fixture762 m =
    { m | f0 = 762 }


fixture763 : Message -> Int
fixture763 message =
    case message of
        Msg0 _ ->
            1

        Msg1 _ ->
            2

        _ ->
            3


fixture764 : Chain a -> Chain a
fixture764 x =
    x


fixture765 : Int -> Int
fixture765 x =
    let
        delta =
            765
    in
    (\y -> delta + y) x


fixture766 : Model -> Model
fixture766 m =
    { m | f0 = 766 }


fixture767 : Message -> Int
fixture767 message =
    case message of
        Msg0 _ ->
            1

        Msg1 _ ->
            2

        _ ->
            3


fixture768 : Chain a -> Chain a
fixture768 x =
    x


fixture769 : Int -> Int
fixture769 x =
    let
        delta =
            769
    in
    (\y -> delta + y) x


fixture770 : Model -> Model
fixture770 m =
    { m | f0 = 770 }


fixture771 : Message -> Int
fixture771 message =
    case message of
        Msg0 _ ->
            1

        Msg1 _ ->
            2

        _ ->
            3


fixture772 : Chain a -> Chain a
fixture772 x =
    x


fixture773 : Int -> Int
fixture773 x =
    let
        delta =
            773
    in
    (\y -> delta + y) x


fixture774 : Model -> Model
fixture774 m =
    { m | f0 = 774 }


fixture775 : Message -> Int
fixture775 message =
    case message of
        Msg0 _ ->
            1

        Msg1 _ ->
            2

        _ ->
            3


fixture776 : Chain a -> Chain a
fixture776 x =
    x


fixture777 : Int -> Int
fixture777 x =
    let
        delta =
            777
    in
    (\y -> delta + y) x


fixture778 : Model -> Model
fixture778 m =
    { m | f0 = 778 }


fixture779 : Message -> Int
fixture779 message =
    case message of
        Msg0 _ ->
            1

        Msg1 _ ->
            2

        _ ->
            3


fixture780 : Chain a -> Chain a
fixture780 x =
    x


fixture781 : Int -> Int
fixture781 x =
    let
        delta =
            781
    in
    (\y -> delta + y) x


fixture782 : Model -> Model
fixture782 m =
    { m | f0 = 782 }


fixture783 : Message -> Int
fixture783 message =
    case message of
        Msg0 _ ->
            1

        Msg1 _ ->
            2

        _ ->
            3


fixture784 : Chain a -> Chain a
fixture784 x =
    x


fixture785 : Int -> Int
fixture785 x =
    let
        delta =
            785
    in
    (\y -> delta + y) x


fixture786 : Model -> Model
fixture786 m =
    { m | f0 = 786 }


fixture787 : Message -> Int
fixture787 message =
    case message of
        Msg0 _ ->
            1

        Msg1 _ ->
            2

        _ ->
            3


fixture788 : Chain a -> Chain a
fixture788 x =
    x


fixture789 : Int -> Int
fixture789 x =
    let
        delta =
            789
    in
    (\y -> delta + y) x


fixture790 : Model -> Model
fixture790 m =
    { m | f0 = 790 }


fixture791 : Message -> Int
fixture791 message =
    case message of
        Msg0 _ ->
            1

        Msg1 _ ->
            2

        _ ->
            3


fixture792 : Chain a -> Chain a
fixture792 x =
    x


fixture793 : Int -> Int
fixture793 x =
    let
        delta =
            793
    in
    (\y -> delta + y) x


fixture794 : Model -> Model
fixture794 m =
    { m | f0 = 794 }


fixture795 : Message -> Int
fixture795 message =
    case message of
        Msg0 _ ->
            1

        Msg1 _ ->
            2

        _ ->
            3


fixture796 : Chain a -> Chain a
fixture796 x =
    x


fixture797 : Int -> Int
fixture797 x =
    let
        delta =
            797
    in
    (\y -> delta + y) x


fixture798 : Model -> Model
fixture798 m =
    { m | f0 = 798 }


fixture799 : Message -> Int
fixture799 message =
    case message of
        Msg0 _ ->
            1

        Msg1 _ ->
            2

        _ ->
            3


fixture800 : Chain a -> Chain a
fixture800 x =
    x


fixture801 : Int -> Int
fixture801 x =
    let
        delta =
            801
    in
    (\y -> delta + y) x


fixture802 : Model -> Model
fixture802 m =
    { m | f0 = 802 }


fixture803 : Message -> Int
fixture803 message =
    case message of
        Msg0 _ ->
            1

        Msg1 _ ->
            2

        _ ->
            3


fixture804 : Chain a -> Chain a
fixture804 x =
    x


fixture805 : Int -> Int
fixture805 x =
    let
        delta =
            805
    in
    (\y -> delta + y) x


fixture806 : Model -> Model
fixture806 m =
    { m | f0 = 806 }


fixture807 : Message -> Int
fixture807 message =
    case message of
        Msg0 _ ->
            1

        Msg1 _ ->
            2

        _ ->
            3


fixture808 : Chain a -> Chain a
fixture808 x =
    x


fixture809 : Int -> Int
fixture809 x =
    let
        delta =
            809
    in
    (\y -> delta + y) x


fixture810 : Model -> Model
fixture810 m =
    { m | f0 = 810 }


fixture811 : Message -> Int
fixture811 message =
    case message of
        Msg0 _ ->
            1

        Msg1 _ ->
            2

        _ ->
            3


fixture812 : Chain a -> Chain a
fixture812 x =
    x


fixture813 : Int -> Int
fixture813 x =
    let
        delta =
            813
    in
    (\y -> delta + y) x


fixture814 : Model -> Model
fixture814 m =
    { m | f0 = 814 }


fixture815 : Message -> Int
fixture815 message =
    case message of
        Msg0 _ ->
            1

        Msg1 _ ->
            2

        _ ->
            3


fixture816 : Chain a -> Chain a
fixture816 x =
    x


fixture817 : Int -> Int
fixture817 x =
    let
        delta =
            817
    in
    (\y -> delta + y) x


fixture818 : Model -> Model
fixture818 m =
    { m | f0 = 818 }


fixture819 : Message -> Int
fixture819 message =
    case message of
        Msg0 _ ->
            1

        Msg1 _ ->
            2

        _ ->
            3


fixture820 : Chain a -> Chain a
fixture820 x =
    x


fixture821 : Int -> Int
fixture821 x =
    let
        delta =
            821
    in
    (\y -> delta + y) x


fixture822 : Model -> Model
fixture822 m =
    { m | f0 = 822 }


fixture823 : Message -> Int
fixture823 message =
    case message of
        Msg0 _ ->
            1

        Msg1 _ ->
            2

        _ ->
            3


fixture824 : Chain a -> Chain a
fixture824 x =
    x


fixture825 : Int -> Int
fixture825 x =
    let
        delta =
            825
    in
    (\y -> delta + y) x


fixture826 : Model -> Model
fixture826 m =
    { m | f0 = 826 }


fixture827 : Message -> Int
fixture827 message =
    case message of
        Msg0 _ ->
            1

        Msg1 _ ->
            2

        _ ->
            3


fixture828 : Chain a -> Chain a
fixture828 x =
    x


fixture829 : Int -> Int
fixture829 x =
    let
        delta =
            829
    in
    (\y -> delta + y) x


fixture830 : Model -> Model
fixture830 m =
    { m | f0 = 830 }


fixture831 : Message -> Int
fixture831 message =
    case message of
        Msg0 _ ->
            1

        Msg1 _ ->
            2

        _ ->
            3


fixture832 : Chain a -> Chain a
fixture832 x =
    x


fixture833 : Int -> Int
fixture833 x =
    let
        delta =
            833
    in
    (\y -> delta + y) x


fixture834 : Model -> Model
fixture834 m =
    { m | f0 = 834 }


fixture835 : Message -> Int
fixture835 message =
    case message of
        Msg0 _ ->
            1

        Msg1 _ ->
            2

        _ ->
            3


fixture836 : Chain a -> Chain a
fixture836 x =
    x


fixture837 : Int -> Int
fixture837 x =
    let
        delta =
            837
    in
    (\y -> delta + y) x


fixture838 : Model -> Model
fixture838 m =
    { m | f0 = 838 }


fixture839 : Message -> Int
fixture839 message =
    case message of
        Msg0 _ ->
            1

        Msg1 _ ->
            2

        _ ->
            3


fixture840 : Chain a -> Chain a
fixture840 x =
    x


fixture841 : Int -> Int
fixture841 x =
    let
        delta =
            841
    in
    (\y -> delta + y) x


fixture842 : Model -> Model
fixture842 m =
    { m | f0 = 842 }


fixture843 : Message -> Int
fixture843 message =
    case message of
        Msg0 _ ->
            1

        Msg1 _ ->
            2

        _ ->
            3


fixture844 : Chain a -> Chain a
fixture844 x =
    x


fixture845 : Int -> Int
fixture845 x =
    let
        delta =
            845
    in
    (\y -> delta + y) x


fixture846 : Model -> Model
fixture846 m =
    { m | f0 = 846 }


fixture847 : Message -> Int
fixture847 message =
    case message of
        Msg0 _ ->
            1

        Msg1 _ ->
            2

        _ ->
            3


fixture848 : Chain a -> Chain a
fixture848 x =
    x


fixture849 : Int -> Int
fixture849 x =
    let
        delta =
            849
    in
    (\y -> delta + y) x


fixture850 : Model -> Model
fixture850 m =
    { m | f0 = 850 }


fixture851 : Message -> Int
fixture851 message =
    case message of
        Msg0 _ ->
            1

        Msg1 _ ->
            2

        _ ->
            3


fixture852 : Chain a -> Chain a
fixture852 x =
    x


fixture853 : Int -> Int
fixture853 x =
    let
        delta =
            853
    in
    (\y -> delta + y) x


fixture854 : Model -> Model
fixture854 m =
    { m | f0 = 854 }


fixture855 : Message -> Int
fixture855 message =
    case message of
        Msg0 _ ->
            1

        Msg1 _ ->
            2

        _ ->
            3


fixture856 : Chain a -> Chain a
fixture856 x =
    x


fixture857 : Int -> Int
fixture857 x =
    let
        delta =
            857
    in
    (\y -> delta + y) x


fixture858 : Model -> Model
fixture858 m =
    { m | f0 = 858 }


fixture859 : Message -> Int
fixture859 message =
    case message of
        Msg0 _ ->
            1

        Msg1 _ ->
            2

        _ ->
            3


fixture860 : Chain a -> Chain a
fixture860 x =
    x


fixture861 : Int -> Int
fixture861 x =
    let
        delta =
            861
    in
    (\y -> delta + y) x


fixture862 : Model -> Model
fixture862 m =
    { m | f0 = 862 }


fixture863 : Message -> Int
fixture863 message =
    case message of
        Msg0 _ ->
            1

        Msg1 _ ->
            2

        _ ->
            3


fixture864 : Chain a -> Chain a
fixture864 x =
    x


fixture865 : Int -> Int
fixture865 x =
    let
        delta =
            865
    in
    (\y -> delta + y) x


fixture866 : Model -> Model
fixture866 m =
    { m | f0 = 866 }


fixture867 : Message -> Int
fixture867 message =
    case message of
        Msg0 _ ->
            1

        Msg1 _ ->
            2

        _ ->
            3


fixture868 : Chain a -> Chain a
fixture868 x =
    x


fixture869 : Int -> Int
fixture869 x =
    let
        delta =
            869
    in
    (\y -> delta + y) x


fixture870 : Model -> Model
fixture870 m =
    { m | f0 = 870 }


fixture871 : Message -> Int
fixture871 message =
    case message of
        Msg0 _ ->
            1

        Msg1 _ ->
            2

        _ ->
            3


fixture872 : Chain a -> Chain a
fixture872 x =
    x


fixture873 : Int -> Int
fixture873 x =
    let
        delta =
            873
    in
    (\y -> delta + y) x


fixture874 : Model -> Model
fixture874 m =
    { m | f0 = 874 }


fixture875 : Message -> Int
fixture875 message =
    case message of
        Msg0 _ ->
            1

        Msg1 _ ->
            2

        _ ->
            3


fixture876 : Chain a -> Chain a
fixture876 x =
    x


fixture877 : Int -> Int
fixture877 x =
    let
        delta =
            877
    in
    (\y -> delta + y) x


fixture878 : Model -> Model
fixture878 m =
    { m | f0 = 878 }


fixture879 : Message -> Int
fixture879 message =
    case message of
        Msg0 _ ->
            1

        Msg1 _ ->
            2

        _ ->
            3


fixture880 : Chain a -> Chain a
fixture880 x =
    x


fixture881 : Int -> Int
fixture881 x =
    let
        delta =
            881
    in
    (\y -> delta + y) x


fixture882 : Model -> Model
fixture882 m =
    { m | f0 = 882 }


fixture883 : Message -> Int
fixture883 message =
    case message of
        Msg0 _ ->
            1

        Msg1 _ ->
            2

        _ ->
            3


fixture884 : Chain a -> Chain a
fixture884 x =
    x


fixture885 : Int -> Int
fixture885 x =
    let
        delta =
            885
    in
    (\y -> delta + y) x


fixture886 : Model -> Model
fixture886 m =
    { m | f0 = 886 }


fixture887 : Message -> Int
fixture887 message =
    case message of
        Msg0 _ ->
            1

        Msg1 _ ->
            2

        _ ->
            3


fixture888 : Chain a -> Chain a
fixture888 x =
    x


fixture889 : Int -> Int
fixture889 x =
    let
        delta =
            889
    in
    (\y -> delta + y) x


fixture890 : Model -> Model
fixture890 m =
    { m | f0 = 890 }


fixture891 : Message -> Int
fixture891 message =
    case message of
        Msg0 _ ->
            1

        Msg1 _ ->
            2

        _ ->
            3


fixture892 : Chain a -> Chain a
fixture892 x =
    x


fixture893 : Int -> Int
fixture893 x =
    let
        delta =
            893
    in
    (\y -> delta + y) x


fixture894 : Model -> Model
fixture894 m =
    { m | f0 = 894 }


fixture895 : Message -> Int
fixture895 message =
    case message of
        Msg0 _ ->
            1

        Msg1 _ ->
            2

        _ ->
            3


fixture896 : Chain a -> Chain a
fixture896 x =
    x


fixture897 : Int -> Int
fixture897 x =
    let
        delta =
            897
    in
    (\y -> delta + y) x


fixture898 : Model -> Model
fixture898 m =
    { m | f0 = 898 }


fixture899 : Message -> Int
fixture899 message =
    case message of
        Msg0 _ ->
            1

        Msg1 _ ->
            2

        _ ->
            3


fixture900 : Chain a -> Chain a
fixture900 x =
    x


fixture901 : Int -> Int
fixture901 x =
    let
        delta =
            901
    in
    (\y -> delta + y) x


fixture902 : Model -> Model
fixture902 m =
    { m | f0 = 902 }


fixture903 : Message -> Int
fixture903 message =
    case message of
        Msg0 _ ->
            1

        Msg1 _ ->
            2

        _ ->
            3


fixture904 : Chain a -> Chain a
fixture904 x =
    x


fixture905 : Int -> Int
fixture905 x =
    let
        delta =
            905
    in
    (\y -> delta + y) x


fixture906 : Model -> Model
fixture906 m =
    { m | f0 = 906 }


fixture907 : Message -> Int
fixture907 message =
    case message of
        Msg0 _ ->
            1

        Msg1 _ ->
            2

        _ ->
            3


fixture908 : Chain a -> Chain a
fixture908 x =
    x


fixture909 : Int -> Int
fixture909 x =
    let
        delta =
            909
    in
    (\y -> delta + y) x


fixture910 : Model -> Model
fixture910 m =
    { m | f0 = 910 }


fixture911 : Message -> Int
fixture911 message =
    case message of
        Msg0 _ ->
            1

        Msg1 _ ->
            2

        _ ->
            3


fixture912 : Chain a -> Chain a
fixture912 x =
    x


fixture913 : Int -> Int
fixture913 x =
    let
        delta =
            913
    in
    (\y -> delta + y) x


fixture914 : Model -> Model
fixture914 m =
    { m | f0 = 914 }


fixture915 : Message -> Int
fixture915 message =
    case message of
        Msg0 _ ->
            1

        Msg1 _ ->
            2

        _ ->
            3


fixture916 : Chain a -> Chain a
fixture916 x =
    x


fixture917 : Int -> Int
fixture917 x =
    let
        delta =
            917
    in
    (\y -> delta + y) x


fixture918 : Model -> Model
fixture918 m =
    { m | f0 = 918 }


fixture919 : Message -> Int
fixture919 message =
    case message of
        Msg0 _ ->
            1

        Msg1 _ ->
            2

        _ ->
            3


fixture920 : Chain a -> Chain a
fixture920 x =
    x


fixture921 : Int -> Int
fixture921 x =
    let
        delta =
            921
    in
    (\y -> delta + y) x


fixture922 : Model -> Model
fixture922 m =
    { m | f0 = 922 }


fixture923 : Message -> Int
fixture923 message =
    case message of
        Msg0 _ ->
            1

        Msg1 _ ->
            2

        _ ->
            3


fixture924 : Chain a -> Chain a
fixture924 x =
    x


fixture925 : Int -> Int
fixture925 x =
    let
        delta =
            925
    in
    (\y -> delta + y) x


fixture926 : Model -> Model
fixture926 m =
    { m | f0 = 926 }


fixture927 : Message -> Int
fixture927 message =
    case message of
        Msg0 _ ->
            1

        Msg1 _ ->
            2

        _ ->
            3


fixture928 : Chain a -> Chain a
fixture928 x =
    x


fixture929 : Int -> Int
fixture929 x =
    let
        delta =
            929
    in
    (\y -> delta + y) x


fixture930 : Model -> Model
fixture930 m =
    { m | f0 = 930 }


fixture931 : Message -> Int
fixture931 message =
    case message of
        Msg0 _ ->
            1

        Msg1 _ ->
            2

        _ ->
            3


fixture932 : Chain a -> Chain a
fixture932 x =
    x


fixture933 : Int -> Int
fixture933 x =
    let
        delta =
            933
    in
    (\y -> delta + y) x


fixture934 : Model -> Model
fixture934 m =
    { m | f0 = 934 }


fixture935 : Message -> Int
fixture935 message =
    case message of
        Msg0 _ ->
            1

        Msg1 _ ->
            2

        _ ->
            3


fixture936 : Chain a -> Chain a
fixture936 x =
    x


fixture937 : Int -> Int
fixture937 x =
    let
        delta =
            937
    in
    (\y -> delta + y) x


fixture938 : Model -> Model
fixture938 m =
    { m | f0 = 938 }


fixture939 : Message -> Int
fixture939 message =
    case message of
        Msg0 _ ->
            1

        Msg1 _ ->
            2

        _ ->
            3


fixture940 : Chain a -> Chain a
fixture940 x =
    x


fixture941 : Int -> Int
fixture941 x =
    let
        delta =
            941
    in
    (\y -> delta + y) x


fixture942 : Model -> Model
fixture942 m =
    { m | f0 = 942 }


fixture943 : Message -> Int
fixture943 message =
    case message of
        Msg0 _ ->
            1

        Msg1 _ ->
            2

        _ ->
            3


fixture944 : Chain a -> Chain a
fixture944 x =
    x


fixture945 : Int -> Int
fixture945 x =
    let
        delta =
            945
    in
    (\y -> delta + y) x


fixture946 : Model -> Model
fixture946 m =
    { m | f0 = 946 }


fixture947 : Message -> Int
fixture947 message =
    case message of
        Msg0 _ ->
            1

        Msg1 _ ->
            2

        _ ->
            3


fixture948 : Chain a -> Chain a
fixture948 x =
    x


fixture949 : Int -> Int
fixture949 x =
    let
        delta =
            949
    in
    (\y -> delta + y) x


fixture950 : Model -> Model
fixture950 m =
    { m | f0 = 950 }


fixture951 : Message -> Int
fixture951 message =
    case message of
        Msg0 _ ->
            1

        Msg1 _ ->
            2

        _ ->
            3


fixture952 : Chain a -> Chain a
fixture952 x =
    x


fixture953 : Int -> Int
fixture953 x =
    let
        delta =
            953
    in
    (\y -> delta + y) x


fixture954 : Model -> Model
fixture954 m =
    { m | f0 = 954 }


fixture955 : Message -> Int
fixture955 message =
    case message of
        Msg0 _ ->
            1

        Msg1 _ ->
            2

        _ ->
            3


fixture956 : Chain a -> Chain a
fixture956 x =
    x


fixture957 : Int -> Int
fixture957 x =
    let
        delta =
            957
    in
    (\y -> delta + y) x


fixture958 : Model -> Model
fixture958 m =
    { m | f0 = 958 }


fixture959 : Message -> Int
fixture959 message =
    case message of
        Msg0 _ ->
            1

        Msg1 _ ->
            2

        _ ->
            3


fixture960 : Chain a -> Chain a
fixture960 x =
    x


fixture961 : Int -> Int
fixture961 x =
    let
        delta =
            961
    in
    (\y -> delta + y) x


fixture962 : Model -> Model
fixture962 m =
    { m | f0 = 962 }


fixture963 : Message -> Int
fixture963 message =
    case message of
        Msg0 _ ->
            1

        Msg1 _ ->
            2

        _ ->
            3


fixture964 : Chain a -> Chain a
fixture964 x =
    x


fixture965 : Int -> Int
fixture965 x =
    let
        delta =
            965
    in
    (\y -> delta + y) x


fixture966 : Model -> Model
fixture966 m =
    { m | f0 = 966 }


fixture967 : Message -> Int
fixture967 message =
    case message of
        Msg0 _ ->
            1

        Msg1 _ ->
            2

        _ ->
            3


fixture968 : Chain a -> Chain a
fixture968 x =
    x


fixture969 : Int -> Int
fixture969 x =
    let
        delta =
            969
    in
    (\y -> delta + y) x


fixture970 : Model -> Model
fixture970 m =
    { m | f0 = 970 }


fixture971 : Message -> Int
fixture971 message =
    case message of
        Msg0 _ ->
            1

        Msg1 _ ->
            2

        _ ->
            3


fixture972 : Chain a -> Chain a
fixture972 x =
    x


fixture973 : Int -> Int
fixture973 x =
    let
        delta =
            973
    in
    (\y -> delta + y) x


fixture974 : Model -> Model
fixture974 m =
    { m | f0 = 974 }


fixture975 : Message -> Int
fixture975 message =
    case message of
        Msg0 _ ->
            1

        Msg1 _ ->
            2

        _ ->
            3


fixture976 : Chain a -> Chain a
fixture976 x =
    x


fixture977 : Int -> Int
fixture977 x =
    let
        delta =
            977
    in
    (\y -> delta + y) x


fixture978 : Model -> Model
fixture978 m =
    { m | f0 = 978 }


fixture979 : Message -> Int
fixture979 message =
    case message of
        Msg0 _ ->
            1

        Msg1 _ ->
            2

        _ ->
            3


fixture980 : Chain a -> Chain a
fixture980 x =
    x


fixture981 : Int -> Int
fixture981 x =
    let
        delta =
            981
    in
    (\y -> delta + y) x


fixture982 : Model -> Model
fixture982 m =
    { m | f0 = 982 }


fixture983 : Message -> Int
fixture983 message =
    case message of
        Msg0 _ ->
            1

        Msg1 _ ->
            2

        _ ->
            3


fixture984 : Chain a -> Chain a
fixture984 x =
    x


fixture985 : Int -> Int
fixture985 x =
    let
        delta =
            985
    in
    (\y -> delta + y) x


fixture986 : Model -> Model
fixture986 m =
    { m | f0 = 986 }


fixture987 : Message -> Int
fixture987 message =
    case message of
        Msg0 _ ->
            1

        Msg1 _ ->
            2

        _ ->
            3


fixture988 : Chain a -> Chain a
fixture988 x =
    x


fixture989 : Int -> Int
fixture989 x =
    let
        delta =
            989
    in
    (\y -> delta + y) x


fixture990 : Model -> Model
fixture990 m =
    { m | f0 = 990 }


fixture991 : Message -> Int
fixture991 message =
    case message of
        Msg0 _ ->
            1

        Msg1 _ ->
            2

        _ ->
            3


fixture992 : Chain a -> Chain a
fixture992 x =
    x


fixture993 : Int -> Int
fixture993 x =
    let
        delta =
            993
    in
    (\y -> delta + y) x


fixture994 : Model -> Model
fixture994 m =
    { m | f0 = 994 }


fixture995 : Message -> Int
fixture995 message =
    case message of
        Msg0 _ ->
            1

        Msg1 _ ->
            2

        _ ->
            3


fixture996 : Chain a -> Chain a
fixture996 x =
    x


fixture997 : Int -> Int
fixture997 x =
    let
        delta =
            997
    in
    (\y -> delta + y) x


fixture998 : Model -> Model
fixture998 m =
    { m | f0 = 998 }


fixture999 : Message -> Int
fixture999 message =
    case message of
        Msg0 _ ->
            1

        Msg1 _ ->
            2

        _ ->
            3


fixture1000 : Chain a -> Chain a
fixture1000 x =
    x


fixture1001 : Int -> Int
fixture1001 x =
    let
        delta =
            1001
    in
    (\y -> delta + y) x


fixture1002 : Model -> Model
fixture1002 m =
    { m | f0 = 1002 }


fixture1003 : Message -> Int
fixture1003 message =
    case message of
        Msg0 _ ->
            1

        Msg1 _ ->
            2

        _ ->
            3


fixture1004 : Chain a -> Chain a
fixture1004 x =
    x


fixture1005 : Int -> Int
fixture1005 x =
    let
        delta =
            1005
    in
    (\y -> delta + y) x


fixture1006 : Model -> Model
fixture1006 m =
    { m | f0 = 1006 }


fixture1007 : Message -> Int
fixture1007 message =
    case message of
        Msg0 _ ->
            1

        Msg1 _ ->
            2

        _ ->
            3


fixture1008 : Chain a -> Chain a
fixture1008 x =
    x


fixture1009 : Int -> Int
fixture1009 x =
    let
        delta =
            1009
    in
    (\y -> delta + y) x


fixture1010 : Model -> Model
fixture1010 m =
    { m | f0 = 1010 }


fixture1011 : Message -> Int
fixture1011 message =
    case message of
        Msg0 _ ->
            1

        Msg1 _ ->
            2

        _ ->
            3


fixture1012 : Chain a -> Chain a
fixture1012 x =
    x


fixture1013 : Int -> Int
fixture1013 x =
    let
        delta =
            1013
    in
    (\y -> delta + y) x


fixture1014 : Model -> Model
fixture1014 m =
    { m | f0 = 1014 }


fixture1015 : Message -> Int
fixture1015 message =
    case message of
        Msg0 _ ->
            1

        Msg1 _ ->
            2

        _ ->
            3


fixture1016 : Chain a -> Chain a
fixture1016 x =
    x


fixture1017 : Int -> Int
fixture1017 x =
    let
        delta =
            1017
    in
    (\y -> delta + y) x


fixture1018 : Model -> Model
fixture1018 m =
    { m | f0 = 1018 }


fixture1019 : Message -> Int
fixture1019 message =
    case message of
        Msg0 _ ->
            1

        Msg1 _ ->
            2

        _ ->
            3


fixture1020 : Chain a -> Chain a
fixture1020 x =
    x


fixture1021 : Int -> Int
fixture1021 x =
    let
        delta =
            1021
    in
    (\y -> delta + y) x


fixture1022 : Model -> Model
fixture1022 m =
    { m | f0 = 1022 }


fixture1023 : Message -> Int
fixture1023 message =
    case message of
        Msg0 _ ->
            1

        Msg1 _ ->
            2

        _ ->
            3


fixture1024 : Chain a -> Chain a
fixture1024 x =
    x


fixture1025 : Int -> Int
fixture1025 x =
    let
        delta =
            1025
    in
    (\y -> delta + y) x


fixture1026 : Model -> Model
fixture1026 m =
    { m | f0 = 1026 }


fixture1027 : Message -> Int
fixture1027 message =
    case message of
        Msg0 _ ->
            1

        Msg1 _ ->
            2

        _ ->
            3


fixture1028 : Chain a -> Chain a
fixture1028 x =
    x


fixture1029 : Int -> Int
fixture1029 x =
    let
        delta =
            1029
    in
    (\y -> delta + y) x


fixture1030 : Model -> Model
fixture1030 m =
    { m | f0 = 1030 }


fixture1031 : Message -> Int
fixture1031 message =
    case message of
        Msg0 _ ->
            1

        Msg1 _ ->
            2

        _ ->
            3


fixture1032 : Chain a -> Chain a
fixture1032 x =
    x


fixture1033 : Int -> Int
fixture1033 x =
    let
        delta =
            1033
    in
    (\y -> delta + y) x


fixture1034 : Model -> Model
fixture1034 m =
    { m | f0 = 1034 }


fixture1035 : Message -> Int
fixture1035 message =
    case message of
        Msg0 _ ->
            1

        Msg1 _ ->
            2

        _ ->
            3


fixture1036 : Chain a -> Chain a
fixture1036 x =
    x


fixture1037 : Int -> Int
fixture1037 x =
    let
        delta =
            1037
    in
    (\y -> delta + y) x


fixture1038 : Model -> Model
fixture1038 m =
    { m | f0 = 1038 }


fixture1039 : Message -> Int
fixture1039 message =
    case message of
        Msg0 _ ->
            1

        Msg1 _ ->
            2

        _ ->
            3


fixture1040 : Chain a -> Chain a
fixture1040 x =
    x


fixture1041 : Int -> Int
fixture1041 x =
    let
        delta =
            1041
    in
    (\y -> delta + y) x


fixture1042 : Model -> Model
fixture1042 m =
    { m | f0 = 1042 }


fixture1043 : Message -> Int
fixture1043 message =
    case message of
        Msg0 _ ->
            1

        Msg1 _ ->
            2

        _ ->
            3


fixture1044 : Chain a -> Chain a
fixture1044 x =
    x


fixture1045 : Int -> Int
fixture1045 x =
    let
        delta =
            1045
    in
    (\y -> delta + y) x


fixture1046 : Model -> Model
fixture1046 m =
    { m | f0 = 1046 }


fixture1047 : Message -> Int
fixture1047 message =
    case message of
        Msg0 _ ->
            1

        Msg1 _ ->
            2

        _ ->
            3


fixture1048 : Chain a -> Chain a
fixture1048 x =
    x


fixture1049 : Int -> Int
fixture1049 x =
    let
        delta =
            1049
    in
    (\y -> delta + y) x


fixture1050 : Model -> Model
fixture1050 m =
    { m | f0 = 1050 }


fixture1051 : Message -> Int
fixture1051 message =
    case message of
        Msg0 _ ->
            1

        Msg1 _ ->
            2

        _ ->
            3


fixture1052 : Chain a -> Chain a
fixture1052 x =
    x


fixture1053 : Int -> Int
fixture1053 x =
    let
        delta =
            1053
    in
    (\y -> delta + y) x


fixture1054 : Model -> Model
fixture1054 m =
    { m | f0 = 1054 }


fixture1055 : Message -> Int
fixture1055 message =
    case message of
        Msg0 _ ->
            1

        Msg1 _ ->
            2

        _ ->
            3


fixture1056 : Chain a -> Chain a
fixture1056 x =
    x


fixture1057 : Int -> Int
fixture1057 x =
    let
        delta =
            1057
    in
    (\y -> delta + y) x


fixture1058 : Model -> Model
fixture1058 m =
    { m | f0 = 1058 }


fixture1059 : Message -> Int
fixture1059 message =
    case message of
        Msg0 _ ->
            1

        Msg1 _ ->
            2

        _ ->
            3


fixture1060 : Chain a -> Chain a
fixture1060 x =
    x


fixture1061 : Int -> Int
fixture1061 x =
    let
        delta =
            1061
    in
    (\y -> delta + y) x


fixture1062 : Model -> Model
fixture1062 m =
    { m | f0 = 1062 }


fixture1063 : Message -> Int
fixture1063 message =
    case message of
        Msg0 _ ->
            1

        Msg1 _ ->
            2

        _ ->
            3


fixture1064 : Chain a -> Chain a
fixture1064 x =
    x


fixture1065 : Int -> Int
fixture1065 x =
    let
        delta =
            1065
    in
    (\y -> delta + y) x


fixture1066 : Model -> Model
fixture1066 m =
    { m | f0 = 1066 }


fixture1067 : Message -> Int
fixture1067 message =
    case message of
        Msg0 _ ->
            1

        Msg1 _ ->
            2

        _ ->
            3


fixture1068 : Chain a -> Chain a
fixture1068 x =
    x


fixture1069 : Int -> Int
fixture1069 x =
    let
        delta =
            1069
    in
    (\y -> delta + y) x


fixture1070 : Model -> Model
fixture1070 m =
    { m | f0 = 1070 }


fixture1071 : Message -> Int
fixture1071 message =
    case message of
        Msg0 _ ->
            1

        Msg1 _ ->
            2

        _ ->
            3


fixture1072 : Chain a -> Chain a
fixture1072 x =
    x


fixture1073 : Int -> Int
fixture1073 x =
    let
        delta =
            1073
    in
    (\y -> delta + y) x


fixture1074 : Model -> Model
fixture1074 m =
    { m | f0 = 1074 }


fixture1075 : Message -> Int
fixture1075 message =
    case message of
        Msg0 _ ->
            1

        Msg1 _ ->
            2

        _ ->
            3


fixture1076 : Chain a -> Chain a
fixture1076 x =
    x


fixture1077 : Int -> Int
fixture1077 x =
    let
        delta =
            1077
    in
    (\y -> delta + y) x


fixture1078 : Model -> Model
fixture1078 m =
    { m | f0 = 1078 }


fixture1079 : Message -> Int
fixture1079 message =
    case message of
        Msg0 _ ->
            1

        Msg1 _ ->
            2

        _ ->
            3


fixture1080 : Chain a -> Chain a
fixture1080 x =
    x


fixture1081 : Int -> Int
fixture1081 x =
    let
        delta =
            1081
    in
    (\y -> delta + y) x


fixture1082 : Model -> Model
fixture1082 m =
    { m | f0 = 1082 }


fixture1083 : Message -> Int
fixture1083 message =
    case message of
        Msg0 _ ->
            1

        Msg1 _ ->
            2

        _ ->
            3


fixture1084 : Chain a -> Chain a
fixture1084 x =
    x


fixture1085 : Int -> Int
fixture1085 x =
    let
        delta =
            1085
    in
    (\y -> delta + y) x


fixture1086 : Model -> Model
fixture1086 m =
    { m | f0 = 1086 }


fixture1087 : Message -> Int
fixture1087 message =
    case message of
        Msg0 _ ->
            1

        Msg1 _ ->
            2

        _ ->
            3


fixture1088 : Chain a -> Chain a
fixture1088 x =
    x


fixture1089 : Int -> Int
fixture1089 x =
    let
        delta =
            1089
    in
    (\y -> delta + y) x


fixture1090 : Model -> Model
fixture1090 m =
    { m | f0 = 1090 }


fixture1091 : Message -> Int
fixture1091 message =
    case message of
        Msg0 _ ->
            1

        Msg1 _ ->
            2

        _ ->
            3


fixture1092 : Chain a -> Chain a
fixture1092 x =
    x


fixture1093 : Int -> Int
fixture1093 x =
    let
        delta =
            1093
    in
    (\y -> delta + y) x


fixture1094 : Model -> Model
fixture1094 m =
    { m | f0 = 1094 }


fixture1095 : Message -> Int
fixture1095 message =
    case message of
        Msg0 _ ->
            1

        Msg1 _ ->
            2

        _ ->
            3


fixture1096 : Chain a -> Chain a
fixture1096 x =
    x


fixture1097 : Int -> Int
fixture1097 x =
    let
        delta =
            1097
    in
    (\y -> delta + y) x


fixture1098 : Model -> Model
fixture1098 m =
    { m | f0 = 1098 }


fixture1099 : Message -> Int
fixture1099 message =
    case message of
        Msg0 _ ->
            1

        Msg1 _ ->
            2

        _ ->
            3


fixture1100 : Chain a -> Chain a
fixture1100 x =
    x


fixture1101 : Int -> Int
fixture1101 x =
    let
        delta =
            1101
    in
    (\y -> delta + y) x


fixture1102 : Model -> Model
fixture1102 m =
    { m | f0 = 1102 }


fixture1103 : Message -> Int
fixture1103 message =
    case message of
        Msg0 _ ->
            1

        Msg1 _ ->
            2

        _ ->
            3


fixture1104 : Chain a -> Chain a
fixture1104 x =
    x


fixture1105 : Int -> Int
fixture1105 x =
    let
        delta =
            1105
    in
    (\y -> delta + y) x


fixture1106 : Model -> Model
fixture1106 m =
    { m | f0 = 1106 }


fixture1107 : Message -> Int
fixture1107 message =
    case message of
        Msg0 _ ->
            1

        Msg1 _ ->
            2

        _ ->
            3


fixture1108 : Chain a -> Chain a
fixture1108 x =
    x


fixture1109 : Int -> Int
fixture1109 x =
    let
        delta =
            1109
    in
    (\y -> delta + y) x


fixture1110 : Model -> Model
fixture1110 m =
    { m | f0 = 1110 }


fixture1111 : Message -> Int
fixture1111 message =
    case message of
        Msg0 _ ->
            1

        Msg1 _ ->
            2

        _ ->
            3


fixture1112 : Chain a -> Chain a
fixture1112 x =
    x


fixture1113 : Int -> Int
fixture1113 x =
    let
        delta =
            1113
    in
    (\y -> delta + y) x


fixture1114 : Model -> Model
fixture1114 m =
    { m | f0 = 1114 }


fixture1115 : Message -> Int
fixture1115 message =
    case message of
        Msg0 _ ->
            1

        Msg1 _ ->
            2

        _ ->
            3


fixture1116 : Chain a -> Chain a
fixture1116 x =
    x


fixture1117 : Int -> Int
fixture1117 x =
    let
        delta =
            1117
    in
    (\y -> delta + y) x


fixture1118 : Model -> Model
fixture1118 m =
    { m | f0 = 1118 }


fixture1119 : Message -> Int
fixture1119 message =
    case message of
        Msg0 _ ->
            1

        Msg1 _ ->
            2

        _ ->
            3


fixture1120 : Chain a -> Chain a
fixture1120 x =
    x


fixture1121 : Int -> Int
fixture1121 x =
    let
        delta =
            1121
    in
    (\y -> delta + y) x


fixture1122 : Model -> Model
fixture1122 m =
    { m | f0 = 1122 }


fixture1123 : Message -> Int
fixture1123 message =
    case message of
        Msg0 _ ->
            1

        Msg1 _ ->
            2

        _ ->
            3


fixture1124 : Chain a -> Chain a
fixture1124 x =
    x


fixture1125 : Int -> Int
fixture1125 x =
    let
        delta =
            1125
    in
    (\y -> delta + y) x


fixture1126 : Model -> Model
fixture1126 m =
    { m | f0 = 1126 }


fixture1127 : Message -> Int
fixture1127 message =
    case message of
        Msg0 _ ->
            1

        Msg1 _ ->
            2

        _ ->
            3


fixture1128 : Chain a -> Chain a
fixture1128 x =
    x


fixture1129 : Int -> Int
fixture1129 x =
    let
        delta =
            1129
    in
    (\y -> delta + y) x


fixture1130 : Model -> Model
fixture1130 m =
    { m | f0 = 1130 }


fixture1131 : Message -> Int
fixture1131 message =
    case message of
        Msg0 _ ->
            1

        Msg1 _ ->
            2

        _ ->
            3


fixture1132 : Chain a -> Chain a
fixture1132 x =
    x


fixture1133 : Int -> Int
fixture1133 x =
    let
        delta =
            1133
    in
    (\y -> delta + y) x


fixture1134 : Model -> Model
fixture1134 m =
    { m | f0 = 1134 }


fixture1135 : Message -> Int
fixture1135 message =
    case message of
        Msg0 _ ->
            1

        Msg1 _ ->
            2

        _ ->
            3


fixture1136 : Chain a -> Chain a
fixture1136 x =
    x


fixture1137 : Int -> Int
fixture1137 x =
    let
        delta =
            1137
    in
    (\y -> delta + y) x


fixture1138 : Model -> Model
fixture1138 m =
    { m | f0 = 1138 }


fixture1139 : Message -> Int
fixture1139 message =
    case message of
        Msg0 _ ->
            1

        Msg1 _ ->
            2

        _ ->
            3


fixture1140 : Chain a -> Chain a
fixture1140 x =
    x


fixture1141 : Int -> Int
fixture1141 x =
    let
        delta =
            1141
    in
    (\y -> delta + y) x


fixture1142 : Model -> Model
fixture1142 m =
    { m | f0 = 1142 }


fixture1143 : Message -> Int
fixture1143 message =
    case message of
        Msg0 _ ->
            1

        Msg1 _ ->
            2

        _ ->
            3


fixture1144 : Chain a -> Chain a
fixture1144 x =
    x


fixture1145 : Int -> Int
fixture1145 x =
    let
        delta =
            1145
    in
    (\y -> delta + y) x


fixture1146 : Model -> Model
fixture1146 m =
    { m | f0 = 1146 }


fixture1147 : Message -> Int
fixture1147 message =
    case message of
        Msg0 _ ->
            1

        Msg1 _ ->
            2

        _ ->
            3


fixture1148 : Chain a -> Chain a
fixture1148 x =
    x


fixture1149 : Int -> Int
fixture1149 x =
    let
        delta =
            1149
    in
    (\y -> delta + y) x


fixture1150 : Model -> Model
fixture1150 m =
    { m | f0 = 1150 }


fixture1151 : Message -> Int
fixture1151 message =
    case message of
        Msg0 _ ->
            1

        Msg1 _ ->
            2

        _ ->
            3


fixture1152 : Chain a -> Chain a
fixture1152 x =
    x


fixture1153 : Int -> Int
fixture1153 x =
    let
        delta =
            1153
    in
    (\y -> delta + y) x


fixture1154 : Model -> Model
fixture1154 m =
    { m | f0 = 1154 }


fixture1155 : Message -> Int
fixture1155 message =
    case message of
        Msg0 _ ->
            1

        Msg1 _ ->
            2

        _ ->
            3


fixture1156 : Chain a -> Chain a
fixture1156 x =
    x


fixture1157 : Int -> Int
fixture1157 x =
    let
        delta =
            1157
    in
    (\y -> delta + y) x


fixture1158 : Model -> Model
fixture1158 m =
    { m | f0 = 1158 }


fixture1159 : Message -> Int
fixture1159 message =
    case message of
        Msg0 _ ->
            1

        Msg1 _ ->
            2

        _ ->
            3


fixture1160 : Chain a -> Chain a
fixture1160 x =
    x


fixture1161 : Int -> Int
fixture1161 x =
    let
        delta =
            1161
    in
    (\y -> delta + y) x


fixture1162 : Model -> Model
fixture1162 m =
    { m | f0 = 1162 }


fixture1163 : Message -> Int
fixture1163 message =
    case message of
        Msg0 _ ->
            1

        Msg1 _ ->
            2

        _ ->
            3


fixture1164 : Chain a -> Chain a
fixture1164 x =
    x


fixture1165 : Int -> Int
fixture1165 x =
    let
        delta =
            1165
    in
    (\y -> delta + y) x


fixture1166 : Model -> Model
fixture1166 m =
    { m | f0 = 1166 }


fixture1167 : Message -> Int
fixture1167 message =
    case message of
        Msg0 _ ->
            1

        Msg1 _ ->
            2

        _ ->
            3


fixture1168 : Chain a -> Chain a
fixture1168 x =
    x


fixture1169 : Int -> Int
fixture1169 x =
    let
        delta =
            1169
    in
    (\y -> delta + y) x


fixture1170 : Model -> Model
fixture1170 m =
    { m | f0 = 1170 }


fixture1171 : Message -> Int
fixture1171 message =
    case message of
        Msg0 _ ->
            1

        Msg1 _ ->
            2

        _ ->
            3


fixture1172 : Chain a -> Chain a
fixture1172 x =
    x


fixture1173 : Int -> Int
fixture1173 x =
    let
        delta =
            1173
    in
    (\y -> delta + y) x


fixture1174 : Model -> Model
fixture1174 m =
    { m | f0 = 1174 }


fixture1175 : Message -> Int
fixture1175 message =
    case message of
        Msg0 _ ->
            1

        Msg1 _ ->
            2

        _ ->
            3


fixture1176 : Chain a -> Chain a
fixture1176 x =
    x


fixture1177 : Int -> Int
fixture1177 x =
    let
        delta =
            1177
    in
    (\y -> delta + y) x


fixture1178 : Model -> Model
fixture1178 m =
    { m | f0 = 1178 }


fixture1179 : Message -> Int
fixture1179 message =
    case message of
        Msg0 _ ->
            1

        Msg1 _ ->
            2

        _ ->
            3


fixture1180 : Chain a -> Chain a
fixture1180 x =
    x


fixture1181 : Int -> Int
fixture1181 x =
    let
        delta =
            1181
    in
    (\y -> delta + y) x


fixture1182 : Model -> Model
fixture1182 m =
    { m | f0 = 1182 }


fixture1183 : Message -> Int
fixture1183 message =
    case message of
        Msg0 _ ->
            1

        Msg1 _ ->
            2

        _ ->
            3


fixture1184 : Chain a -> Chain a
fixture1184 x =
    x


fixture1185 : Int -> Int
fixture1185 x =
    let
        delta =
            1185
    in
    (\y -> delta + y) x


fixture1186 : Model -> Model
fixture1186 m =
    { m | f0 = 1186 }


fixture1187 : Message -> Int
fixture1187 message =
    case message of
        Msg0 _ ->
            1

        Msg1 _ ->
            2

        _ ->
            3


fixture1188 : Chain a -> Chain a
fixture1188 x =
    x


fixture1189 : Int -> Int
fixture1189 x =
    let
        delta =
            1189
    in
    (\y -> delta + y) x


fixture1190 : Model -> Model
fixture1190 m =
    { m | f0 = 1190 }


fixture1191 : Message -> Int
fixture1191 message =
    case message of
        Msg0 _ ->
            1

        Msg1 _ ->
            2

        _ ->
            3


fixture1192 : Chain a -> Chain a
fixture1192 x =
    x


fixture1193 : Int -> Int
fixture1193 x =
    let
        delta =
            1193
    in
    (\y -> delta + y) x


fixture1194 : Model -> Model
fixture1194 m =
    { m | f0 = 1194 }


fixture1195 : Message -> Int
fixture1195 message =
    case message of
        Msg0 _ ->
            1

        Msg1 _ ->
            2

        _ ->
            3


fixture1196 : Chain a -> Chain a
fixture1196 x =
    x


fixture1197 : Int -> Int
fixture1197 x =
    let
        delta =
            1197
    in
    (\y -> delta + y) x


fixture1198 : Model -> Model
fixture1198 m =
    { m | f0 = 1198 }


fixture1199 : Message -> Int
fixture1199 message =
    case message of
        Msg0 _ ->
            1

        Msg1 _ ->
            2

        _ ->
            3


fixture1200 : Chain a -> Chain a
fixture1200 x =
    x


fixture1201 : Int -> Int
fixture1201 x =
    let
        delta =
            1201
    in
    (\y -> delta + y) x


fixture1202 : Model -> Model
fixture1202 m =
    { m | f0 = 1202 }


fixture1203 : Message -> Int
fixture1203 message =
    case message of
        Msg0 _ ->
            1

        Msg1 _ ->
            2

        _ ->
            3


fixture1204 : Chain a -> Chain a
fixture1204 x =
    x


fixture1205 : Int -> Int
fixture1205 x =
    let
        delta =
            1205
    in
    (\y -> delta + y) x


fixture1206 : Model -> Model
fixture1206 m =
    { m | f0 = 1206 }


fixture1207 : Message -> Int
fixture1207 message =
    case message of
        Msg0 _ ->
            1

        Msg1 _ ->
            2

        _ ->
            3


fixture1208 : Chain a -> Chain a
fixture1208 x =
    x


fixture1209 : Int -> Int
fixture1209 x =
    let
        delta =
            1209
    in
    (\y -> delta + y) x


fixture1210 : Model -> Model
fixture1210 m =
    { m | f0 = 1210 }


fixture1211 : Message -> Int
fixture1211 message =
    case message of
        Msg0 _ ->
            1

        Msg1 _ ->
            2

        _ ->
            3


fixture1212 : Chain a -> Chain a
fixture1212 x =
    x


fixture1213 : Int -> Int
fixture1213 x =
    let
        delta =
            1213
    in
    (\y -> delta + y) x


fixture1214 : Model -> Model
fixture1214 m =
    { m | f0 = 1214 }


fixture1215 : Message -> Int
fixture1215 message =
    case message of
        Msg0 _ ->
            1

        Msg1 _ ->
            2

        _ ->
            3


fixture1216 : Chain a -> Chain a
fixture1216 x =
    x


fixture1217 : Int -> Int
fixture1217 x =
    let
        delta =
            1217
    in
    (\y -> delta + y) x


fixture1218 : Model -> Model
fixture1218 m =
    { m | f0 = 1218 }


fixture1219 : Message -> Int
fixture1219 message =
    case message of
        Msg0 _ ->
            1

        Msg1 _ ->
            2

        _ ->
            3


fixture1220 : Chain a -> Chain a
fixture1220 x =
    x


fixture1221 : Int -> Int
fixture1221 x =
    let
        delta =
            1221
    in
    (\y -> delta + y) x


fixture1222 : Model -> Model
fixture1222 m =
    { m | f0 = 1222 }


fixture1223 : Message -> Int
fixture1223 message =
    case message of
        Msg0 _ ->
            1

        Msg1 _ ->
            2

        _ ->
            3


fixture1224 : Chain a -> Chain a
fixture1224 x =
    x


fixture1225 : Int -> Int
fixture1225 x =
    let
        delta =
            1225
    in
    (\y -> delta + y) x


fixture1226 : Model -> Model
fixture1226 m =
    { m | f0 = 1226 }


fixture1227 : Message -> Int
fixture1227 message =
    case message of
        Msg0 _ ->
            1

        Msg1 _ ->
            2

        _ ->
            3


fixture1228 : Chain a -> Chain a
fixture1228 x =
    x


fixture1229 : Int -> Int
fixture1229 x =
    let
        delta =
            1229
    in
    (\y -> delta + y) x


fixture1230 : Model -> Model
fixture1230 m =
    { m | f0 = 1230 }


fixture1231 : Message -> Int
fixture1231 message =
    case message of
        Msg0 _ ->
            1

        Msg1 _ ->
            2

        _ ->
            3


fixture1232 : Chain a -> Chain a
fixture1232 x =
    x


fixture1233 : Int -> Int
fixture1233 x =
    let
        delta =
            1233
    in
    (\y -> delta + y) x


fixture1234 : Model -> Model
fixture1234 m =
    { m | f0 = 1234 }


fixture1235 : Message -> Int
fixture1235 message =
    case message of
        Msg0 _ ->
            1

        Msg1 _ ->
            2

        _ ->
            3


fixture1236 : Chain a -> Chain a
fixture1236 x =
    x


fixture1237 : Int -> Int
fixture1237 x =
    let
        delta =
            1237
    in
    (\y -> delta + y) x


fixture1238 : Model -> Model
fixture1238 m =
    { m | f0 = 1238 }


fixture1239 : Message -> Int
fixture1239 message =
    case message of
        Msg0 _ ->
            1

        Msg1 _ ->
            2

        _ ->
            3


fixture1240 : Chain a -> Chain a
fixture1240 x =
    x


fixture1241 : Int -> Int
fixture1241 x =
    let
        delta =
            1241
    in
    (\y -> delta + y) x


fixture1242 : Model -> Model
fixture1242 m =
    { m | f0 = 1242 }


fixture1243 : Message -> Int
fixture1243 message =
    case message of
        Msg0 _ ->
            1

        Msg1 _ ->
            2

        _ ->
            3


fixture1244 : Chain a -> Chain a
fixture1244 x =
    x


fixture1245 : Int -> Int
fixture1245 x =
    let
        delta =
            1245
    in
    (\y -> delta + y) x


fixture1246 : Model -> Model
fixture1246 m =
    { m | f0 = 1246 }


fixture1247 : Message -> Int
fixture1247 message =
    case message of
        Msg0 _ ->
            1

        Msg1 _ ->
            2

        _ ->
            3


fixture1248 : Chain a -> Chain a
fixture1248 x =
    x


fixture1249 : Int -> Int
fixture1249 x =
    let
        delta =
            1249
    in
    (\y -> delta + y) x


fixture1250 : Model -> Model
fixture1250 m =
    { m | f0 = 1250 }


fixture1251 : Message -> Int
fixture1251 message =
    case message of
        Msg0 _ ->
            1

        Msg1 _ ->
            2

        _ ->
            3


fixture1252 : Chain a -> Chain a
fixture1252 x =
    x


fixture1253 : Int -> Int
fixture1253 x =
    let
        delta =
            1253
    in
    (\y -> delta + y) x


fixture1254 : Model -> Model
fixture1254 m =
    { m | f0 = 1254 }


fixture1255 : Message -> Int
fixture1255 message =
    case message of
        Msg0 _ ->
            1

        Msg1 _ ->
            2

        _ ->
            3


fixture1256 : Chain a -> Chain a
fixture1256 x =
    x


fixture1257 : Int -> Int
fixture1257 x =
    let
        delta =
            1257
    in
    (\y -> delta + y) x


fixture1258 : Model -> Model
fixture1258 m =
    { m | f0 = 1258 }


fixture1259 : Message -> Int
fixture1259 message =
    case message of
        Msg0 _ ->
            1

        Msg1 _ ->
            2

        _ ->
            3


fixture1260 : Chain a -> Chain a
fixture1260 x =
    x


fixture1261 : Int -> Int
fixture1261 x =
    let
        delta =
            1261
    in
    (\y -> delta + y) x


fixture1262 : Model -> Model
fixture1262 m =
    { m | f0 = 1262 }


fixture1263 : Message -> Int
fixture1263 message =
    case message of
        Msg0 _ ->
            1

        Msg1 _ ->
            2

        _ ->
            3


fixture1264 : Chain a -> Chain a
fixture1264 x =
    x


fixture1265 : Int -> Int
fixture1265 x =
    let
        delta =
            1265
    in
    (\y -> delta + y) x


fixture1266 : Model -> Model
fixture1266 m =
    { m | f0 = 1266 }


fixture1267 : Message -> Int
fixture1267 message =
    case message of
        Msg0 _ ->
            1

        Msg1 _ ->
            2

        _ ->
            3


fixture1268 : Chain a -> Chain a
fixture1268 x =
    x


fixture1269 : Int -> Int
fixture1269 x =
    let
        delta =
            1269
    in
    (\y -> delta + y) x


fixture1270 : Model -> Model
fixture1270 m =
    { m | f0 = 1270 }


fixture1271 : Message -> Int
fixture1271 message =
    case message of
        Msg0 _ ->
            1

        Msg1 _ ->
            2

        _ ->
            3


fixture1272 : Chain a -> Chain a
fixture1272 x =
    x


fixture1273 : Int -> Int
fixture1273 x =
    let
        delta =
            1273
    in
    (\y -> delta + y) x


fixture1274 : Model -> Model
fixture1274 m =
    { m | f0 = 1274 }


fixture1275 : Message -> Int
fixture1275 message =
    case message of
        Msg0 _ ->
            1

        Msg1 _ ->
            2

        _ ->
            3


fixture1276 : Chain a -> Chain a
fixture1276 x =
    x


fixture1277 : Int -> Int
fixture1277 x =
    let
        delta =
            1277
    in
    (\y -> delta + y) x


fixture1278 : Model -> Model
fixture1278 m =
    { m | f0 = 1278 }


fixture1279 : Message -> Int
fixture1279 message =
    case message of
        Msg0 _ ->
            1

        Msg1 _ ->
            2

        _ ->
            3


fixture1280 : Chain a -> Chain a
fixture1280 x =
    x


fixture1281 : Int -> Int
fixture1281 x =
    let
        delta =
            1281
    in
    (\y -> delta + y) x


fixture1282 : Model -> Model
fixture1282 m =
    { m | f0 = 1282 }


fixture1283 : Message -> Int
fixture1283 message =
    case message of
        Msg0 _ ->
            1

        Msg1 _ ->
            2

        _ ->
            3


fixture1284 : Chain a -> Chain a
fixture1284 x =
    x


fixture1285 : Int -> Int
fixture1285 x =
    let
        delta =
            1285
    in
    (\y -> delta + y) x


fixture1286 : Model -> Model
fixture1286 m =
    { m | f0 = 1286 }


fixture1287 : Message -> Int
fixture1287 message =
    case message of
        Msg0 _ ->
            1

        Msg1 _ ->
            2

        _ ->
            3


fixture1288 : Chain a -> Chain a
fixture1288 x =
    x


fixture1289 : Int -> Int
fixture1289 x =
    let
        delta =
            1289
    in
    (\y -> delta + y) x


fixture1290 : Model -> Model
fixture1290 m =
    { m | f0 = 1290 }


fixture1291 : Message -> Int
fixture1291 message =
    case message of
        Msg0 _ ->
            1

        Msg1 _ ->
            2

        _ ->
            3


fixture1292 : Chain a -> Chain a
fixture1292 x =
    x


fixture1293 : Int -> Int
fixture1293 x =
    let
        delta =
            1293
    in
    (\y -> delta + y) x


fixture1294 : Model -> Model
fixture1294 m =
    { m | f0 = 1294 }


fixture1295 : Message -> Int
fixture1295 message =
    case message of
        Msg0 _ ->
            1

        Msg1 _ ->
            2

        _ ->
            3


fixture1296 : Chain a -> Chain a
fixture1296 x =
    x


fixture1297 : Int -> Int
fixture1297 x =
    let
        delta =
            1297
    in
    (\y -> delta + y) x


fixture1298 : Model -> Model
fixture1298 m =
    { m | f0 = 1298 }


fixture1299 : Message -> Int
fixture1299 message =
    case message of
        Msg0 _ ->
            1

        Msg1 _ ->
            2

        _ ->
            3


fixture1300 : Chain a -> Chain a
fixture1300 x =
    x


fixture1301 : Int -> Int
fixture1301 x =
    let
        delta =
            1301
    in
    (\y -> delta + y) x


fixture1302 : Model -> Model
fixture1302 m =
    { m | f0 = 1302 }


fixture1303 : Message -> Int
fixture1303 message =
    case message of
        Msg0 _ ->
            1

        Msg1 _ ->
            2

        _ ->
            3


fixture1304 : Chain a -> Chain a
fixture1304 x =
    x


fixture1305 : Int -> Int
fixture1305 x =
    let
        delta =
            1305
    in
    (\y -> delta + y) x


fixture1306 : Model -> Model
fixture1306 m =
    { m | f0 = 1306 }


fixture1307 : Message -> Int
fixture1307 message =
    case message of
        Msg0 _ ->
            1

        Msg1 _ ->
            2

        _ ->
            3


fixture1308 : Chain a -> Chain a
fixture1308 x =
    x


fixture1309 : Int -> Int
fixture1309 x =
    let
        delta =
            1309
    in
    (\y -> delta + y) x


fixture1310 : Model -> Model
fixture1310 m =
    { m | f0 = 1310 }


fixture1311 : Message -> Int
fixture1311 message =
    case message of
        Msg0 _ ->
            1

        Msg1 _ ->
            2

        _ ->
            3


fixture1312 : Chain a -> Chain a
fixture1312 x =
    x


fixture1313 : Int -> Int
fixture1313 x =
    let
        delta =
            1313
    in
    (\y -> delta + y) x


fixture1314 : Model -> Model
fixture1314 m =
    { m | f0 = 1314 }


fixture1315 : Message -> Int
fixture1315 message =
    case message of
        Msg0 _ ->
            1

        Msg1 _ ->
            2

        _ ->
            3


fixture1316 : Chain a -> Chain a
fixture1316 x =
    x


fixture1317 : Int -> Int
fixture1317 x =
    let
        delta =
            1317
    in
    (\y -> delta + y) x


fixture1318 : Model -> Model
fixture1318 m =
    { m | f0 = 1318 }


fixture1319 : Message -> Int
fixture1319 message =
    case message of
        Msg0 _ ->
            1

        Msg1 _ ->
            2

        _ ->
            3


fixture1320 : Chain a -> Chain a
fixture1320 x =
    x


fixture1321 : Int -> Int
fixture1321 x =
    let
        delta =
            1321
    in
    (\y -> delta + y) x


fixture1322 : Model -> Model
fixture1322 m =
    { m | f0 = 1322 }


fixture1323 : Message -> Int
fixture1323 message =
    case message of
        Msg0 _ ->
            1

        Msg1 _ ->
            2

        _ ->
            3


fixture1324 : Chain a -> Chain a
fixture1324 x =
    x


fixture1325 : Int -> Int
fixture1325 x =
    let
        delta =
            1325
    in
    (\y -> delta + y) x


fixture1326 : Model -> Model
fixture1326 m =
    { m | f0 = 1326 }


fixture1327 : Message -> Int
fixture1327 message =
    case message of
        Msg0 _ ->
            1

        Msg1 _ ->
            2

        _ ->
            3


fixture1328 : Chain a -> Chain a
fixture1328 x =
    x


fixture1329 : Int -> Int
fixture1329 x =
    let
        delta =
            1329
    in
    (\y -> delta + y) x


fixture1330 : Model -> Model
fixture1330 m =
    { m | f0 = 1330 }


fixture1331 : Message -> Int
fixture1331 message =
    case message of
        Msg0 _ ->
            1

        Msg1 _ ->
            2

        _ ->
            3


fixture1332 : Chain a -> Chain a
fixture1332 x =
    x


fixture1333 : Int -> Int
fixture1333 x =
    let
        delta =
            1333
    in
    (\y -> delta + y) x


fixture1334 : Model -> Model
fixture1334 m =
    { m | f0 = 1334 }


fixture1335 : Message -> Int
fixture1335 message =
    case message of
        Msg0 _ ->
            1

        Msg1 _ ->
            2

        _ ->
            3


fixture1336 : Chain a -> Chain a
fixture1336 x =
    x


fixture1337 : Int -> Int
fixture1337 x =
    let
        delta =
            1337
    in
    (\y -> delta + y) x


fixture1338 : Model -> Model
fixture1338 m =
    { m | f0 = 1338 }


fixture1339 : Message -> Int
fixture1339 message =
    case message of
        Msg0 _ ->
            1

        Msg1 _ ->
            2

        _ ->
            3


fixture1340 : Chain a -> Chain a
fixture1340 x =
    x


fixture1341 : Int -> Int
fixture1341 x =
    let
        delta =
            1341
    in
    (\y -> delta + y) x


fixture1342 : Model -> Model
fixture1342 m =
    { m | f0 = 1342 }


fixture1343 : Message -> Int
fixture1343 message =
    case message of
        Msg0 _ ->
            1

        Msg1 _ ->
            2

        _ ->
            3


fixture1344 : Chain a -> Chain a
fixture1344 x =
    x


fixture1345 : Int -> Int
fixture1345 x =
    let
        delta =
            1345
    in
    (\y -> delta + y) x


fixture1346 : Model -> Model
fixture1346 m =
    { m | f0 = 1346 }


fixture1347 : Message -> Int
fixture1347 message =
    case message of
        Msg0 _ ->
            1

        Msg1 _ ->
            2

        _ ->
            3


fixture1348 : Chain a -> Chain a
fixture1348 x =
    x


fixture1349 : Int -> Int
fixture1349 x =
    let
        delta =
            1349
    in
    (\y -> delta + y) x


fixture1350 : Model -> Model
fixture1350 m =
    { m | f0 = 1350 }


fixture1351 : Message -> Int
fixture1351 message =
    case message of
        Msg0 _ ->
            1

        Msg1 _ ->
            2

        _ ->
            3


fixture1352 : Chain a -> Chain a
fixture1352 x =
    x


fixture1353 : Int -> Int
fixture1353 x =
    let
        delta =
            1353
    in
    (\y -> delta + y) x


fixture1354 : Model -> Model
fixture1354 m =
    { m | f0 = 1354 }


fixture1355 : Message -> Int
fixture1355 message =
    case message of
        Msg0 _ ->
            1

        Msg1 _ ->
            2

        _ ->
            3


fixture1356 : Chain a -> Chain a
fixture1356 x =
    x


fixture1357 : Int -> Int
fixture1357 x =
    let
        delta =
            1357
    in
    (\y -> delta + y) x


fixture1358 : Model -> Model
fixture1358 m =
    { m | f0 = 1358 }


fixture1359 : Message -> Int
fixture1359 message =
    case message of
        Msg0 _ ->
            1

        Msg1 _ ->
            2

        _ ->
            3


fixture1360 : Chain a -> Chain a
fixture1360 x =
    x


fixture1361 : Int -> Int
fixture1361 x =
    let
        delta =
            1361
    in
    (\y -> delta + y) x


fixture1362 : Model -> Model
fixture1362 m =
    { m | f0 = 1362 }


fixture1363 : Message -> Int
fixture1363 message =
    case message of
        Msg0 _ ->
            1

        Msg1 _ ->
            2

        _ ->
            3


fixture1364 : Chain a -> Chain a
fixture1364 x =
    x


fixture1365 : Int -> Int
fixture1365 x =
    let
        delta =
            1365
    in
    (\y -> delta + y) x


fixture1366 : Model -> Model
fixture1366 m =
    { m | f0 = 1366 }


fixture1367 : Message -> Int
fixture1367 message =
    case message of
        Msg0 _ ->
            1

        Msg1 _ ->
            2

        _ ->
            3


fixture1368 : Chain a -> Chain a
fixture1368 x =
    x


fixture1369 : Int -> Int
fixture1369 x =
    let
        delta =
            1369
    in
    (\y -> delta + y) x


fixture1370 : Model -> Model
fixture1370 m =
    { m | f0 = 1370 }


fixture1371 : Message -> Int
fixture1371 message =
    case message of
        Msg0 _ ->
            1

        Msg1 _ ->
            2

        _ ->
            3


fixture1372 : Chain a -> Chain a
fixture1372 x =
    x


fixture1373 : Int -> Int
fixture1373 x =
    let
        delta =
            1373
    in
    (\y -> delta + y) x


fixture1374 : Model -> Model
fixture1374 m =
    { m | f0 = 1374 }


fixture1375 : Message -> Int
fixture1375 message =
    case message of
        Msg0 _ ->
            1

        Msg1 _ ->
            2

        _ ->
            3


fixture1376 : Chain a -> Chain a
fixture1376 x =
    x


fixture1377 : Int -> Int
fixture1377 x =
    let
        delta =
            1377
    in
    (\y -> delta + y) x


fixture1378 : Model -> Model
fixture1378 m =
    { m | f0 = 1378 }


fixture1379 : Message -> Int
fixture1379 message =
    case message of
        Msg0 _ ->
            1

        Msg1 _ ->
            2

        _ ->
            3


fixture1380 : Chain a -> Chain a
fixture1380 x =
    x


fixture1381 : Int -> Int
fixture1381 x =
    let
        delta =
            1381
    in
    (\y -> delta + y) x


fixture1382 : Model -> Model
fixture1382 m =
    { m | f0 = 1382 }


fixture1383 : Message -> Int
fixture1383 message =
    case message of
        Msg0 _ ->
            1

        Msg1 _ ->
            2

        _ ->
            3


fixture1384 : Chain a -> Chain a
fixture1384 x =
    x


fixture1385 : Int -> Int
fixture1385 x =
    let
        delta =
            1385
    in
    (\y -> delta + y) x


fixture1386 : Model -> Model
fixture1386 m =
    { m | f0 = 1386 }


fixture1387 : Message -> Int
fixture1387 message =
    case message of
        Msg0 _ ->
            1

        Msg1 _ ->
            2

        _ ->
            3


fixture1388 : Chain a -> Chain a
fixture1388 x =
    x


fixture1389 : Int -> Int
fixture1389 x =
    let
        delta =
            1389
    in
    (\y -> delta + y) x


fixture1390 : Model -> Model
fixture1390 m =
    { m | f0 = 1390 }


fixture1391 : Message -> Int
fixture1391 message =
    case message of
        Msg0 _ ->
            1

        Msg1 _ ->
            2

        _ ->
            3


fixture1392 : Chain a -> Chain a
fixture1392 x =
    x


fixture1393 : Int -> Int
fixture1393 x =
    let
        delta =
            1393
    in
    (\y -> delta + y) x


fixture1394 : Model -> Model
fixture1394 m =
    { m | f0 = 1394 }


fixture1395 : Message -> Int
fixture1395 message =
    case message of
        Msg0 _ ->
            1

        Msg1 _ ->
            2

        _ ->
            3


fixture1396 : Chain a -> Chain a
fixture1396 x =
    x


fixture1397 : Int -> Int
fixture1397 x =
    let
        delta =
            1397
    in
    (\y -> delta + y) x


fixture1398 : Model -> Model
fixture1398 m =
    { m | f0 = 1398 }


fixture1399 : Message -> Int
fixture1399 message =
    case message of
        Msg0 _ ->
            1

        Msg1 _ ->
            2

        _ ->
            3


fixture1400 : Chain a -> Chain a
fixture1400 x =
    x


fixture1401 : Int -> Int
fixture1401 x =
    let
        delta =
            1401
    in
    (\y -> delta + y) x


fixture1402 : Model -> Model
fixture1402 m =
    { m | f0 = 1402 }


fixture1403 : Message -> Int
fixture1403 message =
    case message of
        Msg0 _ ->
            1

        Msg1 _ ->
            2

        _ ->
            3


fixture1404 : Chain a -> Chain a
fixture1404 x =
    x


fixture1405 : Int -> Int
fixture1405 x =
    let
        delta =
            1405
    in
    (\y -> delta + y) x


fixture1406 : Model -> Model
fixture1406 m =
    { m | f0 = 1406 }


fixture1407 : Message -> Int
fixture1407 message =
    case message of
        Msg0 _ ->
            1

        Msg1 _ ->
            2

        _ ->
            3


fixture1408 : Chain a -> Chain a
fixture1408 x =
    x


fixture1409 : Int -> Int
fixture1409 x =
    let
        delta =
            1409
    in
    (\y -> delta + y) x


fixture1410 : Model -> Model
fixture1410 m =
    { m | f0 = 1410 }


fixture1411 : Message -> Int
fixture1411 message =
    case message of
        Msg0 _ ->
            1

        Msg1 _ ->
            2

        _ ->
            3


fixture1412 : Chain a -> Chain a
fixture1412 x =
    x


fixture1413 : Int -> Int
fixture1413 x =
    let
        delta =
            1413
    in
    (\y -> delta + y) x


fixture1414 : Model -> Model
fixture1414 m =
    { m | f0 = 1414 }


fixture1415 : Message -> Int
fixture1415 message =
    case message of
        Msg0 _ ->
            1

        Msg1 _ ->
            2

        _ ->
            3


fixture1416 : Chain a -> Chain a
fixture1416 x =
    x


fixture1417 : Int -> Int
fixture1417 x =
    let
        delta =
            1417
    in
    (\y -> delta + y) x


fixture1418 : Model -> Model
fixture1418 m =
    { m | f0 = 1418 }


fixture1419 : Message -> Int
fixture1419 message =
    case message of
        Msg0 _ ->
            1

        Msg1 _ ->
            2

        _ ->
            3


fixture1420 : Chain a -> Chain a
fixture1420 x =
    x


fixture1421 : Int -> Int
fixture1421 x =
    let
        delta =
            1421
    in
    (\y -> delta + y) x


fixture1422 : Model -> Model
fixture1422 m =
    { m | f0 = 1422 }


fixture1423 : Message -> Int
fixture1423 message =
    case message of
        Msg0 _ ->
            1

        Msg1 _ ->
            2

        _ ->
            3


fixture1424 : Chain a -> Chain a
fixture1424 x =
    x


fixture1425 : Int -> Int
fixture1425 x =
    let
        delta =
            1425
    in
    (\y -> delta + y) x


fixture1426 : Model -> Model
fixture1426 m =
    { m | f0 = 1426 }


fixture1427 : Message -> Int
fixture1427 message =
    case message of
        Msg0 _ ->
            1

        Msg1 _ ->
            2

        _ ->
            3


fixture1428 : Chain a -> Chain a
fixture1428 x =
    x


fixture1429 : Int -> Int
fixture1429 x =
    let
        delta =
            1429
    in
    (\y -> delta + y) x


fixture1430 : Model -> Model
fixture1430 m =
    { m | f0 = 1430 }


fixture1431 : Message -> Int
fixture1431 message =
    case message of
        Msg0 _ ->
            1

        Msg1 _ ->
            2

        _ ->
            3


fixture1432 : Chain a -> Chain a
fixture1432 x =
    x


fixture1433 : Int -> Int
fixture1433 x =
    let
        delta =
            1433
    in
    (\y -> delta + y) x


fixture1434 : Model -> Model
fixture1434 m =
    { m | f0 = 1434 }


fixture1435 : Message -> Int
fixture1435 message =
    case message of
        Msg0 _ ->
            1

        Msg1 _ ->
            2

        _ ->
            3


fixture1436 : Chain a -> Chain a
fixture1436 x =
    x


fixture1437 : Int -> Int
fixture1437 x =
    let
        delta =
            1437
    in
    (\y -> delta + y) x


fixture1438 : Model -> Model
fixture1438 m =
    { m | f0 = 1438 }


fixture1439 : Message -> Int
fixture1439 message =
    case message of
        Msg0 _ ->
            1

        Msg1 _ ->
            2

        _ ->
            3


fixture1440 : Chain a -> Chain a
fixture1440 x =
    x


fixture1441 : Int -> Int
fixture1441 x =
    let
        delta =
            1441
    in
    (\y -> delta + y) x


fixture1442 : Model -> Model
fixture1442 m =
    { m | f0 = 1442 }


fixture1443 : Message -> Int
fixture1443 message =
    case message of
        Msg0 _ ->
            1

        Msg1 _ ->
            2

        _ ->
            3


fixture1444 : Chain a -> Chain a
fixture1444 x =
    x


fixture1445 : Int -> Int
fixture1445 x =
    let
        delta =
            1445
    in
    (\y -> delta + y) x


fixture1446 : Model -> Model
fixture1446 m =
    { m | f0 = 1446 }


fixture1447 : Message -> Int
fixture1447 message =
    case message of
        Msg0 _ ->
            1

        Msg1 _ ->
            2

        _ ->
            3


fixture1448 : Chain a -> Chain a
fixture1448 x =
    x


fixture1449 : Int -> Int
fixture1449 x =
    let
        delta =
            1449
    in
    (\y -> delta + y) x


fixture1450 : Model -> Model
fixture1450 m =
    { m | f0 = 1450 }


fixture1451 : Message -> Int
fixture1451 message =
    case message of
        Msg0 _ ->
            1

        Msg1 _ ->
            2

        _ ->
            3


fixture1452 : Chain a -> Chain a
fixture1452 x =
    x


fixture1453 : Int -> Int
fixture1453 x =
    let
        delta =
            1453
    in
    (\y -> delta + y) x


fixture1454 : Model -> Model
fixture1454 m =
    { m | f0 = 1454 }


fixture1455 : Message -> Int
fixture1455 message =
    case message of
        Msg0 _ ->
            1

        Msg1 _ ->
            2

        _ ->
            3


fixture1456 : Chain a -> Chain a
fixture1456 x =
    x


fixture1457 : Int -> Int
fixture1457 x =
    let
        delta =
            1457
    in
    (\y -> delta + y) x


fixture1458 : Model -> Model
fixture1458 m =
    { m | f0 = 1458 }


fixture1459 : Message -> Int
fixture1459 message =
    case message of
        Msg0 _ ->
            1

        Msg1 _ ->
            2

        _ ->
            3


fixture1460 : Chain a -> Chain a
fixture1460 x =
    x


fixture1461 : Int -> Int
fixture1461 x =
    let
        delta =
            1461
    in
    (\y -> delta + y) x


fixture1462 : Model -> Model
fixture1462 m =
    { m | f0 = 1462 }


fixture1463 : Message -> Int
fixture1463 message =
    case message of
        Msg0 _ ->
            1

        Msg1 _ ->
            2

        _ ->
            3


fixture1464 : Chain a -> Chain a
fixture1464 x =
    x


fixture1465 : Int -> Int
fixture1465 x =
    let
        delta =
            1465
    in
    (\y -> delta + y) x


fixture1466 : Model -> Model
fixture1466 m =
    { m | f0 = 1466 }


fixture1467 : Message -> Int
fixture1467 message =
    case message of
        Msg0 _ ->
            1

        Msg1 _ ->
            2

        _ ->
            3


fixture1468 : Chain a -> Chain a
fixture1468 x =
    x


fixture1469 : Int -> Int
fixture1469 x =
    let
        delta =
            1469
    in
    (\y -> delta + y) x


fixture1470 : Model -> Model
fixture1470 m =
    { m | f0 = 1470 }


fixture1471 : Message -> Int
fixture1471 message =
    case message of
        Msg0 _ ->
            1

        Msg1 _ ->
            2

        _ ->
            3


fixture1472 : Chain a -> Chain a
fixture1472 x =
    x


fixture1473 : Int -> Int
fixture1473 x =
    let
        delta =
            1473
    in
    (\y -> delta + y) x


fixture1474 : Model -> Model
fixture1474 m =
    { m | f0 = 1474 }


fixture1475 : Message -> Int
fixture1475 message =
    case message of
        Msg0 _ ->
            1

        Msg1 _ ->
            2

        _ ->
            3


fixture1476 : Chain a -> Chain a
fixture1476 x =
    x


fixture1477 : Int -> Int
fixture1477 x =
    let
        delta =
            1477
    in
    (\y -> delta + y) x


fixture1478 : Model -> Model
fixture1478 m =
    { m | f0 = 1478 }


fixture1479 : Message -> Int
fixture1479 message =
    case message of
        Msg0 _ ->
            1

        Msg1 _ ->
            2

        _ ->
            3


fixture1480 : Chain a -> Chain a
fixture1480 x =
    x


fixture1481 : Int -> Int
fixture1481 x =
    let
        delta =
            1481
    in
    (\y -> delta + y) x


fixture1482 : Model -> Model
fixture1482 m =
    { m | f0 = 1482 }


fixture1483 : Message -> Int
fixture1483 message =
    case message of
        Msg0 _ ->
            1

        Msg1 _ ->
            2

        _ ->
            3


fixture1484 : Chain a -> Chain a
fixture1484 x =
    x


fixture1485 : Int -> Int
fixture1485 x =
    let
        delta =
            1485
    in
    (\y -> delta + y) x


fixture1486 : Model -> Model
fixture1486 m =
    { m | f0 = 1486 }


fixture1487 : Message -> Int
fixture1487 message =
    case message of
        Msg0 _ ->
            1

        Msg1 _ ->
            2

        _ ->
            3


fixture1488 : Chain a -> Chain a
fixture1488 x =
    x


fixture1489 : Int -> Int
fixture1489 x =
    let
        delta =
            1489
    in
    (\y -> delta + y) x


fixture1490 : Model -> Model
fixture1490 m =
    { m | f0 = 1490 }


fixture1491 : Message -> Int
fixture1491 message =
    case message of
        Msg0 _ ->
            1

        Msg1 _ ->
            2

        _ ->
            3


fixture1492 : Chain a -> Chain a
fixture1492 x =
    x


fixture1493 : Int -> Int
fixture1493 x =
    let
        delta =
            1493
    in
    (\y -> delta + y) x


fixture1494 : Model -> Model
fixture1494 m =
    { m | f0 = 1494 }


fixture1495 : Message -> Int
fixture1495 message =
    case message of
        Msg0 _ ->
            1

        Msg1 _ ->
            2

        _ ->
            3


fixture1496 : Chain a -> Chain a
fixture1496 x =
    x


fixture1497 : Int -> Int
fixture1497 x =
    let
        delta =
            1497
    in
    (\y -> delta + y) x


fixture1498 : Model -> Model
fixture1498 m =
    { m | f0 = 1498 }


fixture1499 : Message -> Int
fixture1499 message =
    case message of
        Msg0 _ ->
            1

        Msg1 _ ->
            2

        _ ->
            3


fixture1500 : Chain a -> Chain a
fixture1500 x =
    x


fixture1501 : Int -> Int
fixture1501 x =
    let
        delta =
            1501
    in
    (\y -> delta + y) x


fixture1502 : Model -> Model
fixture1502 m =
    { m | f0 = 1502 }


fixture1503 : Message -> Int
fixture1503 message =
    case message of
        Msg0 _ ->
            1

        Msg1 _ ->
            2

        _ ->
            3


fixture1504 : Chain a -> Chain a
fixture1504 x =
    x


fixture1505 : Int -> Int
fixture1505 x =
    let
        delta =
            1505
    in
    (\y -> delta + y) x


fixture1506 : Model -> Model
fixture1506 m =
    { m | f0 = 1506 }


fixture1507 : Message -> Int
fixture1507 message =
    case message of
        Msg0 _ ->
            1

        Msg1 _ ->
            2

        _ ->
            3


fixture1508 : Chain a -> Chain a
fixture1508 x =
    x


fixture1509 : Int -> Int
fixture1509 x =
    let
        delta =
            1509
    in
    (\y -> delta + y) x


fixture1510 : Model -> Model
fixture1510 m =
    { m | f0 = 1510 }


fixture1511 : Message -> Int
fixture1511 message =
    case message of
        Msg0 _ ->
            1

        Msg1 _ ->
            2

        _ ->
            3


fixture1512 : Chain a -> Chain a
fixture1512 x =
    x


fixture1513 : Int -> Int
fixture1513 x =
    let
        delta =
            1513
    in
    (\y -> delta + y) x


fixture1514 : Model -> Model
fixture1514 m =
    { m | f0 = 1514 }


fixture1515 : Message -> Int
fixture1515 message =
    case message of
        Msg0 _ ->
            1

        Msg1 _ ->
            2

        _ ->
            3


fixture1516 : Chain a -> Chain a
fixture1516 x =
    x


fixture1517 : Int -> Int
fixture1517 x =
    let
        delta =
            1517
    in
    (\y -> delta + y) x


fixture1518 : Model -> Model
fixture1518 m =
    { m | f0 = 1518 }


fixture1519 : Message -> Int
fixture1519 message =
    case message of
        Msg0 _ ->
            1

        Msg1 _ ->
            2

        _ ->
            3


fixture1520 : Chain a -> Chain a
fixture1520 x =
    x


fixture1521 : Int -> Int
fixture1521 x =
    let
        delta =
            1521
    in
    (\y -> delta + y) x


fixture1522 : Model -> Model
fixture1522 m =
    { m | f0 = 1522 }


fixture1523 : Message -> Int
fixture1523 message =
    case message of
        Msg0 _ ->
            1

        Msg1 _ ->
            2

        _ ->
            3


fixture1524 : Chain a -> Chain a
fixture1524 x =
    x


fixture1525 : Int -> Int
fixture1525 x =
    let
        delta =
            1525
    in
    (\y -> delta + y) x


fixture1526 : Model -> Model
fixture1526 m =
    { m | f0 = 1526 }


fixture1527 : Message -> Int
fixture1527 message =
    case message of
        Msg0 _ ->
            1

        Msg1 _ ->
            2

        _ ->
            3


fixture1528 : Chain a -> Chain a
fixture1528 x =
    x


fixture1529 : Int -> Int
fixture1529 x =
    let
        delta =
            1529
    in
    (\y -> delta + y) x


fixture1530 : Model -> Model
fixture1530 m =
    { m | f0 = 1530 }


fixture1531 : Message -> Int
fixture1531 message =
    case message of
        Msg0 _ ->
            1

        Msg1 _ ->
            2

        _ ->
            3


fixture1532 : Chain a -> Chain a
fixture1532 x =
    x


fixture1533 : Int -> Int
fixture1533 x =
    let
        delta =
            1533
    in
    (\y -> delta + y) x


fixture1534 : Model -> Model
fixture1534 m =
    { m | f0 = 1534 }


fixture1535 : Message -> Int
fixture1535 message =
    case message of
        Msg0 _ ->
            1

        Msg1 _ ->
            2

        _ ->
            3


fixture1536 : Chain a -> Chain a
fixture1536 x =
    x


fixture1537 : Int -> Int
fixture1537 x =
    let
        delta =
            1537
    in
    (\y -> delta + y) x


fixture1538 : Model -> Model
fixture1538 m =
    { m | f0 = 1538 }


fixture1539 : Message -> Int
fixture1539 message =
    case message of
        Msg0 _ ->
            1

        Msg1 _ ->
            2

        _ ->
            3


fixture1540 : Chain a -> Chain a
fixture1540 x =
    x


fixture1541 : Int -> Int
fixture1541 x =
    let
        delta =
            1541
    in
    (\y -> delta + y) x


fixture1542 : Model -> Model
fixture1542 m =
    { m | f0 = 1542 }


fixture1543 : Message -> Int
fixture1543 message =
    case message of
        Msg0 _ ->
            1

        Msg1 _ ->
            2

        _ ->
            3


fixture1544 : Chain a -> Chain a
fixture1544 x =
    x


fixture1545 : Int -> Int
fixture1545 x =
    let
        delta =
            1545
    in
    (\y -> delta + y) x


fixture1546 : Model -> Model
fixture1546 m =
    { m | f0 = 1546 }


fixture1547 : Message -> Int
fixture1547 message =
    case message of
        Msg0 _ ->
            1

        Msg1 _ ->
            2

        _ ->
            3


fixture1548 : Chain a -> Chain a
fixture1548 x =
    x


fixture1549 : Int -> Int
fixture1549 x =
    let
        delta =
            1549
    in
    (\y -> delta + y) x


fixture1550 : Model -> Model
fixture1550 m =
    { m | f0 = 1550 }


fixture1551 : Message -> Int
fixture1551 message =
    case message of
        Msg0 _ ->
            1

        Msg1 _ ->
            2

        _ ->
            3


fixture1552 : Chain a -> Chain a
fixture1552 x =
    x


fixture1553 : Int -> Int
fixture1553 x =
    let
        delta =
            1553
    in
    (\y -> delta + y) x


fixture1554 : Model -> Model
fixture1554 m =
    { m | f0 = 1554 }


fixture1555 : Message -> Int
fixture1555 message =
    case message of
        Msg0 _ ->
            1

        Msg1 _ ->
            2

        _ ->
            3


fixture1556 : Chain a -> Chain a
fixture1556 x =
    x


fixture1557 : Int -> Int
fixture1557 x =
    let
        delta =
            1557
    in
    (\y -> delta + y) x


fixture1558 : Model -> Model
fixture1558 m =
    { m | f0 = 1558 }


fixture1559 : Message -> Int
fixture1559 message =
    case message of
        Msg0 _ ->
            1

        Msg1 _ ->
            2

        _ ->
            3


fixture1560 : Chain a -> Chain a
fixture1560 x =
    x


fixture1561 : Int -> Int
fixture1561 x =
    let
        delta =
            1561
    in
    (\y -> delta + y) x


fixture1562 : Model -> Model
fixture1562 m =
    { m | f0 = 1562 }


fixture1563 : Message -> Int
fixture1563 message =
    case message of
        Msg0 _ ->
            1

        Msg1 _ ->
            2

        _ ->
            3


fixture1564 : Chain a -> Chain a
fixture1564 x =
    x


fixture1565 : Int -> Int
fixture1565 x =
    let
        delta =
            1565
    in
    (\y -> delta + y) x


fixture1566 : Model -> Model
fixture1566 m =
    { m | f0 = 1566 }


fixture1567 : Message -> Int
fixture1567 message =
    case message of
        Msg0 _ ->
            1

        Msg1 _ ->
            2

        _ ->
            3


fixture1568 : Chain a -> Chain a
fixture1568 x =
    x


fixture1569 : Int -> Int
fixture1569 x =
    let
        delta =
            1569
    in
    (\y -> delta + y) x


fixture1570 : Model -> Model
fixture1570 m =
    { m | f0 = 1570 }


fixture1571 : Message -> Int
fixture1571 message =
    case message of
        Msg0 _ ->
            1

        Msg1 _ ->
            2

        _ ->
            3


fixture1572 : Chain a -> Chain a
fixture1572 x =
    x


fixture1573 : Int -> Int
fixture1573 x =
    let
        delta =
            1573
    in
    (\y -> delta + y) x


fixture1574 : Model -> Model
fixture1574 m =
    { m | f0 = 1574 }


fixture1575 : Message -> Int
fixture1575 message =
    case message of
        Msg0 _ ->
            1

        Msg1 _ ->
            2

        _ ->
            3


fixture1576 : Chain a -> Chain a
fixture1576 x =
    x


fixture1577 : Int -> Int
fixture1577 x =
    let
        delta =
            1577
    in
    (\y -> delta + y) x


fixture1578 : Model -> Model
fixture1578 m =
    { m | f0 = 1578 }


fixture1579 : Message -> Int
fixture1579 message =
    case message of
        Msg0 _ ->
            1

        Msg1 _ ->
            2

        _ ->
            3


fixture1580 : Chain a -> Chain a
fixture1580 x =
    x


fixture1581 : Int -> Int
fixture1581 x =
    let
        delta =
            1581
    in
    (\y -> delta + y) x


fixture1582 : Model -> Model
fixture1582 m =
    { m | f0 = 1582 }


fixture1583 : Message -> Int
fixture1583 message =
    case message of
        Msg0 _ ->
            1

        Msg1 _ ->
            2

        _ ->
            3


fixture1584 : Chain a -> Chain a
fixture1584 x =
    x


fixture1585 : Int -> Int
fixture1585 x =
    let
        delta =
            1585
    in
    (\y -> delta + y) x


fixture1586 : Model -> Model
fixture1586 m =
    { m | f0 = 1586 }


fixture1587 : Message -> Int
fixture1587 message =
    case message of
        Msg0 _ ->
            1

        Msg1 _ ->
            2

        _ ->
            3


fixture1588 : Chain a -> Chain a
fixture1588 x =
    x


fixture1589 : Int -> Int
fixture1589 x =
    let
        delta =
            1589
    in
    (\y -> delta + y) x


fixture1590 : Model -> Model
fixture1590 m =
    { m | f0 = 1590 }


fixture1591 : Message -> Int
fixture1591 message =
    case message of
        Msg0 _ ->
            1

        Msg1 _ ->
            2

        _ ->
            3


fixture1592 : Chain a -> Chain a
fixture1592 x =
    x


fixture1593 : Int -> Int
fixture1593 x =
    let
        delta =
            1593
    in
    (\y -> delta + y) x


fixture1594 : Model -> Model
fixture1594 m =
    { m | f0 = 1594 }


fixture1595 : Message -> Int
fixture1595 message =
    case message of
        Msg0 _ ->
            1

        Msg1 _ ->
            2

        _ ->
            3


fixture1596 : Chain a -> Chain a
fixture1596 x =
    x


fixture1597 : Int -> Int
fixture1597 x =
    let
        delta =
            1597
    in
    (\y -> delta + y) x


fixture1598 : Model -> Model
fixture1598 m =
    { m | f0 = 1598 }


fixture1599 : Message -> Int
fixture1599 message =
    case message of
        Msg0 _ ->
            1

        Msg1 _ ->
            2

        _ ->
            3



-- End fixture
