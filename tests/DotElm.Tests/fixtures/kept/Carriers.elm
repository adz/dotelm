module Carriers exposing
    ( Codec
    , Cont
    , Loop(..)
    , Pair
    , Phantom
    , Swap
    , Writer
    , codec
    , cont
    , contramap
    , encode
    , fold
    , handOver
    , loop
    , pair
    , phantom
    , readerOf
    , recast
    , run
    , second
    , swap
    , swapBack
    , writeAll
    , writer
    , writerRead
    )

{-| Types that carry what works on values of another type, and show none of it.
-}

import Json.Decode as Decode exposing (Decoder)
import Json.Encode as Encode



-- GIVES AND TAKES


type Codec item
    = Codec (Decoder item) (item -> Encode.Value)


codec : Decoder a -> (a -> Encode.Value) -> Codec a
codec =
    Codec


encode : Codec a -> a -> Encode.Value
encode (Codec _ write) item =
    write item


readerOf : Codec a -> Decoder a
readerOf (Codec decoder _) =
    decoder



-- ONLY TAKES


type Writer item
    = Writer (item -> Encode.Value)


writer : (a -> Encode.Value) -> Writer a
writer =
    Writer


contramap : (b -> a) -> Writer a -> Writer b
contramap change (Writer write) =
    Writer (change >> write)


writeAll : Writer a -> List a -> Encode.Value
writeAll (Writer write) items =
    items |> List.map write |> Encode.list identity


writerRead : Decoder a -> (a -> Encode.Value) -> Decoder (Writer a)
writerRead _ write =
    Decode.succeed (Writer write)



-- GIVES IT TO A FUNCTION THAT IT IS GIVEN


type Cont item made
    = Cont ((item -> Decoder made) -> Decoder made)


cont : ((item -> Decoder made) -> Decoder made) -> Cont item made
cont =
    Cont


run : Cont item made -> (item -> Decoder made) -> Decoder made
run (Cont start) next =
    start next


handOver : ((item -> Decoder made) -> Decoder made) -> (item -> Decoder made) -> Decoder made
handOver start next =
    start next



-- HAS NONE, OR THE OTHER ONE


type Phantom tag
    = Phantom Int


phantom : Decoder a -> Phantom a
phantom _ =
    Phantom 1


recast : Phantom a -> Decoder a -> Decoder a
recast _ decoder =
    decoder


type Pair a b
    = Pair (Decoder a) (Decoder b)


pair : Decoder a -> Decoder b -> Pair a b
pair =
    Pair


second : Pair a b -> Decoder b
second (Pair _ decoder) =
    decoder


type Swap a b
    = Swap (Pair b a)


swap : Pair a b -> Swap b a
swap =
    Swap


swapBack : Swap a b -> Pair b a
swapBack (Swap both) =
    both



-- GOES ON FROM WHAT IT MADE


type Loop state done
    = Again state
    | Done done


loop : (state -> Decoder (Loop state done)) -> state -> Decoder done
loop step state =
    step state
        |> Decode.andThen
            (\next ->
                case next of
                    Again after ->
                        loop step after

                    Done value ->
                        Decode.succeed value
            )


fold : (item -> state -> state) -> state -> Decoder item -> Decoder state
fold step start decoder =
    Decode.list decoder |> Decode.map (List.foldl step start)
