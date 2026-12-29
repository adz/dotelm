module Connection.Kept exposing (ask)

{-| Asks a device or server one thing at a time, over a kept TCP connection.

@docs ask

-}

import Connection.Keeper as Keeper
import Task exposing (Task)


{-| `ask host port limit request meaning` sends bytes and gives the answer. `meaning` gets all bytes that came so far,
and says `Nothing` while more have to come. `Message.arriving` makes one from a grammar.

  - The first call connects, and later ones use the same connection.
  - Calls to one host and port take turns, and each has its own limit, in milliseconds.
  - After a failure, or when the other side has closed the connection, the next call makes a new one.
  - A call that failed may still have been done: the answer can be lost after the other side did what it was told.

-}
ask : String -> Int -> Int -> List Int -> (List Int -> Maybe (Result String answer)) -> Task String answer
ask =
    needs Connection
    Keeper.ask
