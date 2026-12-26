# Connection

In the package dotelm/connection. To use it: `dotelm install dotelm/connection`

Sends and receives bytes over TCP, for protocols of your own.

Every number of milliseconds is a limit: when it has passed, the task fails. After a failure, close the connection and
make a new one. Otherwise the rest of a late answer could be taken for the next one.

## Connection

```elm
type alias Connection =
    Raw.Connection
```

## tcp

```elm
tcp : String -> Int -> Int -> Task String Connection
```

`tcp "192.168.1.10" 502 1000` connects to that port within a second.

## send

```elm
send : Int -> List Int -> Connection -> Task String ()
```

Sends bytes, each a number from 0 to 255.

## receive

```elm
receive : Int -> Connection -> Task String (List Int)
```

The bytes that have arrived, and at least one. TCP doesn't keep what was sent together: this can be a part of a
message, or several. `receiveUntil` waits for a whole one.

## receiveUntil

```elm
receiveUntil : Int -> (List Int -> Maybe (Result String answer)) -> Connection -> Task String answer
```

Receives until a function can say what the bytes mean. It gets all bytes so far, and answers `Nothing` while more
have to come. The milliseconds are for everything together, however slowly the bytes come.

## close

```elm
close : Connection -> Task x ()
```

Closes it. Closing twice does nothing, and connections close by themselves when the program ends.
