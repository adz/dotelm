module Programs exposing
    ( runArithmetic
    , runArray
    , runDict
    , runDictOfStrings
    , runItems
    , runList
    , runListWithCore
    , runSet
    , runText
    , runTree
    , runUpdate
    )

{-| The four programs of the backend trial, written as its core was. `runListWithCore` uses elm/core's own list functions.
-}

import Array
import Dict
import Set


type Chain a
    = Nil
    | Cons a (Chain a)


reverse : Chain a -> Chain a -> Chain a
reverse items made =
    case items of
        Nil ->
            made

        Cons head tail ->
            reverse tail (Cons head made)


mapLoop : (a -> b) -> Chain a -> Chain b -> Chain b
mapLoop f items made =
    case items of
        Nil ->
            reverse made Nil

        Cons head tail ->
            mapLoop f tail (Cons (f head) made)


filter : (a -> Bool) -> Chain a -> Chain a -> Chain a
filter isGood items made =
    case items of
        Nil ->
            reverse made Nil

        Cons head tail ->
            filter isGood
                tail
                (if isGood head then
                    Cons head made

                 else
                    made
                )


fold : (a -> b -> b) -> b -> Chain a -> b
fold f made items =
    case items of
        Nil ->
            made

        Cons head tail ->
            fold f (f head made) tail


build : Int -> Chain Int -> Chain Int
build n made =
    if n == 0 then
        made

    else
        build (n - 1) (Cons (n - 1) made)


plus : Int -> Int -> Int
plus delta x =
    delta + x


runList : () -> Int
runList _ =
    let
        limit =
            500000

        mapped =
            mapLoop (plus 7) (build 1000000 Nil) Nil
    in
    fold (\item sum -> item + sum) 0 (filter (\item -> item >= limit) mapped Nil)


runListWithCore : () -> Int
runListWithCore _ =
    List.range 0 999999 |> List.map (plus 7) |> List.filter (\item -> item >= 500000) |> List.foldl (+) 0


type Tree a
    = Empty
    | Node Int a (Tree a) (Tree a) Int


height : Tree a -> Int
height tree =
    case tree of
        Empty ->
            0

        Node _ _ _ _ tall ->
            tall


node : Int -> a -> Tree a -> Tree a -> Tree a
node key value left right =
    Node key
        value
        left
        right
        (1
            + (if height left > height right then
                height left

               else
                height right
              )
        )


rotateRight : Tree a -> Tree a
rotateRight tree =
    case tree of
        Node key value (Node leftKey leftValue outer inner _) right _ ->
            node leftKey leftValue outer (node key value inner right)

        _ ->
            tree


rotateLeft : Tree a -> Tree a
rotateLeft tree =
    case tree of
        Node key value left (Node rightKey rightValue inner outer _) _ ->
            node rightKey rightValue (node key value left inner) outer

        _ ->
            tree


leansRight : Tree a -> Bool
leansRight tree =
    case tree of
        Empty ->
            False

        Node _ _ left right _ ->
            height left < height right


leansLeft : Tree a -> Bool
leansLeft tree =
    case tree of
        Empty ->
            False

        Node _ _ left right _ ->
            height right < height left


balance : Tree a -> Tree a
balance tree =
    case tree of
        Empty ->
            tree

        Node key value left right _ ->
            if height left - height right > 1 then
                rotateRight
                    (if leansRight left then
                        node key value (rotateLeft left) right

                     else
                        tree
                    )

            else if height right - height left > 1 then
                rotateLeft
                    (if leansLeft right then
                        node key value left (rotateRight right)

                     else
                        tree
                    )

            else
                tree


insert : Int -> a -> Tree a -> Tree a
insert key value tree =
    case tree of
        Empty ->
            node key value Empty Empty

        Node here old left right _ ->
            balance
                (if key < here then
                    node here old (insert key value left) right

                 else if key > here then
                    node here old left (insert key value right)

                 else
                    node key value left right
                )


lookup : Int -> a -> Tree a -> a
lookup key fallback tree =
    case tree of
        Empty ->
            fallback

        Node here value left right _ ->
            if key == here then
                value

            else
                lookup key
                    fallback
                    (if key < here then
                        left

                     else
                        right
                    )


buildTree : Int -> Tree Int -> Tree Int
buildTree n tree =
    if n == 100000 then
        tree

    else
        buildTree (n + 1) (insert n (n * 3) tree)


lookupAll : Int -> Int -> Tree Int -> Int
lookupAll n sum tree =
    if n == 100000 then
        sum

    else
        lookupAll (n + 1) (sum + lookup n -1 tree) tree


runTree : () -> Int
runTree _ =
    lookupAll 0 0 (buildTree 0 Empty)


type alias Model =
    { f0 : Int, f1 : Int, f2 : Int, f3 : Int, f4 : Int, f5 : Int, f6 : Int, f7 : Int, f8 : Int, f9 : Int, f10 : Int, f11 : Int }


type Message
    = M0 Int
    | M1 Int
    | M2 Int
    | M3 Int
    | M4 Int
    | M5 Int
    | M6 Int
    | M7 Int
    | M8 Int
    | M9 Int
    | M10 Int
    | M11 Int
    | M12 Int
    | M13 Int
    | M14 Int


update : Message -> Model -> Model
update message m =
    case message of
        M0 amount ->
            { m | f0 = m.f0 + amount }

        M1 amount ->
            { m | f1 = m.f1 + amount }

        M2 amount ->
            { m | f2 = m.f2 + amount }

        M3 amount ->
            { m | f3 = m.f3 + amount }

        M4 amount ->
            { m | f4 = m.f4 + amount }

        M5 amount ->
            { m | f5 = m.f5 + amount }

        M6 amount ->
            { m | f6 = m.f6 + amount }

        M7 amount ->
            { m | f7 = m.f7 + amount }

        M8 amount ->
            { m | f8 = m.f8 + amount }

        M9 amount ->
            { m | f9 = m.f9 + amount }

        M10 amount ->
            { m | f10 = m.f10 + amount }

        M11 amount ->
            { m | f11 = m.f11 + amount }

        M12 amount ->
            { m | f0 = m.f0 + amount }

        M13 amount ->
            { m | f1 = m.f1 + amount }

        M14 amount ->
            { m | f2 = m.f2 + amount }


nextMessage : Int -> Message
nextMessage tag =
    case tag of
        0 ->
            M0 1

        1 ->
            M1 1

        2 ->
            M2 1

        3 ->
            M3 1

        4 ->
            M4 1

        5 ->
            M5 1

        6 ->
            M6 1

        7 ->
            M7 1

        8 ->
            M8 1

        9 ->
            M9 1

        10 ->
            M10 1

        11 ->
            M11 1

        12 ->
            M12 1

        13 ->
            M13 1

        _ ->
            M14 1


messages : Int -> Model -> Int
messages n m =
    if n == 1000000 then
        m.f0 + m.f1 + m.f2 + m.f3 + m.f4 + m.f5 + m.f6 + m.f7 + m.f8 + m.f9 + m.f10 + m.f11

    else
        messages (n + 1) (update (nextMessage (remainderBy 15 n)) m)


runUpdate : () -> Int
runUpdate _ =
    messages 0 (Model 0 0 0 0 0 0 0 0 0 0 0 0)


arithmetic : Int -> Int -> Int
arithmetic n sum =
    if n == 0 then
        sum

    else
        arithmetic (n - 1) (sum + remainderBy 1009 (n * 17))


runArithmetic : () -> Int
runArithmetic _ =
    arithmetic 1000000 0


scattered : Int -> Int
scattered n =
    remainderBy 100003 (n * 7919)


runDict : () -> Int
runDict _ =
    let
        filled =
            List.foldl (\n -> Dict.insert (scattered n) n) Dict.empty (List.range 0 99999)

        changed =
            List.foldl (\n -> Dict.update (scattered n) (Maybe.map ((+) 1))) filled (List.range 0 49999)

        found n sum =
            sum + Maybe.withDefault 0 (Dict.get (scattered n) changed)
    in
    List.foldl found 0 (List.range 0 99999) + Dict.foldl (\key _ sum -> sum + key) 0 changed


runDictOfStrings : () -> Int
runDictOfStrings _ =
    let
        keys =
            List.map (\n -> "customer-" ++ String.fromInt (scattered n)) (List.range 0 29999)

        filled =
            List.foldl (\key -> Dict.insert key (String.length key)) Dict.empty keys
    in
    List.foldl (\key sum -> sum + Maybe.withDefault 0 (Dict.get key filled)) 0 keys


runSet : () -> Int
runSet _ =
    let
        set step =
            Set.fromList (List.map (\n -> n * step) (List.range 0 49999))

        both =
            Set.intersect (set 2) (set 3)
    in
    Set.size both + Set.size (Set.union (set 2) (set 3)) + Set.foldl (+) 0 both


runArray : () -> Int
runArray _ =
    let
        filled =
            List.foldl Array.push Array.empty (List.range 0 99999)

        changed =
            List.foldl (\n -> Array.set (scattered n |> remainderBy 100000) n) filled (List.range 0 99999)

        found n sum =
            sum + Maybe.withDefault 0 (Array.get n changed)
    in
    List.foldl found 0 (List.range 0 99999) + Array.foldl (+) 0 (Array.map (\n -> n + 1) filled)


type alias Item =
    { id : Int, title : String, done : Bool, votes : Int }


{-| What most programs do for each message: change one item of a list, then derive a number from all of them.
-}
runItems : () -> Int
runItems _ =
    let
        items =
            List.map (\n -> { id = n, title = "Item " ++ String.fromInt n, done = False, votes = 0 }) (List.range 0 199)

        vote id item =
            if item.id == id then
                { item | votes = item.votes + 1, done = not item.done }

            else
                item

        step n ( current, sum ) =
            let
                changed =
                    List.map (vote (remainderBy 200 n)) current
            in
            ( changed, sum + List.length (List.filter .done changed) )
    in
    Tuple.second (List.foldl step ( items, 0 ) (List.range 0 4999))


runText : () -> Int
runText _ =
    let
        row n =
            String.join "," [ String.fromInt n, "name " ++ String.fromInt n, String.toUpper "city" ]

        text =
            String.join "\n" (List.map row (List.range 0 19999))

        number line =
            String.split "," line |> List.head |> Maybe.andThen String.toInt |> Maybe.withDefault 0
    in
    List.sum (List.map number (String.lines text)) + String.length (String.filter Char.isDigit text)
