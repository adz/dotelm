module Holders exposing (..)

{-| Programs in which values get second holders in every way that the language has. Each keeps old versions, and shows
them all at the end: a program that writes into a value that somebody else has shows something else than one that
copies.
-}

import Array exposing (Array)
import Dict exposing (Dict)
import Set exposing (Set)


type Tree
    = Empty
    | Node Tree Int (Array Int) Tree


type Shape
    = One Tree
    | Two Tree Tree
    | Named { tree : Tree, count : Int }


type Box a
    = Box a a


type alias Model =
    { numbers : Array Int
    , names : Dict Int (Array Int)
    , seen : Set Int
    , tree : Tree
    , shape : Shape
    , inner : { left : Tree, right : Tree, values : Array Int }
    , spare : Maybe Tree
    , pair : ( Array Int, Tree )
    , all : List Tree
    }


next : Int -> Int
next seed =
    modBy 2147483647 (seed * 48271 + 11)


pick : Int -> Int -> Int
pick seed count =
    modBy count (seed // 7)


insert : Int -> Tree -> Tree
insert key tree =
    case tree of
        Empty ->
            Node Empty key (Array.fromList [ key, key + 1 ]) Empty

        Node left here values right ->
            if key < here then
                Node (insert key left) here values right

            else if key > here then
                Node left here values (insert key right)

            else
                Node left here (Array.set 0 (key * 2) (Array.push key values)) right


mirror : Tree -> Tree
mirror tree =
    case tree of
        Empty ->
            tree

        Node left here values right ->
            Node (mirror right) here values (mirror left)


{-| The left part twice, and the whole beside its part.
-}
twice : Tree -> Tree
twice tree =
    case tree of
        Node left here values _ ->
            Node left here values left

        Empty ->
            Empty


grandchild : Tree -> Tree
grandchild tree =
    case tree of
        Node (Node _ _ _ inner) here values right ->
            Node inner here values right

        Node Empty _ _ right ->
            right

        other ->
            other


rotate : Tree -> Tree
rotate tree =
    case tree of
        Node (Node a x u b) y v c ->
            Node a x u (Node b y v c)

        _ ->
            tree


both : Tree -> ( Tree, Tree )
both tree =
    ( insert 5 tree, tree )


size : Tree -> Int
size tree =
    case tree of
        Empty ->
            0

        Node left _ values right ->
            size left + Array.length values + size right


setAll : Int -> Array Int -> Array Int
setAll value numbers =
    List.foldl (\index -> Array.set index (value + index)) numbers (List.range 0 (Array.length numbers))


apply : (a -> a) -> a -> Box a
apply change value =
    Box value (change value)


first : Box a -> a
first (Box one _) =
    one


second : Box a -> a
second (Box _ two) =
    two


step : Int -> Model -> Model
step seed model =
    let
        key =
            pick (next seed) 40

        at =
            pick (next (next seed)) 70
    in
    case pick seed 34 of
        0 ->
            { model | numbers = Array.set at key model.numbers }

        1 ->
            { model | numbers = Array.push key model.numbers }

        2 ->
            { model | names = Dict.insert key model.numbers model.names }

        3 ->
            { model | names = Dict.update key (Maybe.map (Array.set 0 at)) model.names }

        4 ->
            { model | names = Dict.remove key model.names }

        5 ->
            { model | seen = Set.insert at model.seen }

        6 ->
            { model | tree = insert key model.tree }

        7 ->
            { model | tree = insert key model.tree, spare = Just model.tree }

        8 ->
            { model | shape = Two model.tree (insert at model.tree) }

        9 ->
            case model.shape of
                One tree ->
                    { model | shape = Two tree (insert key tree), tree = tree }

                Two left right ->
                    { model | shape = Named { tree = insert key left, count = size left }, tree = right }

                Named named ->
                    { model | shape = One named.tree, tree = insert key named.tree }

        10 ->
            { model | inner = model.inner |> (\inner -> { inner | left = insert key inner.right }) }

        11 ->
            let
                inner =
                    model.inner
            in
            { model | inner = { inner | left = inner.right, right = insert at inner.left } }

        12 ->
            { model | tree = twice model.tree }

        13 ->
            { model | tree = mirror model.tree }

        14 ->
            { model | tree = rotate (rotate model.tree) }

        15 ->
            { model | tree = grandchild model.tree }

        16 ->
            let
                ( changed, old ) =
                    both model.tree
            in
            { model | tree = insert at changed, spare = Just old }

        17 ->
            case model.spare of
                Just tree ->
                    { model | spare = Just (insert key tree), tree = tree }

                Nothing ->
                    { model | spare = Just Empty }

        18 ->
            { model | pair = ( Array.set at key (Tuple.first model.pair), insert key (Tuple.second model.pair) ) }

        19 ->
            { model | pair = ( model.numbers, model.tree ), numbers = setAll key model.numbers }

        20 ->
            { model | all = List.map (insert key) (List.take 4 (model.tree :: model.all)) }

        21 ->
            { model | all = List.take 4 (model.all ++ [ model.tree, model.tree ]) }

        22 ->
            case model.all of
                tree :: rest ->
                    { model | tree = insert key tree, all = rest ++ [ tree ] }

                [] ->
                    model

        23 ->
            let
                add =
                    \tree -> Node tree key (Array.fromList [ at ]) model.tree
            in
            { model | spare = Just (insert at (add Empty)), tree = add (insert key model.tree) |> insert 3 }

        24 ->
            let
                box =
                    apply (insert key) model.tree
            in
            { model | tree = second box, spare = Just (first box) }

        25 ->
            let
                box =
                    apply (Array.set 1 key) model.numbers
            in
            { model | numbers = Array.push 1 (first box), pair = Tuple.mapFirst (\_ -> second box) model.pair }

        26 ->
            { model | names = Dict.map (\name values -> Array.push name values) model.names }

        27 ->
            { model | names = Dict.union model.names (Dict.fromList [ ( key, model.numbers ), ( at, model.numbers ) ]) }

        28 ->
            { model | numbers = Array.append (Array.slice 0 20 model.numbers) (Array.slice 3 40 model.numbers) }

        29 ->
            case Dict.get key model.names of
                Just values ->
                    { model | numbers = Array.set 0 -1 values }

                Nothing ->
                    model

        30 ->
            case model.tree of
                Node left here values right ->
                    { model | tree = Node (insert key left) here (Array.push at values) right, numbers = values }

                Empty ->
                    { model | tree = insert key Empty }

        31 ->
            if size model.tree > at then
                { model | tree = Empty, spare = Just model.tree }

            else
                model

        32 ->
            repeat 5 key model

        _ ->
            { model | seen = Set.union model.seen (Set.map (\it -> it + 1) model.seen) |> Set.filter (\it -> it < 90) }


{-| A loop that keeps what it had.
-}
repeat : Int -> Int -> Model -> Model
repeat count key model =
    if count == 0 then
        model

    else
        let
            changed =
                { model | tree = insert (key + count) model.tree }
        in
        if modBy 2 count == 0 then
            repeat (count - 1) key { changed | spare = Just changed.tree }

        else
            repeat (count - 1) key changed


start : Model
start =
    { numbers = Array.initialize 45 identity
    , names = Dict.empty
    , seen = Set.empty
    , tree = Empty
    , shape = One Empty
    , inner = { left = Empty, right = insert 1 Empty, values = Array.empty }
    , spare = Nothing
    , pair = ( Array.empty, Empty )
    , all = []
    }


{-| A tree that was cut back, as they would grow without end.
-}
cut : Int -> Tree -> Tree
cut depth tree =
    case tree of
        Empty ->
            Empty

        Node left here values right ->
            if depth == 0 then
                Empty

            else
                Node (cut (depth - 1) left) here (Array.slice 0 6 values) (cut (depth - 1) right)


calm : Model -> Model
calm model =
    { model
        | tree = cut 7 model.tree
        , numbers = Array.slice 0 70 model.numbers
        , names = Dict.map (\_ -> Array.slice 0 40) model.names
    }


run : Int -> Int -> Model -> List Model -> List Model
run count seed model kept =
    if count == 0 then
        model :: kept

    else
        let
            after =
                step seed model
        in
        if modBy 5 count == 0 then
            run (count - 1) (next seed) (calm after) (model :: kept)

        else
            run (count - 1) (next seed) after kept


{-| All old versions as they are at the end, and as numbers that are made from each when it was new.
-}
work : Int -> String
work seed =
    run 60 seed start [] |> List.map Debug.toString |> String.join "\n"



-- ONE HOLDER EACH


type Chain
    = End
    | Link Int Chain


addTo : Int -> Chain -> Chain
addTo number chain =
    case chain of
        End ->
            Link number End

        Link here rest ->
            Link (here + number) (addTo number rest)


{-| A function value has a part, and then somebody changes the whole.
-}
captured : Tree -> String
captured tree =
    case tree of
        Node left _ _ _ ->
            let
                later =
                    \key -> insert key left

                changed =
                    insert -1 tree
            in
            Debug.toString ( changed, List.map later [ 1, 2 ] )

        Empty ->
            ""


{-| The whole is kept, and then somebody changes a part.
-}
partAfterWhole : Tree -> String
partAfterWhole tree =
    case tree of
        Node left _ _ _ ->
            let
                kept =
                    Just tree

                changed =
                    insert -2 left
            in
            Debug.toString ( changed, kept )

        Empty ->
            ""


{-| A new node is made while the old one is still needed.
-}
nodeStillNeeded : Tree -> String
nodeStillNeeded tree =
    case tree of
        Node left here values right ->
            let
                made =
                    Node right (here + 100) values left
            in
            Debug.toString ( made, tree )

        Empty ->
            ""


{-| One parameter is only looked at, when the other was changed already.
-}
lookAfterChange : Tree -> Tree -> Int
lookAfterChange looked changed =
    let
        more =
            size (insert -3 (insert -4 (insert -5 changed)))
    in
    if more < 0 then
        lookAfterChange looked Empty

    else
        more * 1000 + size looked


fixedTree : Tree
fixedTree =
    insert 3 (insert 1 (insert 2 Empty))


fixedChain : Int -> Chain
fixedChain number =
    addTo number (Link 1 (Link 2 End))


foldedItems : List Tree -> String
foldedItems trees =
    let
        fromLeft =
            List.foldl (\tree made -> insert -6 tree :: made) [] trees

        fromRight =
            List.foldr (\tree made -> insert -7 tree :: made) [] trees
    in
    Debug.toString ( fromLeft, fromRight, trees )


{-| An array of this size is a tree of smaller ones, which a copy and a slice share.
-}
largeArrays : Array Int -> String
largeArrays numbers =
    let
        copied =
            Array.set 0 -1 numbers

        copiedTwice =
            Array.set 40 -2 copied

        sliced =
            Array.slice 0 1100 numbers

        changed =
            Array.set 5 -3 (Array.set 70 -4 sliced)
    in
    Debug.toString ( numbers, copiedTwice, changed )


{-| A slice is a new array with nodes of the old one.
-}
slicedFirst : Array Int -> String
slicedFirst numbers =
    let
        sliced =
            Array.slice 0 1100 numbers
    in
    Debug.toString ( Array.set 5 -3 (Array.set 70 -4 sliced), numbers )


{-| A function value that has a tree already is called more than once.
-}
partial : (Tree -> Int -> Tree) -> Tree -> String
partial change tree =
    let
        waiting =
            change tree
    in
    Debug.toString ( waiting 1, waiting 6, waiting 1 )


{-| A fold whose function keeps every state that it is given.
-}
keptStates : Dict Int Int -> String
keptStates numbers =
    let
        keep key _ states =
            case states of
                latest :: _ ->
                    insert key latest :: states

                [] ->
                    [ insert key Empty ]

        change key _ ( latest, older ) =
            ( insert key latest, Just latest :: older )
    in
    Debug.toString ( Dict.foldl keep [] numbers, Dict.foldr change ( Empty, [] ) numbers )


{-| A function value gives the same tree each time, and each one is changed.
-}
givenTwice : (Int -> Tree) -> String
givenTwice give =
    let
        withOne =
            insert 1 (give 0)

        withSix =
            insert 6 (give 0)
    in
    Debug.toString ( withOne, withSix, give 0 )


holding : Tree -> Int -> Tree
holding tree _ =
    tree


{-| Arrays that grew from the same one can have the same memory, each with items of its own.
-}
grownTwice : Array Tree -> String
grownTwice trees =
    let
        grown =
            Array.push (insert 30 Empty) trees

        one =
            Array.push (insert 31 Empty) grown

        other =
            Array.push (insert 32 Empty) grown

        overwritten =
            Array.set 0 Empty one
    in
    Debug.toString ( grown, one, ( other, overwritten ) )


{-| The last item of the shorter array is changed in the longer one.
-}
changedInLonger : Array Tree -> String
changedInLonger trees =
    let
        grown =
            Array.push (insert 33 Empty) trees

        longer =
            Array.push (insert 34 Empty) grown

        changed =
            case Array.get 2 longer of
                Just tree ->
                    insert 35 tree

                Nothing ->
                    Empty
    in
    Debug.toString ( changed, Array.map (insert 36) longer, grown )


{-| The new node has the old one in it, so it cannot take its place.
-}
insideItsLike : Tree -> Tree
insideItsLike tree =
    case tree of
        Empty ->
            tree

        Node left here _ _ ->
            let
                changed =
                    insert (here + size left) tree
            in
            Node changed (here + size changed) Array.empty Empty


{-| One field is read several times for its own new value, and for that of another field.
-}
readTwice : Int -> Counted -> Counted
readTwice key counted =
    { counted
        | numbers = Array.set key (Array.foldl (+) 0 counted.numbers) counted.numbers
        , before = Array.push key counted.numbers
        , trees =
            if List.length counted.trees > 3 then
                counted.trees

            else
                insert key (Maybe.withDefault Empty (List.head counted.trees)) :: counted.trees
        , tree = Node counted.tree key counted.numbers (insert key counted.tree)
    }


type alias Counted =
    { numbers : Array Int, before : Array Int, trees : List Tree, tree : Tree }


readTwiceShown : Tree -> String
readTwiceShown tree =
    let
        start_ =
            { numbers = Array.initialize 40 identity, before = Array.empty, trees = [ tree ], tree = tree }

        steps =
            List.foldl (\key all -> readTwice key (Maybe.withDefault start_ (List.head all)) :: all) [] (List.range 0 4)
    in
    Debug.toString ( List.foldl readTwice start_ (List.range 0 4), steps, start_ )


special : String
special =
    let
        tree _ =
            List.foldl insert Empty [ 5, 2, 8, 1, 3, 7, 9 ]

        same =
            tree ()
    in
    String.join "\n"
        [ captured (tree ())
        , partAfterWhole (tree ())
        , nodeStillNeeded (tree ())
        , Debug.toString (lookAfterChange same same)
        , Debug.toString ( insert 4 fixedTree, insert 0 fixedTree, fixedTree )
        , Debug.toString ( fixedChain 10, fixedChain 20 )
        , foldedItems [ tree (), tree () ]
        , largeArrays (Array.initialize 1500 identity)
        , partial (\it key -> insert key it) (tree ())
        , keptStates (Dict.fromList (List.map (\key -> ( key, key )) [ 4, 2, 6, 1, 3, 5, 7 ]))
        , givenTwice (holding (tree ()))
        , givenTwice (always (tree ()))
        , givenTwice (\_ -> fixedTree)
        , givenTwice (\key -> Maybe.withDefault Empty (Dict.get key (Dict.singleton 0 same)))
        , grownTwice (Array.fromList [ tree (), tree () ])
        , changedInLonger (Array.push (tree ()) (Array.push (tree ()) Array.empty))
        , Debug.toString (insideItsLike (tree ()))
        , readTwiceShown (tree ())
        , slicedFirst (List.foldl Array.push Array.empty (List.range 1 1500))
        ]
