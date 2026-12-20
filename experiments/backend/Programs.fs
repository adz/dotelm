module Trial.Programs

open Trial.Core

let list t = Named("Chain", [ t ])
let tree t = Named("Tree", [ t ])
let model = Named("Model", [])
let msg = Named("Message", [])
let a = V "a"
let b = V "b"
let x = v I "x"
let n = v I "n"
let add x y = op "+" x y
let sub x y = op "-" x y
let mul x y = op "*" x y
let tag x = field I x "tag"

let nil t =
    make
        "Chain"
        [ t ]
        [ i 0L
          e t (Call("default", [ t ], []))
          e (list t) (Call("default", [ list t ], [])) ]

let cons t h tail = make "Chain" [ t ] [ i 1L; h; tail ]

let empty t =
    e (tree t) (Call("default", [ tree t ], []))

let isEmpty t =
    op
        "=="
        t
        (empty (
            match t.Ty with
            | Named(_, [ t ]) -> t
            | _ -> failwith "tree"
        ))

let node t k value l r =
    let height q = call I "height" [ t ] [ q ]

    bind
        "nodeLeft"
        l
        (bind
            "nodeRight"
            r
            (let l = v (tree t) "nodeLeft"
             let r = v (tree t) "nodeRight"

             make
                 "Tree"
                 [ t ]
                 [ k
                   value
                   l
                   r
                   add (i 1L) (iff (op ">" (height l) (height r)) (height l) (height r)) ]))

let functions () =
    let xs = v (list a) "xs"
    let acc = v (list a) "acc"
    let head t xs = field t xs "head"
    let tail t xs = field (list t) xs "tail"

    let rev =
        fn
            "reverse"
            [ "a" ]
            [ "xs", list a; "acc", list a ]
            (iff (op "==" (tag xs) (i 0L)) acc (call (list a) "reverse" [ a ] [ tail a xs; cons a (head a xs) acc ]))

    let f = v (Fn([ a ], b)) "f"
    let ys = v (list b) "ys"

    let mapLoop =
        fn
            "mapLoop"
            [ "a"; "b" ]
            [ "f", f.Ty; "xs", list a; "ys", list b ]
            (iff
                (op "==" (tag xs) (i 0L))
                (call (list b) "reverse" [ b ] [ ys; nil b ])
                (call (list b) "mapLoop" [ a; b ] [ f; tail a xs; cons b (apply b f [ head a xs ]) ys ]))

    let pred = v (Fn([ a ], B)) "pred"

    let filter =
        fn
            "filter"
            [ "a" ]
            [ "pred", pred.Ty; "xs", list a; "acc", list a ]
            (iff
                (op "==" (tag xs) (i 0L))
                (call (list a) "reverse" [ a ] [ acc; nil a ])
                (call
                    (list a)
                    "filter"
                    [ a ]
                    [ pred
                      tail a xs
                      iff (apply B pred [ head a xs ]) (cons a (head a xs) acc) acc ]))

    let foldF = v (Fn([ a; b ], b)) "f"
    let foldAcc = v b "acc"

    let fold =
        fn
            "fold"
            [ "a"; "b" ]
            [ "f", foldF.Ty; "acc", b; "xs", list a ]
            (iff
                (op "==" (tag xs) (i 0L))
                foldAcc
                (call b "fold" [ a; b ] [ foldF; apply b foldF [ head a xs; foldAcc ]; tail a xs ]))

    let buildAcc = v (list I) "acc"

    let build =
        fn
            "build"
            []
            [ "n", I; "acc", list I ]
            (iff (op "==" n (i 0L)) buildAcc (call (list I) "build" [] [ sub n (i 1L); cons I (sub n (i 1L)) buildAcc ]))

    let plus = fn "plus" [] [ "delta", I; "x", I ] (add (v I "delta") x)
    let delta = v I "delta"
    let limit = v I "limit"

    let runList =
        fn
            "runList"
            []
            []
            (bind
                "delta"
                (i 7L)
                (bind
                    "limit"
                    (i 500000L)
                    (bind
                        "mapped"
                        (call
                            (list I)
                            "mapLoop"
                            [ I; I ]
                            [ e (Fn([ I ], I)) (Partial("plus", [], [ delta ]))
                              call (list I) "build" [] [ i 1000000L; nil I ]
                              nil I ])
                        (call
                            I
                            "fold"
                            [ I; I ]
                            [ lambda [ "item", I; "sum", I ] (add (v I "item") (v I "sum"))
                              i 0L
                              call
                                  (list I)
                                  "filter"
                                  [ I ]
                                  [ lambda [ "item", I ] (op ">=" (v I "item") limit)
                                    v (list I) "mapped"
                                    nil I ] ]))))

    let t = v (tree a) "t"
    let key = v I "key"
    let value = v a "value"
    let left t = field (tree a) t "left"
    let right t = field (tree a) t "right"
    let k t = field I t "key"
    let vl t = field a t "value"
    let h t = call I "height" [ a ] [ t ]

    let height =
        fn "height" [ "a" ] [ "t", tree a ] (iff (isEmpty t) (i 0L) (field I t "height"))

    let rotateR =
        fn
            "rotateRight"
            [ "a" ]
            [ "t", tree a ]
            (bind
                "l"
                (left t)
                (let l = v (tree a) "l" in node a (k l) (vl l) (left l) (node a (k t) (vl t) (right l) (right t))))

    let rotateL =
        fn
            "rotateLeft"
            [ "a" ]
            [ "t", tree a ]
            (bind
                "r"
                (right t)
                (let r = v (tree a) "r" in node a (k r) (vl r) (node a (k t) (vl t) (left t) (left r)) (right r)))

    let rot name t = call (tree a) name [ a ] [ t ]

    let balance =
        fn
            "balance"
            [ "a" ]
            [ "t", tree a ]
            (iff
                (op ">" (sub (h (left t)) (h (right t))) (i 1L))
                (rot
                    "rotateRight"
                    (iff
                        (op "<" (h (left (left t))) (h (right (left t))))
                        (node a (k t) (vl t) (rot "rotateLeft" (left t)) (right t))
                        t))
                (iff
                    (op ">" (sub (h (right t)) (h (left t))) (i 1L))
                    (rot
                        "rotateLeft"
                        (iff
                            (op "<" (h (right (right t))) (h (left (right t))))
                            (node a (k t) (vl t) (left t) (rot "rotateRight" (right t)))
                            t))
                    t))

    let insert =
        fn
            "insert"
            [ "a" ]
            [ "key", I; "value", a; "t", tree a ]
            (iff
                (isEmpty t)
                (node a key value (empty a) (empty a))
                (call
                    (tree a)
                    "balance"
                    [ a ]
                    [ iff
                          (op "<" key (k t))
                          (node a (k t) (vl t) (call (tree a) "insert" [ a ] [ key; value; left t ]) (right t))
                          (iff
                              (op ">" key (k t))
                              (node a (k t) (vl t) (left t) (call (tree a) "insert" [ a ] [ key; value; right t ]))
                              (node a key value (left t) (right t))) ]))

    let lookup =
        fn
            "lookup"
            [ "a" ]
            [ "key", I; "fallback", a; "t", tree a ]
            (iff
                (isEmpty t)
                (v a "fallback")
                (iff
                    (op "==" key (k t))
                    (vl t)
                    (call a "lookup" [ a ] [ key; v a "fallback"; iff (op "<" key (k t)) (left t) (right t) ])))

    let ti = v (tree I) "t"

    let buildTree =
        fn
            "buildTree"
            []
            [ "n", I; "t", tree I ]
            (iff
                (op "==" n (i 100000L))
                ti
                (call (tree I) "buildTree" [] [ add n (i 1L); call (tree I) "insert" [ I ] [ n; mul n (i 3L); ti ] ]))

    let sum = v I "sum"

    let lookupAll =
        fn
            "lookupAll"
            []
            [ "n", I; "sum", I; "t", tree I ]
            (iff
                (op "==" n (i 100000L))
                sum
                (call I "lookupAll" [] [ add n (i 1L); add sum (call I "lookup" [ I ] [ n; i -1L; ti ]); ti ]))

    let runTree =
        fn "runTree" [] [] (call I "lookupAll" [] [ i 0L; i 0L; call (tree I) "buildTree" [] [ i 0L; empty I ] ])

    let m = v model "m"
    let message = v msg "message"

    let update =
        fn
            "update"
            []
            [ "message", msg; "m", model ]
            (e
                model
                (Case(
                    message,
                    [ for j in 0..14 ->
                          int64 j,
                          e
                              model
                              (Update(
                                  m,
                                  [ "f" + string (j % 12),
                                    add (field I m ("f" + string (j % 12))) (field I message "amount") ]
                              )) ],
                    m
                )))

    let messages =
        fn
            "messages"
            []
            [ "n", I; "m", model ]
            (iff
                (op "==" n (i 1000000L))
                (List.init 12 (fun j -> field I m ("f" + string j)) |> List.reduce add)
                (call
                    I
                    "messages"
                    []
                    [ add n (i 1L)
                      call model "update" [] [ make "Message" [] [ op "%" n (i 15L); i 1L ]; m ] ]))

    let runUpdate =
        fn "runUpdate" [] [] (call I "messages" [] [ i 0L; make "Model" [] (List.replicate 12 (i 0L)) ])

    let arithmetic =
        fn
            "arithmetic"
            []
            [ "n", I; "sum", I ]
            (iff
                (op "==" n (i 0L))
                sum
                (call I "arithmetic" [] [ sub n (i 1L); add sum (op "%" (mul n (i 17L)) (i 1009L)) ]))

    let runArithmetic =
        fn "runArithmetic" [] [] (call I "arithmetic" [] [ i 1000000L; i 0L ])

    let overflow = fn "overflow" [] [ "x", I ] (add x (i 1L))
    let overflowSub = fn "overflowSub" [] [ "x", I ] (sub x (i 1L))
    let overflowMul = fn "overflowMul" [] [ "x", I ] (mul x (i 2L))

    let capture =
        fn "capture" [ "a" ] [ "captured", a ] (lambda [ "ignored", a ] (v a "captured"))

    let generic =
        fn
            "probeGeneric"
            []
            []
            (iff (apply B (call (Fn([ B ], B)) "capture" [ B ] [ e B (Bool true) ]) [ e B (Bool false) ]) (i 1L) (i 0L))

    [ rev
      mapLoop
      filter
      fold
      build
      plus
      runList
      height
      rotateR
      rotateL
      balance
      insert
      lookup
      buildTree
      lookupAll
      runTree
      update
      messages
      runUpdate
      arithmetic
      runArithmetic
      overflow
      overflowSub
      overflowMul
      capture
      generic ]

let data =
    [ { Name = "Chain"
        Parameters = [ "a" ]
        Fields = [ "tag", I; "head", a; "tail", list a ] }
      { Name = "Tree"
        Parameters = [ "a" ]
        Fields = [ "key", I; "value", a; "left", tree a; "right", tree a; "height", I ] }
      { Name = "Model"
        Parameters = []
        Fields = List.init 12 (fun j -> "f" + string j, I) }
      { Name = "Message"
        Parameters = []
        Fields = [ "tag", I; "amount", I ] } ]

let makeModule extra =
    let fillers =
        [ for j in 0 .. extra - 1 do
              // All these methods are emitted: reload timings cannot discard unreachable code.
              let name = "fixture" + string j

              match j % 4 with
              | 0 -> yield fn name [ "a" ] [ "x", list a ] (v (list a) "x")
              | 1 ->
                  yield
                      fn
                          name
                          []
                          [ "x", I ]
                          (bind "delta" (i (int64 j)) (apply I (lambda [ "y", I ] (add (v I "delta") (v I "y"))) [ x ]))
              | 2 -> yield fn name [] [ "m", model ] (e model (Update(v model "m", [ "f0", i (int64 j) ])))
              | _ -> yield fn name [] [ "message", msg ] (e I (Case(v msg "message", [ 0L, i 1L; 1L, i 2L ], i 3L))) ]

    { Data = data
      Functions = functions () @ fillers }

// Source and hand-built core use the same fixture index/shape selection.
let fixture target =
    let lines = ResizeArray<string>()
    lines.Add("module Fixture exposing (..)")
    lines.Add("")
    lines.Add("type Chain a = Nil | Cons a (Chain a)")
    lines.Add("type Tree a = Empty | Node Int a (Tree a) (Tree a) Int")

    lines.Add(
        "type alias Model = { "
        + (List.init 12 (fun j -> "f" + string j + " : Int") |> String.concat ", ")
        + " }"
    )

    lines.Add(
        "type Message = "
        + (List.init 15 (fun j -> "Msg" + string j + " Int") |> String.concat " | ")
    )

    lines.Add("")
    let mutable count = 0

    while lines.Count < target do
        let name = "fixture" + string count

        let signature, args, body =
            match count % 4 with
            | 0 -> "Chain a -> Chain a", "x", [ "    x" ]
            | 1 ->
                "Int -> Int",
                "x",
                [ "    let"
                  "        delta = " + string count
                  "    in"
                  "    (\\y -> delta + y) x" ]
            | 2 -> "Model -> Model", "m", [ "    { m | f0 = " + string count + " }" ]
            | _ ->
                "Message -> Int",
                "message",
                [ "    case message of"
                  "        Msg0 _ ->"
                  "            1"
                  "        Msg1 _ ->"
                  "            2"
                  "        _ ->"
                  "            3" ]

        lines.Add(name + " : " + signature)
        lines.Add(name + " " + args + " =")

        for line in body do
            lines.Add(line)

        lines.Add("")
        count <- count + 1

    lines[lines.Count - 1] <- "-- End fixture"
    makeModule count, String.concat "\n" lines + "\n", lines.Count

let expected =
    Map.ofList
        [ "runList", 375006750021L
          "runTree", 14999850000L
          "runUpdate", 1000000L
          "runArithmetic", [ 1L .. 1000000L ] |> List.sumBy (fun n -> n * 17L % 1009L) ]
