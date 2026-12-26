/// The steps in Elm that shorten a whole program and make plain methods of it give what the F# ones give.
module DotElm.Tests.ElmFlatTests

open System.IO
open DotElm.Compiler
open DotElm.Compiler.Checking
open DotElm.Compiler.Core
open DotElm.Compiler.Generate
open DotElm.Tests.Libraries
open Xunit

/// What Flat.elm calls a method.
type Method = {
    Id: int
    Home: ModuleId
    Name: string
    Owner: string
    IsTop: bool
    Parameters: Parameter list
    Result: Type
    Body: obj
    Captures: Parameter list
    Keys: Type list
    Guarded: bool
    Delayed: bool
    Inheriting: Set<int>
    IsMarked: bool
}

/// What Flattening.elm calls a program.
type Program = { Methods: Method list; Values: int list; Types: Map<GlobalName, obj>; Contents: Map<GlobalName, int> }

let private methodOf (item: Flat.Method) = {
    Id = item.Id
    Home = item.Home.Id
    Name = item.Name
    Owner = item.Owner
    IsTop = item.Definition.IsSome
    Parameters = item.Parameters
    Result = item.Result
    Body = box item.Body
    Captures = item.Captures
    Keys = item.Keys
    Guarded = item.Guarded
    Delayed = item.Delayed
    Inheriting = item.Inheriting
    IsMarked = item.IsMarked
}

let internal programOf (program: Flat.Program) = {
    Methods = List.map methodOf program.Methods
    Values = program.Values |> List.map _.Id
    Types = program.Types |> Seq.map (fun (KeyValue(name, layout)) -> name, box layout) |> Map.ofSeq
    Contents = program.Contents |> Map.map (fun _ item -> item.Id)
}

let private native = lazy (Library.load [ typeof<DotElm.Core.Order>.Assembly ])

let arityOf (modules: Map<ModuleId, Module>) =
    Map.ofList [
        for KeyValue(_, item) in modules do
            for KeyValue(view, scheme) in item.Externals do
                match Map.tryFind view native.Value.Functions with
                | Some found -> view, Library.arity found scheme.Body
                | None -> view, (Arrows.split scheme.Body |> fst |> List.length)
    ]

let private views = lazy (native.Value.Functions |> Seq.map _.Key |> Set.ofSeq)

/// Both steps, each on what F# makes of the one before.
let private shortened (modules: Map<ModuleId, Module>) =
    let compare home name (given: obj list) (expected: Map<ModuleId, Module>) =
        let takes, result = InElm.typesOf home name
        let theirs = InElm.call home name (List.map2 ElmValues.toElm takes given)
        match ElmValues.difference result "" (List.ofSeq expected.Values) theirs with
        | Some difference -> failwith $"{home}: {difference}"
        | None -> ()
    let joined = Joining.run native.Value modules
    compare "Joining" "join" [ views.Value; List.ofSeq modules.Values ] joined
    let short = Shortcuts.run native.Value joined
    compare "Shortcuts" "shorten" [ views.Value; List.ofSeq joined.Values ] short
    let written = Inlining.run short
    compare "Inlining" "inline" [ List.ofSeq short.Values ] written
    Assert.NotEqual<Map<ModuleId, Module>>(modules, short)
    Assert.NotEqual<Map<ModuleId, Module>>(short, written)
    written

/// Both leave out the same work, when only some of the definitions are called from outside.
let private sameNeeded (program: Flat.Program) =
    let isRoot (method: Flat.Method) = method.Definition.IsSome && method.Id % 3 = 0
    let roots = [
        yield! program.Contents |> Seq.map _.Value.Id
        for method in program.Methods do
            if isRoot method then method.Id
    ]
    let given, result = InElm.typesOf "Needed" "only"
    let methods: obj list = [ roots; List.map methodOf program.Methods ]
    let theirs = InElm.call "Needed" "only" (List.map2 ElmValues.toElm given methods)
    let ours = Needed.run isRoot program
    match ElmValues.difference result "" (List.map methodOf ours.Methods) theirs with
    | Some difference -> failwith difference
    | None -> Assert.True(ours.Methods.Length < program.Methods.Length)

/// Both make versions of the methods that take any record, leave out the objects of types with one value, and find the
/// same places where a value may be changed.
let private sameFinished (program: Flat.Program) =
    let isRoot (method: Flat.Method) = method.Definition.IsSome && method.Id % 3 = 0
    let isBound name = native.Value.Types.ContainsKey name
    let compare name (given: obj list) (ours: unit -> obj) =
        let takes, result = InElm.typesOf name "run"
        // The F# version changes the methods themselves, so the other goes first.
        let theirs = InElm.call name "run" (List.map2 ElmValues.toElm takes given)
        match ElmValues.difference result "" (ours ()) theirs with
        | Some difference -> failwith $"{name}: {difference}"
        | None -> ()
    let mutable special = program
    compare "Specialised" [ List.map methodOf program.Methods ] (fun () ->
        special <- Specialised.run program
        List.map methodOf special.Methods)
    let roots = [
        for method in special.Methods do
            if isRoot method then method.Id
    ]
    let bound = Set.ofSeq native.Value.Types.Keys
    let mutable bare = special
    compare "Unwrapped" [ bound; roots; programOf special ] (fun () ->
        bare <- Unwrapped.run isBound isRoot special
        programOf bare)
    let needed = Needed.run isRoot bare
    compare "Marks" [ List.map methodOf needed.Methods ] (fun () -> List.map methodOf (Marks.run needed).Methods)
    special.Methods.Length - program.Methods.Length, not (obj.ReferenceEquals(bare, special))

/// `inElm` has the modules as values of the Elm version.
let private sameAs inElm modules roots =
    let contents = Bootstrap.contents catalog.Value
    let arity = arityOf modules
    let ours = Flat.build modules contents (fun view -> arity[view]) roots
    let given, result = InElm.typesOf "Flattening" "flatten"
    let values: obj list = [ contents; arity; roots ]
    let theirs = InElm.call "Flattening" "flatten" (inElm :: List.map2 ElmValues.toElm given.Tail values)
    match ElmValues.difference result "" (programOf ours) theirs with
    | Some difference -> failwith difference
    | None ->
        sameNeeded ours
        // These change the methods, so they get a program of their own.
        Flat.build modules contents (fun view -> arity[view]) roots |> sameFinished |> ignore
        ours

let private converted (modules: Map<ModuleId, Module>) =
    ElmValues.toElm (fst (InElm.typesOf "Inlining" "inline")).Head (List.ofSeq modules.Values)

let private same modules roots = sameAs (converted modules) modules roots

let everything (modules: Map<ModuleId, Module>) isRoot = [
    for KeyValue(_, item) in modules do
        for definition in Definitions.ofModule item do
            if isRoot definition.Name then definition.Name
]

let rare =
    String.concat "\n" [
        "module M exposing (..)"
        "import Dict"
        "import N"
        "type Open r = Open { r | x : Int }"
        "type Deep r a = Deep (Open r) a | Deeper (Deep r (List a))"
        "type Loop = Loop (() -> Loop)"
        "type Pair a b = Pair a b"
        "loop = Loop (\\_ -> loop)"
        "first = Loop (\\_ -> second)"
        "second = Loop (\\_ -> first)"
        "countDown n = if n == 0 then n else countDown (n - 1)"
        "ping n = if n == 0 then n else pong (n - 1)"
        "pong n = ping (n - 1)"
        "growing : Int -> a -> Int"
        "growing n value = if n == 0 then 0 else growing (n - 1) [ value ]"
        "x (Open record) = record.x"
        "deep value = case value of"
        "    Deep (Open record) other -> ( record.x, [ other ] )"
        "    Deeper _ -> ( 0, [] )"
        "chosen n = if n > 0 then \\a b -> a + b else \\a b -> a - b"
        "over n = chosen (n + 1) (countDown n) (countDown (n + 2))"
        "overReady n = chosen n n 3"
        "pairs = List.map2 Pair [ 1, 2 ] [ \"a\", \"b\" ]"
        "more = List.map2 Pair [ 1.5 ] [ () ]"
        "half = Pair 1"
        "added = List.map (max 3) [ 1, 2 ] ++ List.map (max 4) [ 1 ]"
        "renamed = List.map"
        "constructor = Pair"
        "insert = Dict.insert"
        "counts n ="
        "    let"
        "        add a b = a + b + n"
        "        twice f = \\a -> f (f a)"
        "        up k = if k > n then k else up (k + 1)"
        "        even k = if k == 0 then add else odd (k - 1)"
        "        odd k = if k == 0 then \\a _ -> a else even (k - 1)"
        "        none = []"
        "    in"
        "    ( ( List.foldl add 0 [ 1 ], add 1 2, twice (add 1) 2 )"
        "    , ( List.map up [ 1 ], even n 1 2 )"
        "    , ( 1 :: none, \"a\" :: none )"
        "    )"
        "sameNames n ="
        "    let"
        "        f a = let g b = a + b in g"
        "        h a = let g b = a - b in g"
        "    in"
        "    f 1 n + h 2 n + (\\a -> a) n + (\\a -> a) 1"
        "equal a = Dict.fromList [ ( 1, a ) ] == Dict.empty"
        "updated r = { r | x = r.x + 1 }"
        "both r = ( updated r, x (Open r) )"
        "apply f a = f a"
        "reversed items = List.foldl (::) [] (List.reverse items)"
        "firstLetter text = List.head (String.toList (String.dropLeft 2 text))"
        "letters text = List.length (String.toList text)"
        "andThen step state = case state of"
        "    Just ( a, rest ) -> step a rest"
        "    Nothing -> Nothing"
        "read state ="
        "    state |> andThen (\\a rest -> Just ( a + 1, rest )) |> andThen (\\a -> \\rest -> Just ( [ a ], rest ))"
        "with held a = let kept = a + held in \\b -> kept + b"
        "call f a = let b = a + 1 in if b > 2 then f b a else a"
        "calls n = call (with n) 1 + call (\\a b -> a - b + n) (countDown n) + call max 3"
        "once f = f 1"
        "never f a = a"
        "applied n = ( once (max (countDown n)), once (Pair (n + 1)), ( never (\\_ -> n) n, once (Pair 1 >> Just) ) )"
        "sorted items = List.foldl (::) [] (List.sort items)"
        "sortedLetters text = List.sort (String.toList (String.dropLeft 1 text))"
        "twiceOf f = f 1 2"
        "twices n = ( twiceOf (\\a -> max (a + n)), twiceOf (\\a -> \\b -> a - b), once (\\a b -> a + b + n) )"
        "repeated f n a = if n == 0 then a else repeated f (n - 1) (f a)"
        "inside f n ="
        "    let"
        "        go k = if k == 0 then f n else go (k - 1)"
        "    in"
        "    go n"
        "general f n = let none = \\_ -> [] in ( f n :: none 1, \"a\" :: none 2 )"
        "middling f a b = f a + a * b - a + b * a - b + a * b + a - b * a + b"
        "long f a b = f a + a * b - a + b * a - b + a * b + a - b * a + b * a - b + a * b + a - b * a + b * a - b * a"
        "mixed f a = f 1 (a + 2)"
        "near1 f a b = f a + a - b + a - b + a - b"
        "near2 f a b = f a + a - b + a - b + a - b + a - b"
        "near3 f a b = f a + a - b + a - b + a - b + a - b + a - b"
        "near4 f a b = f a + a - b + a - b + a - b + a - b + a - b + a - b"
        "near5 f a b = f a + a - b + a - b + a - b + a - b + a - b + a - b + a - b"
        "near6 f a b = f a + a - b + a - b + a - b + a - b + a - b + a - b + a - b + a - b"
        "mixes n = mixed (\\b c -> b + c + n) n"
        "nears n = [ near1 (\\a -> a + n) n 2, near2 (\\a -> a + n) n 2, near3 (\\a -> a + n) n 2 ]"
        "nearer n = [ near4 (\\a -> a + n) n 2, near5 (\\a -> a + n) n 2, near6 (\\a -> a + n) n 2 ]"
        "limits n ="
        "    ( ( repeated (\\a -> a + n) 3 1, inside (\\a -> a + n) n, general (\\a -> a + n) n )"
        "    , ( middling (\\a -> a + n) n 2, long (\\a -> a + n) n 2 )"
        "    , ( N.closed (\\a -> a + n) n, N.open (\\a -> a + n) n )"
        "    )"
        "neededOnlyAsCall n = let g b = b + n + 1 in g (n + 2)"
        "heldBack n = (let g b = b + n + 1 in \\_ -> \\f a -> f (g a)) n (\\c -> c + n) (countDown n)"
        "ready n = chosenBy n (\\c -> c + n) (countDown n)"
        "chosenBy n = if n > 0 then \\f a -> f a else \\f a -> f (a + 1)"
        ""
    ]

let other =
    String.concat "\n" [
        "module N exposing (closed, open, own)"
        "hidden a = a + 1"
        "closed f a = f (hidden a)"
        "open f a = f (a + 2)"
        "own n = closed (\\a -> a * n) n"
        ""
    ]

[<Fact>]
let ``rare uses of functions, values and records become the same methods`` () =
    let modules, _ = coreOf [ moduleOf other; moduleOf rare ]
    let program = same modules (everything modules (fun name -> name.Module.Package = "app"))
    Assert.Contains(program.Methods, fun item -> not item.Captures.IsEmpty)
    Assert.Contains(program.Methods, _.Delayed)
    Assert.Contains(program.Contents, fun entry -> entry.Key.Name = "Dict")
    same (shortened modules) (everything modules (fun name -> name.Module.Package = "app")) |> ignore

[<Fact>]
let ``all that the libraries define becomes the same methods`` () =
    let modules, _ = coreOf []
    let program = same modules (everything modules (fun _ -> true))
    Assert.True(program.Methods.Length > 500, $"{program.Methods.Length} methods")

[<Fact>]
let ``the compiler in Elm becomes the same methods`` () =
    let files = Directory.GetFiles(Path.Combine(root, "src/DotElm.InElm/src"), "*.elm") |> Array.sort
    let modules, _ = coreOf [ for path in files -> moduleOf (File.ReadAllText path) ]
    // The steps in Elm go on from what the one before them made.
    let given = ElmValues.toElm (fst (InElm.typesOf "Shortcuts" "shorten")).Head views.Value
    let joined = InElm.call "Joining" "join" [ given; converted modules ]
    let inElm = InElm.call "Inlining" "inline" [ InElm.call "Shortcuts" "shorten" [ given; joined ] ]
    let program =
        everything modules (fun name -> name.Module.Package = "app")
        |> sameAs inElm (Joining.run native.Value modules |> Shortcuts.run native.Value |> Inlining.run)
    Assert.True(program.Methods.Length > 1000)
    let methods = program.Methods.Length
    let more = (InPlace.run program).Methods.Length - methods
    Assert.True(more > 10, $"{more} methods that are given a new record")
    let roots = everything modules (fun name -> name.Module.Package = "app")
    let versions, isBare =
        let arity = arityOf modules
        Flat.build modules (Bootstrap.contents catalog.Value) (fun view -> arity[view]) roots |> sameFinished
    Assert.True(versions > 0, "no method got a version")
    Assert.True(isBare, "no type was left out")
