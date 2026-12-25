module DotElm.Tests.GenerateTests

open System
open System.Diagnostics
open System.Reflection.Metadata
open DotElm
open DotElm.Compiler
open DotElm.Compiler.Checking
open DotElm.Compiler.Core
open DotElm.Compiler.Generate
open DotElm.Tests.Libraries
open Xunit

let internal catalog = Libraries.catalog
let internal lower (application: SourceFile list) = fst (coreOf application)
let internal appModule name = { Package = "app"; Name = [ name ] }
let internal source name text = { Id = appModule name; Path = $"src/{name}.elm"; Text = text }
let internal verified image =
    match Generated.verify image with
    | [] -> image
    | problems -> failwith (String.Join("\n", List.truncate 10 problems))
let internal compile (files: SourceFile list) =
    let modules = lower files
    let roots = [
        for KeyValue(id, item) in modules do
            if id.Package = "app" then
                for _, members in item.Definitions do
                    for definition in members -> definition.Name
    ]
    Generated.image (Bootstrap.contents catalog.Value) modules roots |> verified
let internal program body =
    let running = Generated.Running(compile [ source "M" ("module M exposing (..)\n" + body) ])
    running.Start()
    running
let private incrementalProgram body =
    let modules = lower [ source "M" ("module M exposing (..)\n" + body) ]
    let roots = [
        for _, definitions in modules[appModule "M"].Definitions do
            for definition in definitions -> definition.Name
    ]
    Generated.Running(Generated.bundle (Bootstrap.contents catalog.Value) modules roots)

let internal shows (expected: string) body =
    Assert.Equal(expected, (program body).Show("M", "it"))
    let running = incrementalProgram body
    try
        running.Start()
        Assert.Equal(expected, running.Show("M", "it"))
    finally
        running.Context.Unload()

let internal fault body =
    let error = Assert.Throws<ElmFault>(fun () -> (program body).Value("M", "it") |> ignore)
    let running = incrementalProgram body
    try
        let incremental =
            Assert.Throws<ElmFault>(fun () ->
                running.Start()
                running.Value("M", "it") |> ignore)
        Assert.Equal(error.Message, incremental.Message)
    finally
        running.Context.Unload()
    error.Message

[<Fact>]
let ``conditions leave every emitted instruction byte unchanged`` () =
    let instructions (image: byte array) =
        use reader = new System.Reflection.PortableExecutable.PEReader(new IO.MemoryStream(image))
        let metadata = reader.GetMetadataReader()
        [
            for handle in metadata.MethodDefinitions do
                let method = metadata.GetMethodDefinition handle
                if method.RelativeVirtualAddress <> 0 then
                    yield
                        metadata.GetString method.Name,
                        reader.GetMethodBody(method.RelativeVirtualAddress).GetILBytes() |> Array.toList
        ]
    let plain =
        compile [
            source
                "M"
                "module M exposing (Account, keep)\ntype Account = Account Int\nkeep : Int -> Account\nkeep number = Account number"
        ]
    let conditioned =
        compile [
            source
                "M"
                "module M exposing (Account, keep)\ntype Account = Account Int\ninvariant (Account number) -> number >= 0\nkeep : Int -> Account\nkeep number =\n    requires number >= 0\n    ensures result == Account number\n    Account number"
        ]
    Assert.Equal<(string * byte list) list>(instructions plain, instructions conditioned)

[<Fact>]
let ``every pure library module becomes a verified assembly`` () =
    let modules = lower []
    let pure' =
        set [
            "Basics"
            "List"
            "Maybe"
            "Result"
            "String"
            "Char"
            "Tuple"
            "Bitwise"
            "Debug"
            "Dict"
            "Set"
            "Array"
            "Elm.JsArray"
        ]
    let roots = [
        for KeyValue(id, item) in modules do
            if pure'.Contains(String.Join(".", id.Name)) then
                for _, members in item.Definitions do
                    for definition in members -> definition.Name
    ]
    Assert.True(roots.Length > 250, $"{roots.Length}")
    Generated.image (Bootstrap.contents catalog.Value) modules roots |> verified |> ignore

[<Fact>]
let ``a large application becomes a verified assembly, the same each time`` () =
    let files = DotElm.Speed.Workload.application |> List.truncate 12 |> List.map (fun (name, text) -> source name text)
    Assert.Equal<byte array>(compile files, compile files)

[<Fact>]
let ``the verifier is really asked`` () =
    let image = compile [ source "M" "module M exposing (..)\nf x = x + 1\nit = f 2" ]
    // `ldarg 0` becomes `nop`s in every method that starts with it, so that something is missing from the stack.
    let broken = Array.copy image
    for index in 0 .. broken.Length - 5 do
        if
            broken[index] = 0xFEuy && broken[index + 1] = 0x09uy && broken[index + 2] = 0uy && broken[index + 3] = 0uy
        then
            for offset in 0..3 do
                broken[index + offset] <- 0uy
    Assert.NotEmpty(Generated.verify broken)

[<Fact>]
let ``self calls run in constant space and replace their arguments together`` () =
    shows "(1000000,0)" "swap n a b = if n == 0 then (a, b) else swap (n - 1) b a\nit = swap 1000001 0 1000000"
    shows
        "500000500000"
        "it =\n    let\n        sum total n = if n == 0 then total else sum (total + n) (n - 1)\n    in\n    sum 0 1000000"
    shows
        "[3,2,1]"
        "keep n made = if n > 3 then List.map (\\f -> f ()) made else keep (n + 1) ((\\_ -> n) :: made)\nit = keep 1 []"

[<Fact>]
let ``functions take arguments a few at a time`` () =
    let names = [ for index in 1..12 -> $"a{index}" ]
    let all = $"""f {String.Join(" ", names)} = [ {String.Join(", ", names)} ]"""
    for count in [ 1; 2; 3; 4; 5; 6; 7; 11; 12 ] do
        let first = String.Join(" ", [ 1..count ])
        let rest = String.Join(" ", [ count + 1 .. 12 ])
        shows "[1,2,3,4,5,6,7,8,9,10,11,12]" $"{all}\ng = f {first}\nit = g {rest}"
        shows "[1,2,3,4,5,6,7,8,9,10,11,12]" $"{all}\napply h = h {first}\nit = (apply f) {rest}"
    shows
        "[6,6,6,6]"
        "f a = \\b c -> \\d -> a + b + c + d\ng a b = \\c d -> a + b + c + d\nuse h = h 0 1 2 3\nit = [ use f, use g, f 0 1 2 3, (g 0) 1 2 3 ]"

[<Fact>]
let ``functions hold what they were made from`` () =
    shows
        "(\"a1\",[True,False])"
        "keep x = \\y -> (x, y)\nboth = (keep \"a\", keep True)\nit = (Tuple.first both 1 |> (\\( a, n ) -> a ++ String.fromInt n), [ Tuple.first (Tuple.second both 'x'), False ])"
    // The same function is equal to itself.
    shows
        "(True,True,True)"
        "f x = x + 1\nit =\n    let\n        g y = f y\n    in\n    ( f == f, g == g, [ g ] == [ g ] )"
    shows
        "(True,False)"
        "made x =\n    let\n        g y = x + y\n        h y = x + y\n    in\n    ( g == g, [ g ] == [] )\nit = made 1"
    Assert.Contains("F005", fault "f x = x + 1\ng x = x + 1\nit = f == g")

[<Fact>]
let ``functions with many arguments hold what they were made from, and get their arguments first`` () =
    shows
        "[0,1,2,3,4,5,6,7]"
        "make x =\n    let\n        f a b c d e g h = [ x, a, b, c, d, e, g, h ]\n    in\n    f\nit = make 0 1 2 3 4 5 6 7"
    shows
        "(\"x\",[1,2,3,4,5,6,7])"
        "make x =\n    let\n        f a b c d e g h = ( x, [ a, b, c, d, e, g, h ] )\n    in\n    f\nit = make \"x\" 1 2 3 4 5 6 7"
    Assert.Contains(
        "F002",
        fault "five a b c d e = Debug.todo \"body\"\napply f = f 1 2 3 4 5 (modBy 0 1)\nit = apply five + 1"
    )

[<Fact>]
let ``a function may call itself at another type`` () =
    shows
        "[(3,1),(2,2),(1,4)]"
        "grow : a -> (a -> Int) -> Int -> List ( Int, Int ) -> List ( Int, Int )\ngrow x size n made =\n    if n == 0 then List.reverse made\n    else grow ( x, x ) (\\( a, b ) -> size a + size b) (n - 1) (( n, size x ) :: made)\nit = grow 'x' (\\_ -> 1) 3 []"

[<Fact>]
let ``nested annotations run with captured and newly quantified variables`` () =
    shows
        "(7,7)"
        """
f : a -> (a, a)
f value =
    let
        keep : b -> a
        keep ignored = value
    in
    (keep True, keep "text")
it = f 7
"""

[<Fact>]
let ``nested annotations run through three captured scopes`` () =
    shows
        "\"kept\""
        """
f : a -> a
f value =
    let
        middle : a -> a
        middle item =
            let
                inner : a -> a
                inner other = value
            in
            inner item
    in
    middle value
it = f "kept"
"""

[<Fact>]
let ``nested annotations run polymorphic recursive calls`` () =
    shows
        "9"
        """
f : a -> a
f value =
    let
        repeat : Int -> b -> a
        repeat remaining ignored =
            if remaining == 0 then value
            else repeat (remaining - 1) [ignored]
    in
    repeat 3 ()
it = f 9
"""

[<Fact>]
let ``a value that needs itself first is a fault`` () =
    let message = fault "start : Int\nstart = next ()\nnext _ = start + 1\nit = start"
    Assert.Contains("F008: expected a value that can be worked out; found one that needs itself first.", message)

[<Fact>]
let ``very long expressions compile`` () =
    // Only operators nest this far: everything else has a limit.
    shows "3001" ("it = 1" + String.replicate 3000 " |> (+) 1")
    shows "15001" ("it = 1" + String.replicate 15000 " + 1")

[<Fact>]
let ``a constructor used as a function leaves the module's own names alone`` () =
    shows
        "([Just 'a'],[\"x\",\"y2\"])"
        "name text count = \\_ -> text ++ String.repeat count \"\" ++ String.fromInt count\nit = ( List.map Just [ 'a' ], [ \"x\", name \"y\" 2 () ] )"

[<Fact>]
let ``records keep their other fields`` () =
    shows
        "({ a = 1, m = 3, z = \"z\" },{ m = 3.5, n = () },{ a = 1, m = 2, z = \"z\" })"
        "up r = { r | m = r.m + 1 }\nfirst = { z = \"z\", m = 2, a = 1 }\nit = ( up first, up { n = (), m = 2.5 }, first )"
    shows
        "[3,7]"
        "total : { r | x : Int, y : Int } -> Int\ntotal { x, y } = x + y\nit = [ total { x = 1, y = 2 }, total { w = 0, x = 3, y = 4 } ]"
    shows
        "{ b = 2, inner = { b = 1 } }"
        "wrap : { r | b : Int } -> { b : Int, inner : { r | b : Int } }\nwrap r = { inner = r, b = r.b + 1 }\nit = wrap { b = 1 }"
    shows
        "[Box { v = 1 },Box { v = 2 }]"
        "type Box r = Box { r | v : Int }\nnext (Box r) = Box { r | v = r.v + 1 }\nit = [ Box { v = 1 }, next (Box { v = 1 }) ]"
    shows
        "Outer (Box { v = 2, w = 0 }) 1"
        "type Outer r a = Outer (Box r) a\ntype Box r = Box { r | v : Int }\nnext (Outer (Box r) a) = Outer (Box { r | v = r.v + 1 }) a\nit = next (Outer (Box { v = 1, w = 0 }) 1)"
    shows "(1,\"x\")" "get f r = (f r, r.name)\nit = get .id { id = 1, name = \"x\" }"

let internal nestedRecords =
    "type alias Named r = { r | name : String }\ntype alias Aged r = { r | age : Int }\n"
    + "type alias Both r = Named (Aged r)\n"
    + "type alias Three r = Both { r | city : String }\ntype alias Holder r = { inner : Named (Aged r), extra : Int }\n"
    + "older : Both r -> Both r\nolder p = { p | age = p.age + 1 }\n"
    + "twice : (Both r -> Both r) -> Both r -> Both r\ntwice f p = f (f p)\n"

/// Elm before 0.19.3 lost what an inner alias extends.
[<Fact>]
let ``aliases of extended records may be nested`` () =
    shows
        "(\"Ada London\",38,5)"
        (nestedRecords
         + "three : Three r -> String\nthree p = p.name ++ \" \" ++ p.city\n"
         + "held : Holder { city : String } -> Int\nheld h = h.inner.age + h.extra + String.length h.inner.city\n"
         + "ada : { name : String, age : Int, city : String }\nada = { name = \"Ada\", age = 36, city = \"London\" }\n"
         + "it = ( three ada, (twice older ada).age, held { inner = { ada | age = -2 }, extra = 1 } )")

[<Fact>]
let ``faults say what went wrong and where`` () =
    Assert.Equal(
        "src/M.elm:3:13: F001: expected an Int between -9223372036854775808 and 9223372036854775807; found 9223372036854775807 + 1. Use smaller numbers, or a Float. (in M.next, from M.it)",
        fault "it = next 9223372036854775807\nnext n = [  n + 1 ]"
    )
    Assert.Contains(
        "F001: expected an Int between -9223372036854775808 and 9223372036854775807; found -9223372036854775808 - 1.",
        fault "it = -9223372036854775808 - 1"
    )
    Assert.Contains("found 3037000500 * 3037000500.", fault "it = 3037000500 * 3037000500")
    Assert.Contains("F001", fault "n = -9223372036854775808\nit = -n")
    Assert.Contains("F002: expected a divisor other than 0; found modBy 0 5.", fault "it = modBy 0 5")
    Assert.Contains("F006: expected finished code; found Debug.todo: later.", fault "it = Debug.todo \"later\" + 1")

[<Fact>]
let ``what a library does not provide is said before anything runs`` () =
    let modules = lower [ source "M" "module M exposing (it)\nimport Process\nit = Process.sleep 1" ]
    let library = { Generated.library with Functions = Generated.library.Functions.Remove "Elm.Kernel.Process.sleep" }
    match Emit.run "Program" library Map.empty modules [ { Module = appModule "M"; Name = "it" } ] None with
    | Error problems -> Assert.Contains("No library provides Elm.Kernel.Process.sleep.", problems)
    | Ok _ -> failwith "nothing provides it"

[<Fact>]
let ``images can be replaced and unloaded`` () =
    let image = compile [ source "M" "module M exposing (..)\nit = List.map (\\x -> { v = x }) [ 1, 2 ]" ]
    let once () =
        let running = Generated.Running image
        running.Start()
        Assert.Equal("[{ v = 1 },{ v = 2 }]", running.Show("M", "it"))
        running.Context.Unload()
        WeakReference running.Context
    let contexts = [ for _ in 1..50 -> once () ]
    let mutable tries = 0
    while tries < 20 && contexts |> List.exists _.IsAlive do
        tries <- tries + 1
        GC.Collect()
        GC.WaitForPendingFinalizers()
    Assert.Equal(0, contexts |> List.filter _.IsAlive |> List.length)

let private reportsOf (running: Generated.Running) name =
    let text = running.Show("Reports", name)
    [
        for report in text.Split "{ name = " |> Array.skip 1 ->
            let at = report.IndexOf ", problem = "
            report.Substring(0, at), report.Substring(at + 12).TrimEnd(',', ']', ' ', '}')
    ]

[<Fact>]
let ``elm/core passes its own tests`` () =
    let root = IO.Path.GetFullPath(IO.Path.Combine(__SOURCE_DIRECTORY__, "../.."))
    let read folder = [
        for path in IO.Directory.GetFiles(folder, "*.elm", IO.SearchOption.AllDirectories) |> Array.sort ->
            let name =
                IO.Path.ChangeExtension(IO.Path.GetRelativePath(folder, path), null).Split
                    IO.Path.DirectorySeparatorChar
                |> List.ofArray
            {
                Id = { Package = "app"; Name = name }
                Path = IO.Path.GetRelativePath(root, path)
                Text = IO.File.ReadAllText path
            }
    ]
    let files =
        read (IO.Path.Combine(root, "vendor/elm-core/tests/tests")) @ read (IO.Path.Combine(root, "tests/elm/support"))
    let modules = lower files
    let roots = [ for name in [ "reports"; "broken" ] -> { Module = appModule "Reports"; Name = name } ]
    let running = Generated.Running(Generated.image (Bootstrap.contents catalog.Value) modules roots |> verified)
    running.Start()
    let all = reportsOf running "reports"
    Assert.Equal(
        "",
        String.Join(
            "\n",
            [
                for name, problem in all do
                    if problem <> "Nothing" then $"{name}: {problem}"
            ]
        )
    )
    Assert.True(all.Length > 300, $"only {all.Length} tests")
    Assert.Equal<string list>(
        [ "\"Broken / unequal\""; "\"Broken / small\"" ],
        [
            for name, problem in reportsOf running "broken" do
                if problem <> "Nothing" then name
        ]
    )

[<Fact>]
let ``folding a reversed list builds no reversed list`` () =
    let body = "module M exposing (..)\nit = List.foldl (+) 0 (List.reverse (List.range 1 200000))"
    let running = Generated.Running(compile [ source "M" body ])
    let before = GC.GetAllocatedBytesForCurrentThread()
    // Starting works out the module's values.
    running.Start()
    let bytes = GC.GetAllocatedBytesForCurrentThread() - before
    Assert.Equal("20000100000", running.Show("M", "it"))
    // The list is 6,400,000 bytes, and a reversed copy would be as much again.
    Assert.InRange(bytes, 6_400_000L, 9_000_000L)

[<Fact>]
let ``folding a reversed list keeps Elm's order, whatever the function's shape`` () =
    let folds list =
        shows "[1,2,3]" $"it = List.foldl (::) [] (List.reverse {list}) |> List.take 3"
        shows "[1,2,3]" $"it = List.foldl (\\x -> let f rest = x :: rest in f) [] (List.reverse {list}) |> List.take 3"
        shows "[2,3,4]" $"it = List.map (\\x -> x + 1) {list} |> List.take 3"
    folds "[ 1, 2, 3 ]"
    folds "(List.range 1 9000)"
    shows "0" "it = List.foldl (+) 0 (List.reverse [])"
    // Of two items that fail, the later one is reached first.
    let step = "\\x -> if x == 5000 then Debug.todo \"early\" else if x == 8000 then Debug.todo \"late\" else x"
    Assert.Contains("late", fault $"it = List.map ({step}) (List.range 1 9000)")

let private at = "at i text = List.head (String.toList (String.dropLeft i text))\n"

[<Fact>]
let ``the character at a place in a text is what elm core gives`` () =
    // Beside the same through a let, which is worked out as it is written.
    let slow = "slow i text = let rest = String.toList (String.dropLeft i text) in List.head rest\n"
    let texts = [ ""; "a"; "word"; "a\u{1F648}b"; "\u{1F648}\u{1F649}"; "\u{00E9}\u{4E2D}" ]
    for text in texts do
        let same = $"same i = at i \"{text}\" == slow i \"{text}\"\n"
        let places = "List.range -3 7 ++ [ 9223372036854775807, -9223372036854775808 ]"
        shows "True" $"{at}{slow}{same}it = List.all same ({places})"
    shows "[Just 'w',Just 'o',Nothing]" $"{at}it = [ at 0 \"word\", at 1 \"word\", at 4 \"word\" ]"
    shows "Just 'r'" "it = \"word\" |> String.dropLeft 2 |> String.toList |> List.head"

[<Fact>]
let ``looking at every place in a text copies nothing`` () =
    let body =
        "module M exposing (..)\n"
        + at
        + "count i text = case at i text of\n"
        + "    Just c -> if c == 'a' then count (i + 1) text else -1\n"
        + "    Nothing -> i\n"
        + "it = count 0 (String.repeat 20000 \"a\")"
    let running = Generated.Running(compile [ source "M" body ])
    let before = GC.GetAllocatedBytesForCurrentThread()
    running.Start()
    let bytes = GC.GetAllocatedBytesForCurrentThread() - before
    Assert.Equal("20000", running.Show("M", "it"))
    // The rest of the text at every place would be 400,000,000 bytes.
    Assert.InRange(bytes, 0L, 2_000_000L)

[<Fact>]
let ``counting the characters of a text makes no list`` () =
    // Beside the same through a let, which is worked out as it is written.
    let slow = "slow text = let all = String.toList text in List.length all\n"
    for text in [ ""; "a"; "word"; "a\\u{1F648}b"; "\\u{1F648}\\u{1F649}"; "\\u{00E9}\\u{4E2D}"; "\\u{FFFD}" ] do
        shows "True" $"{slow}it = List.length (String.toList \"{text}\") == slow \"{text}\""
    // Half a character is one of its own.
    shows
        "(1,2)"
        ("half = String.slice 0 1 \"\\u{1F648}\"\n"
         + "it = ( half |> String.toList |> List.length, half ++ half |> String.toList |> List.length )")
    let body = "module M exposing (..)\nit : Int\nit = String.repeat 100000 \"a\" |> String.toList |> List.length"
    let running = Generated.Running(compile [ source "M" body ])
    let before = GC.GetAllocatedBytesForCurrentThread()
    running.Start()
    let bytes = GC.GetAllocatedBytesForCurrentThread() - before
    Assert.Equal("100000", running.Show("M", "it"))
    // Making the text takes 800,000 bytes, and its list would be 3,200,000 more.
    Assert.InRange(bytes, 200_000L, 1_500_000L)

[<Fact>]
let ``values that differ at once are compared without making anything`` () =
    let body =
        "module M exposing (..)\ntype Kind = Name | Number | Wrong String\n"
        + "kind n = if n == 1 then Name else if n == 2 then Number else Wrong \"no\"\n"
        + "count n found = if n == 0 then found else count (n - 1) (if step n then found + 1 else found)\n"
        + "wrong = kind 3\nitems = [ 1 ]\n"
        + "step n = kind (modBy 2 n + 1) /= Name && wrong /= Number && items /= [] && [] /= items\n"
        + "it : Int\nit = count 100000 0"
    let running = Generated.Running(compile [ source "M" body ])
    let before = GC.GetAllocatedBytesForCurrentThread()
    running.Start()
    let bytes = GC.GetAllocatedBytesForCurrentThread() - before
    Assert.Equal("50000", running.Show("M", "it"))
    Assert.InRange(bytes, 0L, 100_000L)

[<Fact>]
let ``values of different and of the same constructors are compared as Elm does`` () =
    let types = "type Kind = Name | Number | Wrong (List Int)\n"
    shows
        "[True,False,False,False,True,False]"
        (types
         + "it = [ Name == Name, Name == Number, Name == Wrong [], Wrong [] == Number"
         + ", Wrong [ 1 ] == Wrong [ 1 ], Wrong [ 1 ] == Wrong [] ]")
    shows
        "[True,False,False,True]"
        "it = [ [] == [ 1 ] |> not, [ 1 ] == [], [ 1 ] == [ 2 ], List.filter (\\n -> n > 1) [ 1 ] == [] ]"
    shows
        "[False,True,True,False]"
        ("import Dict\nempty = Dict.fromList [ ( 1, 2 ) ] |> Dict.remove 1\n"
         + "it = [ Dict.fromList [ ( 1, 2 ) ] == Dict.empty, empty == Dict.empty, Dict.empty == empty"
         + ", Just 1 == Nothing ]")

/// Literals around everything that could make a check with a known operand go wrong.
let private literals = [
    Int64.MinValue
    Int64.MinValue + 1L
    -4294967296L
    -17L
    -2L
    -1L
    0L
    1L
    2L
    17L
    2147483648L
    3037000500L
    Int64.MaxValue - 1L
    Int64.MaxValue
]

[<Fact>]
let ``arithmetic with a literal gives the same numbers and faults as without one`` () =
    let operators = [ "+", (fun (a: bigint) b -> a + b); "-", (fun a b -> a - b); "*", (fun a b -> a * b) ]
    let cases = [
        for operator, exact in operators do
            for literal in literals -> operator, exact, literal
    ]
    let functions =
        cases
        |> List.mapi (fun index (operator, _, literal) ->
            $"f{index} : Int -> Int\nf{index} n = n {operator} {literal}\n")
    let image = compile [ source "M" ("module M exposing (..)\n" + String.Join("", functions)) ]
    use reader = new System.Reflection.PortableExecutable.PEReader(new IO.MemoryStream(image))
    let metadata = reader.GetMetadataReader()
    let called =
        metadata.MemberReferences
        |> Seq.map (fun handle -> metadata.GetString(metadata.GetMemberReference(handle).Name))
        |> Set.ofSeq
    for name in [ "AddLiteral"; "SubtractLiteral"; "MultiplyLiteral" ] do
        Assert.Contains(name, called)
    let running = Generated.Running image
    running.Start()
    let home = running.Assembly.GetType "M"
    let edges = literals |> List.collect (fun edge -> [ edge / 17L; edge / 2L; edge ])
    cases
    |> List.iteri (fun index (operator, exact, literal) ->
        let compiled = home.GetMethod($"f{index}").CreateDelegate<Func<int64, int64>>()
        for number in
            List.distinct (
                edges
                @ [
                    for edge in edges do
                        if edge < Int64.MaxValue then edge + 1L
                ]
            ) do
            let expected = exact (bigint number) (bigint literal)
            if expected >= bigint Int64.MinValue && expected <= bigint Int64.MaxValue then
                Assert.Equal(expected, bigint (compiled.Invoke number))
            else
                let error = Assert.Throws<ElmFault>(fun () -> compiled.Invoke number |> ignore)
                Assert.Contains($"found {number} {operator} {literal}.", error.Message))

[<Fact>]
let ``arithmetic with a literal on Floats stays Float arithmetic`` () =
    shows "(1e+300,-0.5,3)" "f x = (x * 2, x - 1, x + 2.5)\nit = let (_, b, c) = f 0.5 in (1.0e300, b, c)"

[<Fact>]
let ``a value that is the same each time is made once`` () =
    let body =
        "module M exposing (..)\ntype Message = Add Int | Name String (List Int) | Two (Maybe Int)\n"
        + "next n = case remainderBy 3 n of\n"
        + "    0 -> Add 5\n    1 -> Name \"abc\" [ 1, 2, 3 ]\n    _ -> Two (Just 7)\n"
        + "apply message total = case message of\n"
        + "    Add count -> total + count\n"
        + "    Name text items -> total + String.length text + List.length items\n"
        + "    Two inner -> total + Maybe.withDefault 0 inner\n"
        + "go n total = if n == 0 then total else go (n - 1) (apply (next n) total)\n"
        // A record is changed in place, so one that is kept would be wrong the second time.
        + "fresh n = let one = { a = 1, b = 2 } in let more = { one | a = one.a + n } in more.a + more.b\n"
        + "it : ( Int, List Int )\nit = ( go 300000 0, List.map fresh [ 1, 1 ] )"
    let running = Generated.Running(compile [ source "M" body ])
    let before = GC.GetAllocatedBytesForCurrentThread()
    running.Start()
    let bytes = GC.GetAllocatedBytesForCurrentThread() - before
    Assert.Equal("(1800000,[4,4])", running.Show("M", "it"))
    // One for each round would be more than 10,000,000 bytes.
    Assert.InRange(bytes, 0L, 200_000L)
