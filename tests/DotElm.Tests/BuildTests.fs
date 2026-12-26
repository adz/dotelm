module DotElm.Tests.BuildTests

open System
open DotElm.Compiler
open DotElm.Compiler.Checking
open DotElm.Tests.GenerateTests
open Xunit

// Only the application changes; each cold build still starts with an empty generated cache.
let private libraries =
    lazy
        (let snapshot = Libraries.withLibraries ()
         let _, reply = Session.update 0L [] snapshot
         let cache, _, _ = Build.prepare catalog.Value snapshot reply.Interfaces Build.empty
         snapshot, cache)

let private cold files version =
    let snapshot, cache = libraries.Value
    let snapshot, reply = Session.update version (List.map Session.Replace files) snapshot
    snapshot, reply, cache

let private calmChecker catalog =
    Checks.Checker(
        Generated.library,
        Bootstrap.contents catalog,
        TestSurroundings.current (),
        clock = TestSurroundings.calm,
        patience = TestSurroundings.patience
    )

[<Fact>]
let ``condition edits rebuild no program code but callers see their new promises`` () =
    let provider condition =
        source
            "Provider"
            ("module Provider exposing (keep)\nkeep : Int -> Int\nkeep number =\n    ensures "
             + condition
             + "\n    number")
    let caller = {
        source
            "Laws"
            ("module Laws exposing (identity)\nimport Provider\nidentity : Int -> Bool\n"
             + "identity number = Provider.keep number == number") with
            Path = "checks/Laws.elm"
    }
    let catalog = catalog.Value
    let roots = [ { Module = caller.Id; Name = "identity" } ]
    let build snapshot (reply: Session.Reply) cache =
        match
            Build.incremental
                "Conditions"
                Generated.library
                catalog
                snapshot
                reply.Interfaces
                roots
                None
                cache
                false
                false
        with
        | Ok result -> result
        | Error problems -> failwith (String.Join("\n", problems))
    let first, reply =
        Session.empty catalog
        |> Session.update 1L [ Session.Replace(provider "result == number"); Session.Replace caller ]
    let cache, _, _ = build first reply Build.empty
    let second, reply = Session.update 2L [ Session.Replace(provider "False") ] first
    let _, _, work = build second reply cache
    Assert.Empty work.Compiled
    let resident = calmChecker catalog
    let before = resident.Run(lower [ provider "result == number"; caller ], quick = true)
    Assert.Contains(
        before.Answers,
        fun answer -> answer.Property.Name = "identity" && answer.Verdict = Checks.Verdict.Proved
    )
    let after = resident.Run(lower [ provider "False"; caller ], quick = true)
    Assert.Contains(
        after.Answers,
        fun answer ->
            answer.Property.Name = "identity"
            && answer.Verdict = Checks.Verdict.Unknown
            && answer.Diagnostic.Found.Contains "Provider.keep"
    )
    // The rule holds whatever `keep` promises. A full check finds the proof that goes by its code alone.
    let full = resident.Run(lower [ provider "False"; caller ])
    let verdict name = (full.Answers |> List.find (fun answer -> answer.Property.Name = name)).Verdict
    Assert.Equal(Checks.Verdict.Proved, verdict "identity")
    Assert.Equal(Checks.Verdict.Refuted, verdict "keep/ensures1")

[<Fact>]
let ``an implementation edit lowers only its module, leaving the old cache usable`` () =
    let a number = source "A" $"module A exposing (f)\nf : Int -> Int\nf x = x + {number}\n"
    let b = source "B" "module B exposing (it)\nimport A\nit = A.f 4\n"
    let catalog = catalog.Value
    let snapshot, reply = Session.empty catalog |> Session.update 1L [ Session.Replace(a 1); Session.Replace b ]
    Assert.Empty reply.Diagnostics
    let cache, before, first = Build.prepare catalog snapshot reply.Interfaces Build.empty
    Assert.Equal(before.Count, first.Length)
    let changed, reply = Session.update 2L [ Session.Replace(a 2) ] snapshot
    Assert.Empty reply.Diagnostics
    let _, after, work = Build.prepare catalog changed reply.Interfaces cache
    Assert.Equal<ModuleId list>([ (a 2).Id ], work)
    Assert.Same(before[b.Id], after[b.Id])
    Assert.NotSame(before[(a 1).Id], after[(a 1).Id])
    let _, unchanged, work = Build.prepare catalog snapshot (Session.check [ a 1; b ] catalog).Interfaces cache
    Assert.Empty work
    Assert.Same(before[b.Id], unchanged[b.Id])

[<Fact>]
let ``cached module code binds an unchanged importer to a changed dependency`` () =
    let a number = source "A" $"module A exposing (f)\nf : Int -> Int\nf x = x + {number}\n"
    let b = source "B" "module B exposing (it)\nimport A\nit = A.f 4\n"
    let catalog = catalog.Value
    let snapshot, reply = Session.empty catalog |> Session.update 1L [ Session.Replace(a 1); Session.Replace b ]
    let roots = [ { Module = b.Id; Name = "it" } ]
    let build snapshot (reply: Session.Reply) cache =
        match
            Build.incremental "Program" Generated.library catalog snapshot reply.Interfaces roots None cache false false
        with
        | Ok result -> result
        | Error problems -> failwith (String.Join("\n", problems))
    let cache, first, _ = build snapshot reply Build.empty
    use old = Incremental.load first
    old.Image.Start()
    Assert.Equal(5L, old.Assembly.GetType("B").GetProperty("it").GetValue(null) :?> int64)
    let snapshot, reply = Session.update 2L [ Session.Replace(a 2) ] snapshot
    let cache, second, work = build snapshot reply cache
    Assert.Equal<ModuleId list>([ (a 2).Id ], work.Compiled)
    use next = Incremental.replace old second
    next.Image.Start()
    Assert.Equal(6L, next.Assembly.GetType("B").GetProperty("it").GetValue(null) :?> int64)
    Assert.Equal(5L, old.Assembly.GetType("B").GetProperty("it").GetValue(null) :?> int64)
    let changedB = { b with Text = b.Text.Replace("A.f 4", "A.f 5") }
    let snapshot, reply = Session.update 3L [ Session.Replace changedB ] snapshot
    let _, third, work = build snapshot reply cache
    Assert.Equal<ModuleId list>([ b.Id ], work.Compiled)
    use latest = Incremental.replace next third
    latest.Image.Start()
    Assert.Equal(7L, latest.Assembly.GetType("B").GetProperty("it").GetValue(null) :?> int64)
    let assembly (loaded: Incremental.Loaded) name = loaded.Context.LoadFromAssemblyName(Reflection.AssemblyName name)
    Assert.Same(assembly next "Elm.Module.A", assembly latest "Elm.Module.A")
    Assert.NotSame(assembly next "Elm.Module.B", assembly latest "Elm.Module.B")

[<Fact>]
let ``adding private generic code and types does not compile importers`` () =
    let a = source "A" "module A exposing (f)\nf x = x\n"
    let b = source "B" "module B exposing (it)\nimport A\nit : Int\nit = A.f 4\n"
    let catalog = catalog.Value
    let first, reply = Session.empty catalog |> Session.update 1L [ Session.Replace a; Session.Replace b ]
    let roots = [ { Module = b.Id; Name = "it" } ]
    let build snapshot (reply: Session.Reply) cache =
        match
            Build.incremental "Program" Generated.library catalog snapshot reply.Interfaces roots None cache false false
        with
        | Ok result -> result
        | Error problems -> failwith (String.Join("\n", problems))
    let cache, _, _ = build first reply Build.empty
    let changed = {
        a with
            Text =
                "module A exposing (f)\ntype Hidden a = Hidden a\nhidden : Hidden a -> a\n"
                + "hidden (Hidden x) = x\nf x = x\n"
    }
    let next, reply = Session.update 2L [ Session.Replace changed ] first
    let _, bundle, work = build next reply cache
    Assert.Equal<ModuleId list>([ a.Id ], work.Compiled)
    use loaded = Incremental.load bundle
    loaded.Image.Start()
    Assert.Equal(4L, loaded.Assembly.GetType("B").GetProperty("it").GetValue(null) :?> int64)

[<Fact>]
let ``cached core gives cold assembly bytes over seeded edits, removals and public changes`` () =
    let catalog = catalog.Value
    let random = Random 20261220
    let initial, initialCache = libraries.Value
    let mutable snapshot = initial
    let mutable cache = initialCache
    for version in 1L .. 12L do
        let number = random.Next(1, 100)
        let extra = if random.Next(2) = 0 then "" else ", text = \"new\""
        let a = source "A" $"module A exposing (f)\nf n = {{ value = n + {number}{extra} }}\n"
        let b = source "B" "module B exposing (it)\nimport A\nit = (A.f 4).value\n"
        let optional = source "Optional" $"module Optional exposing (it)\nit = {number}\n"
        let files = if version % 2L = 0L then [ a; b; optional ] else [ a; b ]
        let edits = List.map Session.Replace files @ (if version % 2L = 0L then [] else [ Session.Remove optional.Id ])
        let next, reply = Session.update version edits snapshot
        Assert.Empty reply.Diagnostics
        let updated, incremental, _ = Build.prepare catalog next reply.Interfaces cache
        let fresh, coldReply, coldCache = cold files version
        let _, cold, _ = Build.prepare catalog fresh coldReply.Interfaces coldCache
        let roots = [ { Module = b.Id; Name = "it" } ]
        let image modules = Generated.image (Bootstrap.contents catalog) modules roots
        Assert.Equal<byte array>(image cold, image incremental)
        snapshot <- next
        cache <- updated

let private chainChoices () =
    // Invalid combinations exercise recovery before the next edit.
    let choices =
        [
            "T",
            [
                "g x y = x + y"
                "g x = \\y -> x + y"
                "g = \\x y -> x - y"
                "g = h 1\nh k x y = x * y + k"
                "g : Int -> Int -> Int\ng x y = x + y"
                "g x y = x + y + 0.5"
            ]
            |> List.collect (fun g ->
                [ "type K = P Int | Q"; "type K = Q | P Int"; "type K = Q | R | P Int"; "type K = P Int" ]
                |> List.map (fun k ->
                    "module T exposing (K(..), g, p, r)\n" + k + "\n" + g + "\np = P 7\nr = { one = 1 }\n"))
            "A",
            [
                "f = T.g"
                "f x y = T.g x y"
                "f x = T.g x"
                "f = inner\ninner = T.g"
                "f = inner\ninner x y = T.g y x"
                "f = \\x -> T.g x"
            ]
            |> List.collect (fun f ->
                [ "k = T.p"; "k = T.P 3"; "type Own = Own\nown = Own\nk = T.p" ]
                |> List.collect (fun k ->
                    [ "r = T.r"; "r = { one = 1, two = own2 }\nown2 = 'c'" ]
                    |> List.map (fun r -> "module A exposing (f, k, r)\nimport T\n" + f + "\n" + k + "\n" + r + "\n")))
            "B",
            [ "go = A.f"; "go x = A.f x"; "go x y = A.f x y + 1" ]
            |> List.map (fun go ->
                "module B exposing (go, kept, row)\nimport A\n" + go + "\nkept = [ A.k ]\nrow = A.r\n")
            "C",
            [
                "it = ( round (B.go 4 2), List.length B.kept, B.row.one )"
                "it = ( List.foldl (\\n all -> n + all) 0 (List.map (B.go 4) [ 1, 2 ]) |> round, "
                + "List.length (B.kept ++ B.kept), .one B.row )"
            ]
            |> List.map (fun it -> "module C exposing (it)\nimport B\n" + it + "\n")
        ]
        |> List.map (fun (name, texts) -> name, Array.ofList texts)
    choices

[<Fact>]
let ``edits along a chain of modules give what a cold build gives`` () =
    let choices = chainChoices ()
    let catalog = catalog.Value
    let random = Random 41
    let roots = [ { Module = (source "C" "").Id; Name = "it" } ]
    let build snapshot (reply: Session.Reply) cache =
        match
            Build.incremental "Program" Generated.library catalog snapshot reply.Interfaces roots None cache false false
        with
        | Ok result -> result
        | Error problems -> failwith (String.Join("\n", problems))
    let chosen = choices |> List.map (fun (name, _) -> name, 0) |> dict |> System.Collections.Generic.Dictionary
    let files () = [ for name, texts in choices -> source name texts[chosen[name]] ]
    let initial, first, initialCache = cold (files ()) 1L
    let mutable snapshot = initial
    Assert.Empty first.Diagnostics
    let mutable cache, _, _ = build snapshot first initialCache
    let mutable compared = 0
    for version in 2L .. 40L do
        let name, texts = choices[random.Next choices.Length]
        chosen[name] <- random.Next texts.Length
        let next, reply = Session.update version [ Session.Replace(source name texts[chosen[name]]) ] snapshot
        snapshot <- next
        if reply.Diagnostics.IsEmpty then
            let updated, bundle, _ = build next reply cache
            cache <- updated
            let cold, coldReply, coldCache = cold (files ()) version
            let _, fresh, _ = build cold coldReply coldCache
            let told = String.Join("\n", files () |> List.map _.Text)
            for KeyValue(part, bytes) in fresh.Assemblies do
                Assert.True(
                    bytes.AsSpan().SequenceEqual(bundle.Assemblies[part].AsSpan()),
                    $"{part} differs at {version}, after {name} changed:\n{told}"
                )
                Assert.Empty(Generated.verifyReferences bundle.Assemblies bytes)
            use running = Incremental.load bundle
            running.Image.Start()
            compared <- compared + 1
    Assert.True(compared > 20, $"only {compared} builds were compared")
