module Termacy.Elm.Tests.BuildTests

open System
open Termacy.Elm.Compiler
open Termacy.Elm.Compiler.Checking
open Termacy.Elm.Tests.GenerateTests
open Xunit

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
        match Build.incremental "Program" Generated.library catalog snapshot reply.Interfaces roots None cache with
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
        match Build.incremental "Program" Generated.library catalog snapshot reply.Interfaces roots None cache with
        | Ok result -> result
        | Error problems -> failwith (String.Join("\n", problems))
    let cache, _, _ = build first reply Build.empty
    let changed = { a with Text = "module A exposing (f)\ntype Hidden a = Hidden a\nhidden : Hidden a -> a\nhidden (Hidden x) = x\nf x = x\n" }
    let next, reply = Session.update 2L [ Session.Replace changed ] first
    let _, bundle, work = build next reply cache
    Assert.Equal<ModuleId list>([ a.Id ], work.Compiled)
    use loaded = Incremental.load bundle
    loaded.Image.Start()
    Assert.Equal(4L, loaded.Assembly.GetType("B").GetProperty("it").GetValue(null) :?> int64)

[<Fact>]
let ``module assemblies are cold identical after seeded shape and dependency edits`` () =
    let catalog = catalog.Value
    let random = Random 8128
    let mutable snapshot = Session.empty catalog
    let mutable cache = Build.empty
    for version in 1L..12L do
        let number = random.Next(1, 100)
        let extra = if random.Next(2) = 0 then "" else ", text = \"new\""
        let a = source "A" $"module A exposing (Box(..), f)\ntype Box a = Box a\nf n = Box {{ value = n + {number}{extra} }}\n"
        let b = source "B" "module B exposing (it)\nimport A exposing (Box(..))\nit : Int\nit = case A.f 4 of\n    Box row -> row.value\n"
        let files = [ a; b ]
        let next, reply = Session.update version (List.map Session.Replace files) snapshot
        Assert.Empty reply.Diagnostics
        let roots = [ { Module = b.Id; Name = "it" } ]
        let build snapshot (reply: Session.Reply) cache =
            match Build.incremental "Program" Generated.library catalog snapshot reply.Interfaces roots None cache with
            | Ok result -> result
            | Error problems -> failwith (String.Join("\n", problems))
        let updated, incremental, _ = build next reply cache
        let cold, coldReply = Session.empty catalog |> Session.update version (List.map Session.Replace files)
        let _, fresh, _ = build cold coldReply Build.empty
        Assert.Equal<string list>(Map.keys fresh.Assemblies |> List.ofSeq, Map.keys incremental.Assemblies |> List.ofSeq)
        for KeyValue(name, bytes) in fresh.Assemblies do
            Assert.Equal<byte array>(bytes, incremental.Assemblies[name])
            Assert.Empty(Generated.verifyReferences incremental.Assemblies bytes)
        use running = Incremental.load incremental
        running.Image.Start()
        Assert.Equal(int64 (number + 4), running.Assembly.GetType("B").GetProperty("it").GetValue(null) :?> int64)
        snapshot <- next
        cache <- updated

[<Fact>]
let ``cached core gives cold assembly bytes over seeded edits, removals and public changes`` () =
    let catalog = catalog.Value
    let random = Random 20261220
    let mutable snapshot = Session.empty catalog
    let mutable cache = Build.empty
    for version in 1L..12L do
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
        let fresh, coldReply = Session.empty catalog |> Session.update version (List.map Session.Replace files)
        let _, cold, _ = Build.prepare catalog fresh coldReply.Interfaces Build.empty
        let roots = [ { Module = b.Id; Name = "it" } ]
        let image modules = Generated.image (Bootstrap.contents catalog) modules roots
        Assert.Equal<byte array>(image cold, image incremental)
        snapshot <- next
        cache <- updated
