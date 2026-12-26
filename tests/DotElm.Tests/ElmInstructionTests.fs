/// The compiler in Elm chooses the same .NET instructions for each method as the F# one.
module DotElm.Tests.ElmInstructionTests

open System
open System.Collections.Generic
open System.Globalization
open System.IO
open System.Reflection
open DotElm.Compiler
open DotElm.Compiler.Checking
open DotElm.Compiler.Core
open DotElm.Compiler.Generate
open DotElm.Tests.Libraries
open Xunit

/// What Instructions.elm calls these.
type Shape =
    | Own of int
    | Parts of Shape list
type Binding = {
    Method: string
    Literal: string option
    Placed: bool
    Needs: string list
    Parameters: Shape list
    Result: Shape
}
type Request = { Roots: GlobalName list; Main: obj option }
type Outside = { Functions: Map<string, Binding>; Classes: Map<GlobalName, string> }
type Home = { Path: string; Sites: SourceRange list }

let rec private shapeOf (kind: System.Type) =
    if kind.IsGenericMethodParameter then
        Own kind.GenericParameterPosition
    else
        Parts [ for item in kind.GetGenericArguments() -> shapeOf item ]

let private className (kind: System.Type) =
    kind.FullName.Split('+') |> Array.map (fun part -> part.Split('`')[0]) |> String.concat "/"

let private outside =
    let methodName (method: MethodInfo) = $"{className method.DeclaringType}::{method.Name}"
    lazy
        {
            Functions =
                Generated.library.Functions
                |> Map.map (fun _ binding -> {
                    Method = methodName binding.Method
                    Literal = Option.map methodName binding.WithLiteral
                    Placed = binding.Placed
                    Needs = List.map className binding.Needs
                    Parameters = [
                        for item in Array.truncate binding.Filled (binding.Method.GetParameters()) ->
                            shapeOf item.ParameterType
                    ]
                    Result = shapeOf binding.Method.ReturnType
                })
            Classes = Generated.library.Types |> Map.map (fun _ kind -> className kind)
        }

/// With the places counted in instructions, as in the text of an assembly.
let private counted (lines: string list) =
    let places = Dictionary<string, int>()
    let mutable count = 0
    for line in lines.Tail do
        if Char.IsDigit line[0] then places[">" + line.TrimEnd ':'] <- count
        elif not (line.StartsWith ".line") then count <- count + 1
    [
        for line in lines do
            let words = line.Split ' '
            if line.StartsWith "ldstr " then
                line
            elif words[0] = "ldc.r8" then
                "ldc.r8 " + Disassembly.number ((Double.Parse(words[1], CultureInfo.InvariantCulture)))
            elif words.Length > 1 && words[1].StartsWith '>' then
                String.concat " " (words[0] :: [ for place in words[1..] -> $">{places[place]}" ])
            elif not (Char.IsDigit line[0]) then
                line
    ]

/// The short forms that Elm has for the classes and members of a program.
let private shortNames (program: Flat.Program) (roots: GlobalName list) =
    let names = Dictionary<string, string>()
    for item in program.Methods do
        let home =
            let name = String.Join(".", item.Home.Id.Name)
            match item.Home.Id.Package with
            | "app" -> name
            | package -> $"{package.Split('@').[0].Replace('/', '_').Replace('-', '_')}.{name}"
        let isTop = item.Definition.IsSome
        let isPublic = isTop && List.contains { Module = item.Home.Id; Name = item.Name } roots
        let own = if isPublic then item.Name + ".own" else item.Name
        if isTop && item.IsValue then
            names[$"{home}::{item.Name}.make"] <- $"@{item.Id}"
            if item.Keys.IsEmpty then
                names[$"{home}::{item.Name}.get"] <- $"@{item.Id}.get"
                names[$"{home}::{own}"] <- $"${item.Id}"
            else
                names[$"{home}::{own}"] <- $"@{item.Id}.get"
        else
            let full = $"{home}::{own}"
            let count = Seq.initInfinite ((+) 2) |> Seq.find (fun count -> not (names.ContainsKey $"{full}'{count}"))
            names[if names.ContainsKey full then $"{full}'{count}" else full] <- $"@{item.Id}"
        names[$"{home}/{item.Name}"] <- $"^{item.Id}"
        for level in 1 .. (item.Parameters.Length - 1) / 5 do
            names[$"{home}/{item.Name}'{level + 1}"] <- $"^{item.Id}.{level}"
    fun name ->
        match names.TryGetValue name with
        | true, short -> Some short
        | _ -> None

/// The same parts as `Disassembly.parts` has, from the text that Elm writes.
let private partsOf (text: string) =
    let parts = ResizeArray<string * string list>()
    let mutable self = ""
    let mutable about = []
    let mutable lines = text.Split '\n' |> List.ofArray
    let isAbout (line: string) =
        [ ".extends"; ".implements"; ".needs"; ".overrides"; ".property" ] |> List.exists line.StartsWith
    let starts (line: string) =
        [ ".class "; ".field "; ".method "; ".overrides "; ".property " ] |> List.exists line.StartsWith
    let finish () = if self <> "" then parts.Add(self, List.sort about)
    while not lines.IsEmpty do
        let line = lines.Head
        let words = line.Split ' '
        lines <- lines.Tail
        match words[0] with
        | ".class" ->
            finish ()
            self <- String.Join(" ", words[3..])
            about <- [ $".class {words[1]} {words[2]}" ]
        | ".field" ->
            let name = $"{self}::{words[3]}"
            match lines with
            | next :: rest when next.StartsWith ".id" ->
                lines <- rest
                parts.Add(next.Substring 4, [ line ])
            | _ -> parts.Add(name, [ line ])
        | ".method" ->
            let own = lines |> List.takeWhile (starts >> not)
            lines <- List.skip own.Length lines
            let head, code = own |> List.partition (fun line -> line[0] = '.' && not (line.StartsWith ".l"))
            let id = head |> List.tryPick (fun line -> if line.StartsWith ".id" then Some(line.Substring 4) else None)
            let isEmpty (line: string) = line.StartsWith ".id" || line = ".names "
            parts.Add(
                id |> Option.defaultValue $"{self}::{words[4]}",
                line :: List.sort (List.filter (isEmpty >> not) head) @ counted code
            )
        | _ when isAbout line -> about <- line :: about
        | _ -> failwith $"unexpected: {line}"
    finish ()
    List.ofSeq parts

/// The F# version names the assembly of the basic types with a field.
let private isOnlyOurs (name: string, _) = name = "Image::System.Runtime" || name = "<Module>"

let private same modules roots =
    let modules' = Joining.run Generated.library modules |> Shortcuts.run Generated.library |> Inlining.run
    let arity = ElmFlatTests.arityOf modules'
    let contents = Bootstrap.contents catalog.Value
    let program = Flat.build modules' contents (fun view -> arity[view]) roots |> InPlace.run
    let schemes =
        Map.ofList [
            for KeyValue(_, item) in modules' do
                for KeyValue(view, scheme) in item.Externals -> view, scheme
        ]
    let homes = modules' |> Map.map (fun _ item -> { Path = item.Path; Sites = List.ofSeq item.Sites })
    let takes, _ = InElm.typesOf "Classes" "write"
    let given: obj list = [
        { Roots = roots; Main = None }
        outside.Value
        schemes
        homes
        ElmFlatTests.programOf program
    ]
    let text = string (InElm.call "Classes" "write" (List.map2 ElmValues.toElm takes given))
    let theirs = partsOf text |> List.groupBy fst |> List.map (fun (name, all) -> name, List.map snd all) |> Map.ofList
    let ours =
        Generated.image contents modules roots
        |> Disassembly.parts (shortNames program roots)
        |> List.filter (isOnlyOurs >> not)
    let different = [
        for name, expected in ours do
            let actual = Map.tryFind name theirs |> Option.defaultValue [] |> List.tryHead |> Option.defaultValue []
            if expected <> actual then
                let same = Seq.zip expected actual |> Seq.takeWhile (fun (one, other) -> one = other) |> Seq.length
                let part lines =
                    lines |> List.skip (min same (max 0 (same - 3))) |> List.truncate 9 |> String.concat "\n    "
                $"{name}, line {same}:\n    {part expected}\n  Elm:\n    {part actual}"
    ]
    let more = Set.difference (theirs.Keys |> Set.ofSeq) (ours |> List.map fst |> Set.ofList)
    if not different.IsEmpty || not more.IsEmpty then
        let first = different |> List.truncate 14 |> String.concat "\n"
        let extra = more |> Seq.truncate 30 |> String.concat "\n  "
        failwith $"{different.Length} of {ours.Length} parts differ\n{first}\n{more.Count} only in Elm:\n  {extra}"
    program.Methods.Length

[<Fact>]
let ``rare uses of functions, values and records become the same instructions`` () =
    let modules, _ = coreOf [ moduleOf ElmFlatTests.other; moduleOf ElmFlatTests.rare ]
    let roots = ElmFlatTests.everything modules (fun name -> name.Module.Package = "app")
    Assert.True(same modules roots > 100)

[<Fact>]
let ``the compiler in Elm becomes the same instructions`` () =
    let files = Directory.GetFiles(Path.Combine(root, "src/DotElm.InElm/src"), "*.elm") |> Array.sort
    let modules, _ = coreOf [ for path in files -> moduleOf (File.ReadAllText path) ]
    let roots = ElmFlatTests.everything modules (fun name -> name.Module.Package = "app")
    Assert.True(same modules roots > 1000)
