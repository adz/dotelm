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
type Binding = { Method: string; Literal: string option; Placed: bool; Parameters: Shape list; Result: Shape }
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
                    Parameters = [
                        for item in Array.truncate binding.Filled (binding.Method.GetParameters()) ->
                            shapeOf item.ParameterType
                    ]
                    Result = shapeOf binding.Method.ReturnType
                })
            Classes = Generated.library.Types |> Map.map (fun _ kind -> className kind)
        }

/// With the places counted in instructions, as in the text of an assembly.
let private counted (text: string) =
    let lines = text.Split '\n' |> List.ofArray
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
    fun name ->
        match names.TryGetValue name with
        | true, short -> Some short
        | _ -> None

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
    let takes, result = InElm.typesOf "Instructions" "write"
    let given: obj list = [ outside.Value; schemes; homes; ElmFlatTests.programOf program ]
    let theirs = InElm.call "Instructions" "write" (List.map2 ElmValues.toElm takes given)
    let texts = Dictionary<int, string>()
    for item in result.GetMethod("ToArray").Invoke(theirs, null) :?> Array do
        let part name = item.GetType().GetField(name: string).GetValue item
        texts[int (part "Item0" :?> int64)] <- string (part "Item1")
    let ours = Generated.image contents modules roots |> Disassembly.methods (shortNames program roots) |> Map.ofList
    let different = [
        for item in program.Methods do
            let expected = Map.tryFind $"@{item.Id}" ours |> Option.defaultValue [ "no such method" ]
            let actual = counted texts[item.Id]
            if expected <> actual then
                let same = Seq.zip expected actual |> Seq.takeWhile (fun (one, other) -> one = other) |> Seq.length
                let part lines = lines |> List.skip (max 0 (same - 3)) |> List.truncate 8 |> String.concat "\n    "
                $"{item.Home.Id.Name}.{item.Name}, line {same}:\n    {part expected}\n  Elm:\n    {part actual}"
    ]
    if not different.IsEmpty then
        let first = different |> List.truncate 12 |> String.concat "\n"
        failwith $"{different.Length} of {program.Methods.Length} methods differ\n{first}"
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
