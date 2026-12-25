/// Small stand-ins for Elm's core modules, written as Elm signatures. They exist so that checker stages can be tested
/// before the real packages can be checked, and they never describe anything the tests then take from the checker.
module DotElm.Tests.CheckingFixtures

open DotElm.Compiler
open DotElm.Compiler.Checking
open DotElm.Tests.MarkedSource
open Xunit

let parse source =
    match Parser.parseModule source with
    | Ok tree -> tree
    | Error errors -> failwith $"the fixture does not parse: {errors.Head}"

let core = "elm/core@1.0.5"
let moduleId package (name: string) = { Package = package; Name = List.ofArray (name.Split '.') }
let global' package home name = { Module = moduleId package home; Name = name }

let private primitives = [
    Primitive.Int, "Basics", "Int"
    Primitive.Float, "Basics", "Float"
    Primitive.Bool, "Basics", "Bool"
    Primitive.Char, "Char", "Char"
    Primitive.String, "String", "String"
    Primitive.List, "List", "List"
]

let private intrinsic (_, home, name) =
    let parameters = if name = "List" then [ { Id = 0; Constraint = Constraint.Any; RecordOnly = false } ] else []
    global' core home name, { Name = global' core home name; Parameters = parameters; Shape = TypeShape.Intrinsic }

let private defaults =
    (parse
        "module D exposing (..)\nimport Basics exposing (..)\nimport List exposing (List, (::))\nimport Maybe exposing (Maybe(..))\nimport Result exposing (Result(..))\nimport String exposing (String)\nimport Char exposing (Char)\nimport Tuple\nimport Debug\nd = ()\n")
        .Imports
    |> List.map _.Value

let private emptyContext id path source = {
    Source = { Id = id; Path = path; Text = source }
    Problems = []
    Damage = []
    VisibleModules = Map.empty
    Dependencies = Map.empty
    Origins = Map.empty
    Primitives = primitives |> List.map (fun (primitive, home, name) -> primitive, global' core home name) |> Map.ofList
    PrimitiveScope = primitives |> List.map (fun (_, home, name) -> name, global' core home name) |> Map.ofList
    Defaults = []
    AddedValues = Map.empty
    TypeHeaders = primitives |> List.map intrinsic |> Map.ofList
    KernelViews = Map.empty
    AllowOperators = false
    AllowKernel = false
    RepeatedImports = RepeatedImports.Refused
    AllowPorts = false
    AllowForeign = false
    Hidden = Set.empty
    PortRules = []
    PortPayload = { Atoms = Set.empty; Containers = Set.empty; Unit = false; Tuples = false; Records = false }
}

let private withDependencies (dependencies: Interface list) (context: ModuleContext) = {
    context with
        VisibleModules = dependencies |> List.map (fun contract -> contract.Module.Name, contract.Module) |> Map.ofList
        Dependencies =
            dependencies |> List.map (fun contract -> contract.Module, Dependency.Ready contract) |> Map.ofList
}

/// An interface from a module of signatures. Definitions have the body `()`, which nothing here ever checks.
let signatures package name (dependencies: Interface list) source : Interface =
    let context = {
        (emptyContext (moduleId package name) (name + ".elm") source |> withDependencies dependencies) with
            AllowOperators = true
    }
    let resolved = Resolve.run context (parse source)
    if not resolved.Diagnostics.IsEmpty then failwith (Diagnostics.text resolved.Diagnostics)
    let resolved = resolved.Value
    let annotated =
        Map.ofList [
            for group in resolved.Groups do
                for binding in group.Bindings do
                    match binding.Head, binding.Annotation with
                    | BindingHead.Function(binder, _), Some scheme ->
                        binder.Id,
                        { ValueInfo.Name = binder.Global.Value; Scheme = scheme; Kind = ValueKind.Definition }
                    | head, _ -> failwith $"{head} has no signature"
        ]
    let values =
        (resolved.StaticValues |> Map.toList)
        @ (annotated |> Map.toList |> List.map (fun (_, info) -> info.Name.Name, info))
        |> Map.ofList
    let isPrimitive = fun name -> primitives |> List.exists (fun (_, home, text) -> name = global' core home text)
    {
        Module = context.Source.Id
        Values =
            values
            |> Map.filter (fun name info ->
                resolved.Exports.Values.Contains name
                && (name = "True" || name = "False" || not (isPrimitive info.Name)))
        Types =
            resolved.Types
            |> Map.toList
            |> List.choose (fun (name, info) ->
                Map.tryFind name.Name resolved.Exports.Types
                |> Option.map (fun visible ->
                    let shape =
                        match info.Shape with
                        | TypeShape.Union _ when isPrimitive name && name.Name <> "Bool" -> TypeShape.Intrinsic
                        | TypeShape.Union _ when not visible -> TypeShape.Opaque
                        | shape -> shape
                    name.Name, { info with Shape = shape }))
            |> Map.ofList
        Operators =
            resolved.Operators
            |> Map.toList
            |> List.choose (fun (name, operator) ->
                match operator.Function with
                | Reference.Local id when resolved.Exports.Operators.Contains name ->
                    Some(
                        name,
                        {
                            OperatorInfo.Name = operator.Name
                            Function = annotated[id]
                            Precedence = operator.Precedence
                            Associativity = operator.Associativity
                        }
                    )
                | _ -> None)
            |> Map.ofList
        ReferencedTypes = Map.empty
    }

let private sign (lines: string) =
    lines.Split('\n', System.StringSplitOptions.RemoveEmptyEntries ||| System.StringSplitOptions.TrimEntries)
    |> Array.map (fun line -> $"{line}\n{line.Substring(0, line.IndexOf ' ')} =\n    ()\n")
    |> String.concat "\n"

let private basics =
    signatures
        core
        "Basics"
        []
        ("module Basics exposing (..)\n"
         + "infix right 0 (<|) = apL\ninfix left 0 (|>) = apR\ninfix right 2 (||) = or\ninfix right 3 (&&) = and\ninfix non 4 (==) = eq\ninfix non 4 (/=) = neq\ninfix non 4 (<) = lt\ninfix non 4 (>) = gt\ninfix right 5 (++) = append\ninfix left 6 (+) = add\ninfix left 6 (-) = sub\ninfix left 7 (*) = mul\ninfix left 7 (/) = fdiv\ninfix left 7 (//) = idiv\ninfix right 8 (^) = pow\ninfix left 9 (<<) = composeL\ninfix right 9 (>>) = composeR\n"
         + "type Int = Int\ntype Float = Float\ntype Bool = True | False\ntype Order = LT | EQ | GT\ntype Never = JustOneMore Never\n"
         + sign
             """apL : (a -> b) -> a -> b
            apR : a -> (a -> b) -> b
            or : Bool -> Bool -> Bool
            and : Bool -> Bool -> Bool
            eq : a -> a -> Bool
            neq : a -> a -> Bool
            lt : comparable -> comparable -> Bool
            gt : comparable -> comparable -> Bool
            append : appendable -> appendable -> appendable
            add : number -> number -> number
            sub : number -> number -> number
            mul : number -> number -> number
            fdiv : Float -> Float -> Float
            idiv : Int -> Int -> Int
            pow : number -> number -> number
            composeL : (b -> c) -> (a -> b) -> a -> c
            composeR : (a -> b) -> (b -> c) -> a -> c
            identity : a -> a
            always : a -> b -> a
            not : Bool -> Bool
            max : comparable -> comparable -> comparable
            compare : comparable -> comparable -> Order
            toFloat : Int -> Float""")

let private list =
    signatures
        core
        "List"
        [ basics ]
        ("module List exposing (..)\nimport Basics exposing (..)\ninfix right 5 (::) = cons\n"
         + sign
             """cons : a -> List a -> List a
            map : (a -> b) -> List a -> List b
            sort : List comparable -> List comparable
            foldl : (a -> b -> b) -> b -> List a -> b""")

let coreModules = [
    basics
    { list with Types = Map.ofList [ "List", snd (intrinsic (Primitive.List, "List", "List")) ] }
    signatures
        core
        "Maybe"
        [ basics ]
        ("module Maybe exposing (..)\ntype Maybe a = Just a | Nothing\n" + sign "withDefault : a -> Maybe a -> a")
    signatures core "Result" [ basics ] "module Result exposing (..)\ntype Result error value = Ok value | Err error\n"
    signatures
        core
        "String"
        [ basics ]
        ("module String exposing (..)\ntype String = String\n" + sign "length : String -> Int\nfromInt : Int -> String")
    signatures core "Char" [ basics ] ("module Char exposing (..)\ntype Char = Char\n" + sign "toCode : Char -> Int")
    signatures core "Tuple" [ basics ] ("module Tuple exposing (..)\n" + sign "first : (a, b) -> a")
    signatures core "Debug" [ basics ] ("module Debug exposing (..)\n" + sign "toString : a -> String")
]

/// A context as an ordinary application module gets it, with more modules beside the core ones.
let application (dependencies: Interface list) source = {
    (emptyContext (moduleId "app" "M") "M.elm" source |> withDependencies (coreModules @ dependencies)) with
        Defaults = defaults
}

let app name source =
    signatures
        "app"
        name
        coreModules
        ($"module {name} exposing (..)\nimport Basics exposing (..)\nimport Maybe exposing (Maybe(..))\n" + source)

/// One expected error: the number of its mark, its code, what was expected, what was found, and any related places.
type Expected = { Mark: int; Code: string; Wanted: string; Found: string; Near: (int * string) list }
let error mark code wanted found = { Mark = mark; Code = code; Wanted = wanted; Found = found; Near = [] }
let near mark message expected = { expected with Near = expected.Near @ [ mark, message ] }

/// Compares every field of every error with what the marks in the source say.
let sameErrorsIn path (fixture: Marked) (expected: Expected list) (actual: Diagnostic list) =
    // Which modules there are is advice with a test of its own: `a wrong name for a module gets the right one`.
    let actual =
        actual
        |> List.map (fun item ->
            if item.Expected = "visible module" || item.Expected = "module qualifier in scope" then
                { item with Hint = Codes.hints[item.Code] }
            else
                item)
    let expected =
        expected
        |> List.mapi (fun position item ->
            let range = fixture.Marks[item.Mark]
            // Two errors can start at one place, such as an operator's left side and the whole of it.
            let index =
                expected
                |> List.take position
                |> List.filter (fun other -> other.Code = item.Code && fixture.Marks[other.Mark].Start = range.Start)
                |> List.length
            let related =
                item.Near
                |> List.map (fun (mark, message) -> {
                    Path = path
                    Range = fixture.Marks[mark]
                    Message = message
                    Origin = None
                })
            Diagnostics.create item.Code path range index item.Wanted item.Found related)
    Assert.Equal(Diagnostics.text expected, Diagnostics.text actual)
    Assert.Equal(Diagnostics.json (fun _ _ -> None) expected, Diagnostics.json (fun _ _ -> None) actual)

let sameErrors fixture expected actual = sameErrorsIn "M.elm" fixture expected actual
