module Trial.CSharp

open System
open System.IO
open System.Text
open Microsoft.CodeAnalysis
open Microsoft.CodeAnalysis.CSharp
open Trial.Core
open Trial.Lower

let rec ty =
    function
    | I -> "long"
    | B -> "bool"
    | V n -> n
    | Named(n, ts) -> n + generic ts
    | Fn(xs, r) -> "System.Func" + generic (xs @ [ r ])

and generic ts =
    if List.isEmpty ts then
        ""
    else
        "<" + (List.map ty ts |> String.concat ",") + ">"

let parameters ps = generic (List.map V ps)

let arguments xs =
    xs |> List.map (fun (n, t) -> ty t + " " + n) |> String.concat ","

let rec expression (v: Value) =
    let args xs =
        List.map expression xs |> String.concat ","

    match v.Op with
    | Num n ->
        if n = Int64.MinValue then
            "long.MinValue"
        else
            string n + "L"
    | Boolean b -> if b then "true" else "false"
    | Local "self" -> "this"
    | Local n -> n
    | Default -> "default(" + ty v.Ty + ")"
    | Binary(s, a, b) -> "checked(" + expression a + " " + s + " " + expression b + ")"
    | Invoke(n, ts, xs) -> "Program." + n + generic ts + "(" + args xs + ")"
    | Apply(f, xs) -> expression f + "(" + args xs + ")"
    | New(n, ts, xs) -> "new " + n + generic ts + "(" + args xs + ")"
    | Get(x, n) -> "(" + expression x + ")." + n
    | Closure(n, ts, xs) -> "new " + ty v.Ty + "(new " + n + generic ts + "(" + args xs + ").Invoke)"

let source (m: Trial.Lower.Module) =
    let s = StringBuilder()
    let line (x: string) = s.AppendLine(x) |> ignore

    let rec statements args code =
        for statement in code do
            match statement with
            | Set(n, v) -> line (n + " = " + expression v + ";")
            | Return v -> line ("return " + expression v + ";")
            | Recur xs ->
                List.zip args xs
                |> List.iter (fun ((n, _), v) -> line (n + " = " + expression v + ";"))

                line "continue;"
            | Branch(v, a, b) ->
                line ("if (" + expression v + ") {")
                statements args a
                line "} else {"
                statements args b
                line "}"
            | Switch(v, bs, d) ->
                line ("switch (" + expression v + ") {")

                for n, b in bs do
                    line ("case " + string n + "L: {")
                    statements args b
                    line "break; }"

                line "default: {"
                statements args d
                line "break; } }"

    let method (m: Method) =
        line (
            "public "
            + (if m.Instance then "" else "static ")
            + ty m.Result
            + " "
            + m.Name
            + parameters m.Parameters
            + "("
            + arguments m.Args
            + ") {"
        )

        for n, t in m.Locals do
            line (ty t + " " + n + " = default;")

        line "while (true) {"
        statements m.Args m.Code
        line "} }"

    line "#pragma warning disable CS0162, CS0219"

    for c in m.Classes do
        line ("public sealed class " + c.Name + parameters c.Parameters + " {")

        for n, t in c.Fields do
            line ("public readonly " + ty t + " " + n + ";")

        line ("public " + c.Name + "(" + arguments c.Fields + ") {")

        for n, _ in c.Fields do
            line ("this." + n + " = " + n + ";")

        line "}"

        for m in c.Methods do
            method m

        line "}"

    line "public static class Program {"

    for m in m.Methods do
        method m

    line "}"
    s.ToString()

// Generated code uses only corelib, just like the IL emitter. Loading the entire
// platform reference set would add avoidable Roslyn startup and binding cost.
let references =
    lazy [| MetadataReference.CreateFromFile(typeof<obj>.Assembly.Location) :> MetadataReference |]

let generate name m =
    let text = source m

    let compilation =
        CSharpCompilation.Create(
            name,
            [ CSharpSyntaxTree.ParseText(text) ],
            references.Value,
            CSharpCompilationOptions(
                OutputKind.DynamicallyLinkedLibrary,
                optimizationLevel = OptimizationLevel.Release,
                checkOverflow = true,
                deterministic = true,
                concurrentBuild = false
            )
        )

    use stream = new MemoryStream()
    let result = compilation.Emit(stream)

    if not result.Success then
        File.WriteAllText("failed.cs", text)
        failwith (result.Diagnostics |> Seq.map string |> String.concat "\n")

    stream.ToArray()
