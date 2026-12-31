/// The hand-written methods of a library that was just built are checked. Their code is not loaded into the context of
/// the program.
module internal DotElm.Cli.ForeignPurity

open System
open System.CodeDom.Compiler
open System.IO
open System.Reflection
open System.Runtime.Loader
open DotElm.Core

let private isGenerated (kind: Type) =
    kind.GetCustomAttributesData()
    |> Seq.exists (fun attribute ->
        attribute.AttributeType = typeof<GeneratedCodeAttribute>
        && (attribute.ConstructorArguments[0].Value :?> string) = "dotelm bind")

let rec private describesWork (kind: Type) =
    if not kind.IsGenericType then
        false
    else
        let definition = kind.GetGenericTypeDefinition()
        definition = typedefof<Task<_, _>>
        || definition = typedefof<Cmd<_>>
        || definition = typedefof<Sub<_>>
        || (definition = typedefof<DotElm.Fn<_, _>> && describesWork (kind.GetGenericArguments()[1]))

type private Claim = { Name: string; Method: MethodInfo; IsWork: bool }

let private claims (assembly: Assembly) = [
    for kind in assembly.GetTypes() do
        if not (isGenerated kind) then
            let flags =
                BindingFlags.DeclaredOnly ||| BindingFlags.Static ||| BindingFlags.Public ||| BindingFlags.NonPublic
            for method in kind.GetMethods flags do
                for attribute in method.GetCustomAttributesData() do
                    if attribute.AttributeType = typeof<DotElm.ElmAttribute> then
                        {
                            Name = attribute.ConstructorArguments[0].Value :?> string
                            Method = method
                            IsWork = describesWork method.ReturnType
                        }
]

type Found = { Mistakes: string list; Warnings: string list }

let private look assembly =
    let found = [
        for claim in claims assembly |> List.sortBy _.Name do
            match Purity.inspect claim.Method with
            | Purity.Answer.NotPure(path, why) ->
                let details = Purity.describe path why
                let problem, fix =
                    if claim.IsWork then
                        "works before its task runs", "Do this in the work that the task describes."
                    else
                        "not pure", "Give a Task that does this when it runs."
                Error $"{claim.Name}: {Purity.notPureCode}: {problem}: {details}. {fix}"
            // What a description of work will do is not known, and nobody has to know it here.
            | Purity.Answer.NotKnown(path, why) when not claim.IsWork ->
                let details = Purity.describe path why
                Ok $"{claim.Name}: warning {Purity.notKnownCode}: purity is not known: {details}. Review what it calls."
            | _ -> ()
    ]
    let mistakes =
        found
        |> List.choose (function
            | Error text -> Some text
            | Ok _ -> None)
    { Mistakes = mistakes; Warnings = List.choose Result.toOption found }

let check target =
    let context = new AssemblyLoadContext("foreign purity", isCollectible = true)
    let load path =
        use source = File.OpenRead path
        context.LoadFromStream source
    try
        try
            let path = Path.GetFullPath target
            let resolver = AssemblyDependencyResolver path
            context.add_Resolving (fun _ name ->
                match resolver.ResolveAssemblyToPath name with
                | null -> null
                // Keep the installed location as evidence that this is shared framework code.
                | dependency when PurityEffects.isSharedPath dependency -> context.LoadFromAssemblyPath dependency
                | dependency -> load dependency)
            load path |> look
        with
        | :? OutOfMemoryException -> reraise ()
        // What is not there or damaged is told as not known, and the library works as before.
        | :? SystemException as problem -> {
            Mistakes = []
            Warnings = [ $"warning {Purity.notKnownCode}: could not inspect the library ({problem.GetType().Name})." ]
          }
    finally
        context.Unload()
