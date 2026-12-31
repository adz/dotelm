/// A freshly built library's hand-written methods are checked without loading code into the program's context.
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
    if not kind.IsGenericType then false
    else
        let definition = kind.GetGenericTypeDefinition()
        definition = typedefof<Task<_, _>> || definition = typedefof<Cmd<_>> || definition = typedefof<Sub<_>>
        || (definition = typedefof<DotElm.Fn<_, _>> && describesWork (kind.GetGenericArguments()[1]))

let private claims (assembly: Assembly) = [
    for kind in assembly.GetTypes() do
        if not (isGenerated kind) then
            let flags = BindingFlags.DeclaredOnly ||| BindingFlags.Static ||| BindingFlags.Public
                        ||| BindingFlags.NonPublic
            for method in kind.GetMethods flags do
                if not (describesWork method.ReturnType) then
                    for attribute in method.GetCustomAttributesData() do
                        if attribute.AttributeType = typeof<DotElm.ElmAttribute> then
                            yield (attribute.ConstructorArguments[0].Value :?> string), method
]

let private warnings assembly = [
    for name, method in claims assembly |> List.sortBy fst do
        match Purity.inspect method with
        | Purity.Answer.Pure -> ()
        | Purity.Answer.NotPure(path, why) ->
            let details = Purity.describe path why
            yield $"{name}: warning {Purity.notPureCode}: not pure: {details}. Return a description of the work."
        | Purity.Answer.NotKnown(path, why) ->
            let details = Purity.describe path why
            yield $"{name}: warning {Purity.notKnownCode}: purity is not known: {details}. Review what it calls."
]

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
            load path |> warnings
        with
        | :? OutOfMemoryException -> reraise ()
        | :? SystemException as problem ->
            [ $"warning {Purity.notKnownCode}: could not inspect the library ({problem.GetType().Name})." ]
    finally
        context.Unload()
