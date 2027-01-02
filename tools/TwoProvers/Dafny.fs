/// Dafny in this process, so that it starts once for all programs.
module DotElm.TwoProvers.Dafny

open System
open System.IO
open System.Reflection
open System.Runtime.Loader

let private folder =
    let packages =
        match Environment.GetEnvironmentVariable "NUGET_PACKAGES" with
        | null
        | "" -> Path.Combine(Environment.GetFolderPath Environment.SpecialFolder.UserProfile, ".nuget", "packages")
        | found -> found
    Path.Combine(packages, "dafny", "4.11.0", "tools", "net8.0", "any")

let private entry =
    lazy
        // Boogie finds its part for z3 by loading it itself, which only works in this context.
        (let context = AssemblyLoadContext.Default
         context.add_Resolving (fun context name ->
             let path = Path.Combine(folder, name.Name + ".dll")
             if File.Exists path then context.LoadFromAssemblyPath path else null)
         let driver = context.LoadFromAssemblyPath(Path.Combine(folder, "DafnyDriver.dll"))
         driver
             .GetType("Microsoft.Dafny.DafnyBackwardsCompatibleCli", true)
             .GetMethod("MainWithWriters", BindingFlags.Public ||| BindingFlags.NonPublic ||| BindingFlags.Static))

/// What Dafny writes about a program. Its effort is counted in steps of z3, so a slow computer gives the same answers.
let said (solver: string) (options: string list) (path: string) : string =
    let arguments = [|
        "verify"
        "--solver-path"
        solver
        "--resource-limit"
        "20000000"
        "--show-snippets:false"
        "--allow-warnings"
        yield! options
        path
    |]
    use out = new StringWriter()
    let given: obj array = [| out; out; TextReader.Null; arguments |]
    match entry.Value.Invoke(null, given) with
    | :? Threading.Tasks.Task as task -> task.Wait()
    | _ -> ()
    out.ToString()
