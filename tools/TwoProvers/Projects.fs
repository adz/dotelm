/// What both provers are given about a project.
module DotElm.TwoProvers.Projects

open System
open System.Collections
open System.IO
open DotElm.Cli
open DotElm.Cli.Sources
open DotElm.Programs
open Axial

let surroundings =
    Surroundings.ofPairs [
        for item in Environment.GetEnvironmentVariables() |> Seq.cast<DictionaryEntry> ->
            string item.Key, string item.Value
    ]

let orFail result = result |> Result.defaultWith failwith

let libraryOf (project: string) : Native.Own =
    flow {
        let! settings = Settings.read project
        let! listed = Catalogs.listed project settings.Libraries
        let! isLibrary = Catalogs.isLibrary project
        let! assemblies = settings.Libraries |> Flow.traverse ForeignPurity.assembly |> Flow.map (List.choose id)
        let library: Native.Own = {
            RepeatedImports = settings.RepeatedImports
            Unwritten = Settings.Unwritten.NotAsked
            Folders = settings.Libraries
            Code = []
            Listed = listed
            IsLibrary = isLibrary
        }
        let! bound = InlineForeign.prepare project library assemblies
        let code =
            assemblies @ bound
            |> List.distinct
            |> List.map (Path.GetFullPath >> Reflection.Assembly.LoadFrom)
            |> List.filter (fun found ->
                not (List.contains found (typeof<DotElm.Core.Order>.Assembly :: Libraries.officialCode))
                && found.IsDefined(typeof<DotElm.ElmPackageAttribute>, false))
        return { library with Code = code }
    }
    |> Host.run
    |> orFail

let sourcesOf (project: string) : SourceFile list =
    (Project.checksReader project).Read() |> Host.run |> Result.mapError string |> orFail

/// The program for Dafny, for a wish that begins with `dafny`.
let writtenOut (project: string) library (sources: SourceFile list) (wish: string) : string =
    let texts = [ for source in sources -> source.Path, source.Text ]
    let program = Native.said project library Project.Part.Everything texts wish |> Host.run |> orFail
    if program.StartsWith("error\t", StringComparison.Ordinal) then failwith program
    program
