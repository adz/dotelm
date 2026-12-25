module DotElm.Tests.ChecksReadingTests

open System
open DotElm
open DotElm.Compiler
open DotElm.Compiler.Checking
open DotElm.Compiler.Core
open DotElm.Tests.GenerateTests
open Xunit

let private text =
    """module Shapes exposing (..)

import Dict exposing (Dict)
import Set exposing (Set)

type Tree = Leaf | Node Tree Int Tree | Named String Bool | Counted Int

type alias Order =
    { lines : List ( String, Int ), paid : Bool, note : Maybe Char, tree : Tree }

p : Order -> Dict Int String -> List (Result Float (Set Int)) -> Tree -> Bool
p _ _ _ _ =
    True
"""

/// A function of two lists of numbers: whether the first read shape by shape is the second read type by type.
let private comparison home (readers: ChecksReading.Readers) (plan: ChecksInput.Plan) : Definition =
    let expr kind form : Expr = { Type = kind; Site = 0; Form = form }
    let listType, boolType = ChecksInput.listType, ChecksInput.boolType
    let input local = expr listType (Form.Local(local, []))
    let old = plan.Arguments |> List.map (ChecksInput.decode (input 0))
    let same (one: Expr) (other: Expr) =
        let kind = Type.Function(one.Type, Type.Function(one.Type, boolType))
        expr boolType (Form.Apply(expr kind (Form.External("Elm.Kernel.Utils.equal", [ one.Type ])), [ one; other ]))
    let body =
        readers.Arguments plan (input 1) (fun values ->
            let truth value = expr boolType (Form.Constant(Constant.Bool value))
            List.foldBack2
                (fun a b rest -> expr boolType (Form.If(same a b, rest, truth false)))
                old
                values
                (truth true))
    let parameters = [ for local in 0..1 -> { Local = local; Name = $"numbers{local}"; Type = listType } ]
    let kind = Type.Function(listType, Type.Function(listType, boolType))
    { Name = { Module = home; Name = "same" }; Quantified = []; Body = expr kind (Form.Lambda(parameters, body)) }

[<Fact>]
let ``values read type by type are those that the plan describes`` () =
    let modules = lower [ { source "Shapes" text with Path = "checks/Shapes.elm" } ]
    let owner = modules[appModule "Shapes"]
    let types = modules |> Map.values |> Seq.collect _.Types |> Seq.map (fun found -> found.Name, found) |> Map.ofSeq
    let rule = owner.Definitions |> List.collect snd |> List.find (fun definition -> definition.Name.Name = "p")
    let arguments, _ = Arrows.split rule.Body.Type
    // Together they have more shapes than a plan may have.
    for argument in arguments do
        let plan = ChecksInput.makeSampled types [ argument ] 4 |> Result.defaultWith failwith
        Assert.True(plan.Sizes.Length > 3, $"{plan.Sizes.Length}")
        let home = appModule "Reading"
        let readers = ChecksReading.Readers(home, [ plan ])
        let same = comparison home readers plan
        let reading = {
            owner with
                Id = home
                Path = "checks/Reading.elm"
                Types = []
                Externals = modules |> Map.values |> Seq.collect (fun found -> Map.toSeq found.Externals) |> Map.ofSeq
                Definitions = [ true, readers.Definitions; false, [ same ] ]
                Exports = Set.singleton "same"
        }
        let image =
            Generated.image (Bootstrap.contents catalog.Value) (modules.Add(home, reading)) [ same.Name ] |> verified
        let running = Generated.Running image
        try
            running.Start()
            let run =
                running.Assembly
                    .GetType("Reading")
                    .GetMethod("same")
                    .CreateDelegate<Func<ElmList<int64>, ElmList<int64>, bool>>()
            let input values =
                Array.foldBack (fun number rest -> ElmList<int64>(number, rest)) values ElmList<int64>.Empty
            let random = Axial.Random.seeded 1
            for round in 0 .. plan.Sizes.Length * 12 do
                let values = ChecksInput.sample plan round random
                Assert.True(run.Invoke(input values, input (readers.Numbers plan values)), ChecksInput.show plan values)
        finally
            running.Context.Unload()
