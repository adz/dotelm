/// What holds for a run of all tests together: which begin first, and what is cleared away when the last one has ended.
namespace DotElm.Tests

open System
open System.Collections.Concurrent
open System.Collections.Generic
open System.Reflection
open Xunit
open Xunit.Abstractions
open Xunit.Sdk

/// What the tests share until the last one has ended.
module AtEnd =
    let private work = ConcurrentStack<unit -> unit>()

    /// Does this after the last test. When the process itself ends it is too late: it may be stopped in the middle.
    let run (action: unit -> unit) = work.Push action

    let internal all () =
        for action in work do
            action ()

/// The tests of this module run beside each other, where usually only modules do. They have to have nothing in common
/// that one of them changes.
[<AttributeUsage(AttributeTargets.Class)>]
type SideBySideAttribute() =
    inherit Attribute()

/// xunit runs collections of tests side by side, so each test of such a module gets a collection of its own.
type private Discoverer(assembly, information, diagnostics) =
    inherit XunitTestFrameworkDiscoverer(assembly, information, diagnostics)
    override _.FindTestsForMethod(test, withSource, messages, options) =
        let given = test.TestClass
        let isApart = given.Class.GetCustomAttributes typeof<SideBySideAttribute> |> Seq.isEmpty |> not
        let test =
            if isApart then
                let collection =
                    TestCollection(given.TestCollection.TestAssembly, null, given.TestCollection.DisplayName)
                TestMethod(TestClass(collection, given.Class), test.Method) :> ITestMethod
            else
                test
        base.FindTestsForMethod(test, withSource, messages, options)

type private Runner(assembly, cases, diagnostics, messages, options) =
    inherit XunitTestAssemblyRunner(assembly, cases, diagnostics, messages, options)
    override this.BeforeTestAssemblyFinishedAsync() =
        this.Aggregator.Run(fun () -> AtEnd.all ())
        base.BeforeTestAssemblyFinishedAsync()

type private Executor(name, information, diagnostics) =
    inherit XunitTestFrameworkExecutor(name, information, diagnostics)
    override this.RunTestCases(cases, messages, options) =
        let runner = new Runner(this.TestAssembly, cases, this.DiagnosticMessageSink, messages, options)
        runner.RunAsync().ContinueWith(fun (_: Threading.Tasks.Task<RunSummary>) -> runner.Dispose()) |> ignore

/// The usual framework, which also does the work of `AtEnd` and knows `SideBySide`.
type Framework(messages: IMessageSink) =
    inherit XunitTestFramework(messages)
    override this.CreateDiscoverer(assembly: IAssemblyInfo) =
        new Discoverer(assembly, this.SourceInformationProvider, this.DiagnosticMessageSink)
    override this.CreateExecutor(name: AssemblyName) =
        new Executor(name, this.SourceInformationProvider, this.DiagnosticMessageSink)

/// The slowest classes begin first, or one of them goes on alone when all others have ended. The rest is in any order.
type SlowestFirst() =
    let slowest = [
        "ProvingAgainTests"
        "ElmNativeTests"
        "NewTests"
        "ResidentTests"
        "TestingAgainTests"
        "InspectTests"
        "KeptRuleTests"
        "SimulatedDiskTests"
        "InElmTests"
        "ExeTests"
        "ChecksTests"
        "SimulateTests"
        "ReplayTests"
        "TestWorkerTests"
        "CheckTests"
    ]
    let place (collection: ITestCollection) =
        slowest
        |> List.tryFindIndex (fun name -> collection.DisplayName.EndsWith("." + name))
        |> Option.defaultValue slowest.Length
    interface ITestCollectionOrderer with
        member _.OrderTestCollections(collections: IEnumerable<ITestCollection>) =
            collections |> Seq.sortBy (fun collection -> place collection, collection.UniqueID)

[<assembly: TestFramework("DotElm.Tests.Framework", "DotElm.Tests")>]
[<assembly: TestCollectionOrderer("DotElm.Tests.SlowestFirst", "DotElm.Tests")>]
do ()
