/// Tests in this collection run alone: they measure time or replace process-wide state. Every other test class runs
/// in parallel with the rest (xunit.runner.json).
namespace DotElm.Tests

open Xunit

[<CollectionDefinition("serial", DisableParallelization = true)>]
type SerialCollection() = class end
