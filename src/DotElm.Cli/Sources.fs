/// The Elm files of a project, the places in them, and what can be wrong there.
module DotElm.Cli.Sources

[<Struct>]
type Position = { Offset: int; Line: int; Column: int }

[<Struct>]
type SourceRange = { Start: Position; End: Position }

[<StructuralEquality; StructuralComparison>]
type ModuleId = { Package: string; Name: string list }

[<StructuralEquality; StructuralComparison>]
type GlobalName = { Module: ModuleId; Name: string }

type SourceFile = { Id: ModuleId; Path: string; Text: string }

type Related = { Path: string; Range: SourceRange; Message: string }

type Diagnostic = {
    Id: string
    Code: string
    Path: string
    Range: SourceRange
    Expected: string
    Found: string
    Hint: string
    Related: Related list
}
