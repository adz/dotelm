/// What `dotelm check` found out about a project, kept in its obj/ so that the next check does only what a change can
/// touch. Every entry stands for exactly the code it was found for, so another version of that code never matches it.
module DotElm.Cli.Remembered

open System
open System.IO
open System.Security.Cryptography
open Axial
open Axial.FileSystem
open DotElm.Cli.Host
open DotElm.Compiler
open DotElm.Compiler.Checking
open DotElm.Compiler.Core

type internal Memory = {
    Proofs: (GlobalName * Checks.KeptProof) list
    /// Test values whose tests all passed.
    Passed: (Fingerprints.Fingerprint * TestAdapter.Passed) list
    /// The parts of the program where the search for missing rules found nothing.
    Searched: Set<string>
}

let internal nothing = { Proofs = []; Passed = []; Searched = Set.empty }

/// Where a project's memory is, and what it holds for: another compiler begins with none.
type Place = {
    /// The folder of the project.
    Project: string
    Path: string
    Key: byte array
}

let private many write (out: BinaryWriter) items =
    out.Write(List.length items)
    List.iter (write out) items
let private several read (from: BinaryReader) = List.init (from.ReadInt32()) (fun _ -> read from)
let private text (out: BinaryWriter) (value: string) = out.Write value
let private readText (from: BinaryReader) = from.ReadString()

let private name (out: BinaryWriter) (name: GlobalName) =
    text out name.Module.Package
    many text out name.Module.Name
    text out name.Name
let private readName (from: BinaryReader) =
    let package = readText from
    let path = several readText from
    { Module = { Package = package; Name = path }; Name = readText from }

let private fingerprint (out: BinaryWriter) (value: UInt128) =
    out.Write(uint64 (value >>> 64))
    out.Write(uint64 (value &&& UInt128.op_Implicit UInt64.MaxValue))
let private readFingerprint (from: BinaryReader) =
    let upper = from.ReadUInt64()
    UInt128(upper, from.ReadUInt64())

let private position (out: BinaryWriter) (place: Position) =
    for number in [ place.Offset; place.Line; place.Column ] do
        out.Write number
let private readPosition (from: BinaryReader) : Position =
    let offset = from.ReadInt32()
    let line = from.ReadInt32()
    { Offset = offset; Line = line; Column = from.ReadInt32() }

let private diagnostic (out: BinaryWriter) (it: Diagnostic) =
    List.iter (text out) [ it.Id; it.Code; it.Path; it.Expected; it.Found; it.Hint ]
    position out it.Range.Start
    position out it.Range.End
let private readDiagnostic (from: BinaryReader) : Diagnostic =
    let words = Array.init 6 (fun _ -> readText from)
    let start = readPosition from
    {
        Id = words[0]
        Code = words[1]
        Path = words[2]
        Range = { Start = start; End = readPosition from }
        Expected = words[3]
        Found = words[4]
        Hint = words[5]
        Related = []
    }

let private proof (out: BinaryWriter) (property: GlobalName, kept: Checks.KeptProof) =
    name out property
    fingerprint out kept.Basis
    out.Write kept.Quick
    out.Write kept.Proof.Samples
    out.Write kept.Proof.StandsAlone
    out.Write kept.Proof.Counterexample.IsSome
    text out (Option.defaultValue "" kept.Proof.Counterexample)
    diagnostic out kept.Proof.Diagnostic
let private readProof (from: BinaryReader) : GlobalName * Checks.KeptProof =
    let property = readName from
    let basis = readFingerprint from
    let quick = from.ReadBoolean()
    let samples = from.ReadInt32()
    let standsAlone = from.ReadBoolean()
    let isExample = from.ReadBoolean()
    let example = readText from
    property,
    {
        Basis = basis
        Quick = quick
        Proof = {
            Property = property
            Verdict = if isExample then Checks.Verdict.Refuted else Checks.Verdict.Proved
            Counterexample = if isExample then Some example else None
            Diagnostic = readDiagnostic from
            Samples = samples
            // Only what is proved or broken is kept, and neither says how many there were.
            Met = samples
            Bound = None
            Reason = None
            Lemmas = []
            StandsAlone = standsAlone
        }
    }

let private finding (out: BinaryWriter) (it: Verification.Finding) =
    out.Write((it.Kind = Verification.Kind.Fuzz))
    text out it.Basis
    out.Write(Option.defaultValue -1 it.Seed)
    out.Write it.Seed.IsSome
    diagnostic out it.Diagnostic
let private readFinding (from: BinaryReader) : Verification.Finding =
    let kind = if from.ReadBoolean() then Verification.Kind.Fuzz else Verification.Kind.Unit
    let basis = readText from
    let seed = from.ReadInt32()
    let seed = if from.ReadBoolean() then Some seed else None
    {
        Kind = kind
        Diagnostic = readDiagnostic from
        Basis = basis
        Dependencies = []
        Seed = seed
        Arguments = None
        Shrink = None
        Diff = None
        ExceptionReason = None
    }

let private suite (out: BinaryWriter) (basis: UInt128, passed: TestAdapter.Passed) =
    fingerprint out basis
    out.Write passed.Slowest
    many finding out passed.Results
let private readSuite (from: BinaryReader) : UInt128 * TestAdapter.Passed =
    let basis = readFingerprint from
    let slowest = from.ReadInt64()
    basis, { Slowest = slowest; Results = several readFinding from }

let private pack (memory: Memory) =
    use bytes = new MemoryStream()
    use out = new BinaryWriter(bytes)
    // The rest is about proofs that rest on others, or that say more than what is written here.
    let isPlain (kept: Checks.KeptProof) =
        let proof = kept.Proof
        proof.Verdict = (if proof.Counterexample.IsSome then Checks.Verdict.Refuted else Checks.Verdict.Proved)
        && proof.Lemmas.IsEmpty
        && proof.Bound.IsNone
        && proof.Reason.IsNone
        && proof.Diagnostic.Related.IsEmpty
    let isPlainResult (it: Verification.Finding) =
        it.Dependencies.IsEmpty
        && it.Diagnostic.Related.IsEmpty
        && it.ExceptionReason.IsNone
        && List.forall Option.isNone [ it.Arguments; it.Shrink; it.Diff ]
    memory.Proofs |> List.filter (snd >> isPlain) |> many proof out
    memory.Passed |> List.filter (fun (_, passed) -> List.forall isPlainResult passed.Results) |> many suite out
    many text out (Set.toList memory.Searched)
    out.Flush()
    bytes.ToArray()

let private unpack (bytes: byte array) : Memory =
    use from = new BinaryReader(new MemoryStream(bytes))
    let proofs = several readProof from
    let passed = several readSuite from
    { Proofs = proofs; Passed = passed; Searched = Set.ofList (several readText from) }

/// What is remembered, when it is of this compiler and every byte of it is as it was written.
let internal load (place: Place) : Flow<Host, Never, Memory> =
    flow {
        let! there = FileSystem.fileExists place.Path
        if not there then
            return nothing
        else
            let! bytes = FileSystem.readAllBytes place.Path
            let mark = SHA256.HashSizeInBytes
            let isWhole =
                bytes.Length > 2 * mark
                && ReadOnlySpan(bytes, 0, mark).SequenceEqual place.Key
                && ReadOnlySpan(bytes, mark, mark).SequenceEqual(SHA256.HashData(ReadOnlySpan(bytes).Slice(2 * mark)))
            return if isWhole then unpack bytes[2 * mark ..] else nothing
    }
    |> Flow.recover (fun _ -> Flow.succeed nothing)

/// Where nothing can be written, the next check begins from nothing.
let internal save (place: Place) (memory: Memory) : Flow<Host, Never, unit> =
    flow {
        // A checker that stays may still work when its project is deleted, which must not bring the folder back.
        let! isThere = FileSystem.directoryExists place.Project
        if isThere then
            let content = pack memory
            do! FileSystem.createDirectory (Path.GetDirectoryName place.Path)
            do! Files.writeAtomic place.Path (Array.concat [ place.Key; SHA256.HashData content; content ])
    }
    |> Flow.recover (fun _ -> Flow.succeed ())
