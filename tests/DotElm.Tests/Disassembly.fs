/// The code of an assembly as text, one instruction on a line, for tests that compare two ways to write one.
module DotElm.Tests.Disassembly

open System
open System.Collections.Generic
open System.Collections.Immutable
open System.Globalization
open System.IO
open System.Reflection.Emit
open System.Reflection.Metadata
open System.Reflection.Metadata.Ecma335
open System.Reflection.PortableExecutable

let private codes =
    typeof<OpCodes>.GetFields()
    |> Array.map (fun field -> field.GetValue null :?> OpCode)
    |> Array.map (fun code -> uint16 code.Value, code)
    |> Map.ofArray

/// The text that `ldstr` has for a string.
let quoted (text: string) = text.Replace("\\", "\\\\").Replace("\n", "\\n").Replace("\r", "\\r")

let number (value: float) = value.ToString("R", CultureInfo.InvariantCulture)

let private generic (items: string seq) = "<" + String.Join(",", items) + ">"

type private Names(reader: MetadataReader) =
    let joined (space: StringHandle) (name: StringHandle) =
        let name = (reader.GetString name).Split('`')[0]
        match reader.GetString space with
        | "" -> name
        | space -> space + "." + name
    let rec defined handle =
        let item = reader.GetTypeDefinition handle
        match item.GetDeclaringType() with
        | outer when outer.IsNil -> joined item.Namespace item.Name
        | outer -> defined outer + "/" + joined item.Namespace item.Name
    let rec referred handle =
        let item = reader.GetTypeReference handle
        if item.ResolutionScope.Kind = HandleKind.TypeReference then
            referred (TypeReferenceHandle.op_Explicit item.ResolutionScope) + "/" + joined item.Namespace item.Name
        else
            joined item.Namespace item.Name
    member _.Defined handle = defined handle
    member this.Type(handle: EntityHandle) =
        match handle.Kind with
        | HandleKind.TypeDefinition -> defined (TypeDefinitionHandle.op_Explicit handle)
        | HandleKind.TypeReference ->
            match referred (TypeReferenceHandle.op_Explicit handle) with
            | "System.Int64" -> "int64"
            | "System.Double" -> "float64"
            | "System.Boolean" -> "bool"
            | "System.String" -> "string"
            | name -> name
        | _ -> reader.GetTypeSpecification(TypeSpecificationHandle.op_Explicit handle).DecodeSignature(this, null)
    interface ISignatureTypeProvider<string, obj> with
        member _.GetArrayType(item, _) = item + "[,]"
        member _.GetByReferenceType item = item + "&"
        member _.GetFunctionPointerType _ = "function"
        member _.GetGenericInstantiation(definition, items) = definition + generic items
        member _.GetGenericMethodParameter(_, index) = $"!!{index}"
        member _.GetGenericTypeParameter(_, index) = $"!{index}"
        member _.GetModifiedType(_, item, _) = item
        member _.GetPinnedType item = item
        member _.GetPointerType item = item + "*"
        member _.GetPrimitiveType code =
            match code with
            | PrimitiveTypeCode.Boolean -> "bool"
            | PrimitiveTypeCode.Double -> "float64"
            | _ -> (string code).ToLowerInvariant()
        member _.GetSZArrayType item = item + "[]"
        member _.GetTypeFromDefinition(_, handle, _) = defined handle
        member _.GetTypeFromReference(_, handle, _) = referred handle
        member this.GetTypeFromSpecification(_, _, handle, _) = this.Type(TypeSpecificationHandle.op_Implicit handle)

/// Each instruction with its offset, and the offsets it can go to.
let private instructions (reader: MetadataReader) (token: EntityHandle -> string) (body: MethodBodyBlock) =
    let mutable code = body.GetILReader()
    let found = ResizeArray<int * string * int list>()
    while code.RemainingBytes > 0 do
        let offset = code.Offset
        let first = uint16 (code.ReadByte())
        let operation = codes[if first = 0xfeus then 0xfe00us ||| uint16 (code.ReadByte()) else first]
        let name = operation.Name
        let jump distance = name.Replace(".s", ""), [ code.Offset + distance ]
        let plain (operand: string) = name + " " + operand, []
        let text, targets =
            match operation.OperandType with
            | OperandType.InlineNone ->
                // The short forms have their operand in the name.
                match name.Split '.' with
                | [| ("ldarg" | "ldloc" | "stloc") as short; index |] -> $"{short} {index}", []
                | [| "ldc"; "i4"; value |] -> $"ldc.i4 {value}", []
                | _ -> name, []
            | OperandType.InlineI8 -> plain (string (code.ReadInt64()))
            | OperandType.InlineI -> plain (string (code.ReadInt32()))
            | OperandType.InlineR -> plain (number (code.ReadDouble()))
            | OperandType.InlineVar -> plain (string (code.ReadUInt16()))
            | OperandType.ShortInlineVar -> $"""{name.Replace(".s", "")} {code.ReadByte()}""", []
            | OperandType.ShortInlineI -> $"""{name.Replace(".s", "")} {code.ReadSByte()}""", []
            | OperandType.InlineString ->
                let handle = MetadataTokens.UserStringHandle(code.ReadInt32() &&& 0xffffff)
                plain (quoted (reader.GetUserString handle))
            | OperandType.InlineBrTarget ->
                let distance = code.ReadInt32()
                jump distance
            | OperandType.ShortInlineBrTarget ->
                let distance = int (code.ReadSByte())
                jump distance
            | OperandType.InlineSwitch ->
                let distances = [ for _ in 1 .. code.ReadInt32() -> code.ReadInt32() ]
                name, distances |> List.map ((+) code.Offset)
            | _ ->
                let text = token (MetadataTokens.EntityHandle(code.ReadInt32()))
                plain (if name = "newobj" then text.Replace("::.ctor", "") else text)
        found.Add(offset, text, targets)
    found

/// What methods, what types, and what all that code can refer to are called.
let private naming (named: string -> string option) (reader: MetadataReader) (names: Names) =
    /// A class may have a short form too, inside the types of others.
    let short (text: string) =
        let parts = text.Split([| '<'; ','; '>'; ':' |])
        (text, Array.distinct parts)
        ||> Array.fold (fun text part ->
            match named part with
            | Some short -> text.Replace(part, short)
            | None -> text)
    let owned owner name =
        let full = $"{names.Type owner}::{reader.GetString(name: StringHandle)}"
        named full |> Option.defaultWith (fun () -> short full)
    /// Methods of one name in a class are `name`, `name'2` and so on.
    let called =
        let counts = Dictionary<string, int>()
        Map.ofList [
            for handle in reader.MethodDefinitions do
                let item = reader.GetMethodDefinition handle
                let full = $"{names.Defined(item.GetDeclaringType())}::{reader.GetString item.Name}"
                let count = 1 + counts.GetValueOrDefault full
                counts[full] <- count
                let full = if count = 1 then full else $"{full}'{count}"
                MetadataTokens.GetRowNumber handle, named full |> Option.defaultWith (fun () -> short full)
        ]
    let rec token (handle: EntityHandle) =
        match handle.Kind with
        | HandleKind.MethodDefinition -> called[MetadataTokens.GetRowNumber handle]
        | HandleKind.FieldDefinition ->
            let item = reader.GetFieldDefinition(FieldDefinitionHandle.op_Explicit handle)
            owned (TypeDefinitionHandle.op_Implicit (item.GetDeclaringType())) item.Name
        | HandleKind.MemberReference ->
            let item = reader.GetMemberReference(MemberReferenceHandle.op_Explicit handle)
            owned item.Parent item.Name
        | HandleKind.MethodSpecification ->
            let item = reader.GetMethodSpecification(MethodSpecificationHandle.op_Explicit handle)
            token item.Method + short (generic (item.DecodeSignature(names, null)))
        | _ -> short (names.Type handle)
    called, short, token

/// The locals of a method, its instructions, and where their source is.
let private code
    (file: PEReader)
    (symbols: MetadataReader)
    (names: Names)
    (short: string -> string)
    token
    (handle: MethodDefinitionHandle)
    =
    let reader = file.GetMetadataReader()
    let item = reader.GetMethodDefinition handle
    let body = file.GetMethodBody item.RelativeVirtualAddress
    let locals =
        if body.LocalSignature.IsNil then
            ImmutableArray.Empty
        else
            reader.GetStandaloneSignature(body.LocalSignature).DecodeLocalSignature(names, null)
    let points =
        symbols.GetMethodDebugInformation(handle.ToDebugInformationHandle()).GetSequencePoints()
        |> Seq.map (fun point ->
            point.Offset, $".line {point.StartLine} {point.StartColumn} {point.EndLine} {point.EndColumn}")
        |> Map.ofSeq
    let found = instructions reader token body
    let position = found |> Seq.mapi (fun index (offset, _, _) -> offset, index) |> Map.ofSeq
    [
        ".locals " + String.Join(";", locals |> Seq.map short)
        for offset, text, targets in found do
            yield! Option.toList (Map.tryFind offset points)
            String.concat " " (text :: [ for target in targets -> $">{position[target]}" ])
    ]

/// What the code of an assembly uses of others, with the types of each. Methods and constructors can share a name.
let outside (image: byte array) =
    use file = new PEReader(ImmutableArray.Create<byte> image)
    let reader = file.GetMetadataReader()
    let names = Names reader
    let own = Set.ofList [ for handle in reader.TypeDefinitions -> names.Defined handle ]
    [
        for handle in reader.MemberReferences do
            let item = reader.GetMemberReference handle
            let kind =
                match item.GetKind() with
                | MemberReferenceKind.Method ->
                    let found = item.DecodeMethodSignature(names, null)
                    let takes = String.Join(",", found.ParameterTypes)
                    $"({takes}) -> {found.ReturnType}"
                | _ -> $" : {item.DecodeFieldSignature(names, null)}"
            let owner = (names.Type item.Parent).Split('<')[0]
            if not (own.Contains owner) then $"{owner}::{reader.GetString item.Name}{kind}"
    ]
    |> List.distinct
    |> List.sort

/// Nothing when both use the same of others.
let outsideDiffers ours theirs =
    let ours, theirs = Set.ofList (outside ours), Set.ofList (outside theirs)
    [
        for item in Set.difference ours theirs -> $"only in F#:  {item}"
        for item in Set.difference theirs ours -> $"only in Elm: {item}"
    ]

/// The parts of an assembly: each class, field and method, with all that is said of it. `named` gives the short form of
/// a class or member, if it has one.
let parts (named: string -> string option) (image: byte array) : (string * string list) list =
    use file = new PEReader(ImmutableArray.Create<byte>(image: byte array))
    let reader = file.GetMetadataReader()
    let entry =
        file.ReadDebugDirectory() |> Seq.find (fun item -> item.Type = DebugDirectoryEntryType.EmbeddedPortablePdb)
    use symbols = file.ReadEmbeddedPortablePdbDebugDirectoryData entry
    let symbols = symbols.GetMetadataReader()
    let names = Names reader
    let called, short, token = naming named reader names
    let classOf handle = short (names.Defined handle)
    let needs (items: GenericParameterHandleCollection) = [
        for handle in items do
            let item = reader.GetGenericParameter handle
            for constraint' in item.GetConstraints() do
                let kind = names.Type (reader.GetGenericParameterConstraint constraint').Type
                $".needs {item.Index} {short kind}"
    ]
    let methodPart (handle: MethodDefinitionHandle) =
        let item = reader.GetMethodDefinition handle
        let signature = item.DecodeSignature(names, null)
        let given = [ for parameter in item.GetParameters() -> reader.GetString (reader.GetParameter parameter).Name ]
        let head = $".method {int item.Attributes} {int item.ImplAttributes} {item.GetGenericParameters().Count}"
        called[MetadataTokens.GetRowNumber handle],
        [
            $"{head} {reader.GetString item.Name}"
            if not given.IsEmpty then ".names " + String.Join(" ", given)
            yield! needs (item.GetGenericParameters()) |> List.sort
            ".returns " + short signature.ReturnType
            ".takes " + String.Join(";", signature.ParameterTypes |> Seq.map short)
            yield! code file symbols names short token handle
        ]
    [
        for handle in reader.TypeDefinitions do
            let item = reader.GetTypeDefinition handle
            let self = classOf handle
            self,
            List.sort [
                $".class {int item.Attributes} {item.GetGenericParameters().Count}"
                if not item.BaseType.IsNil && names.Type item.BaseType <> "System.Object" then
                    ".extends " + short (names.Type item.BaseType)
                for handle in item.GetInterfaceImplementations() do
                    ".implements " + short (names.Type (reader.GetInterfaceImplementation handle).Interface)
                yield! needs (item.GetGenericParameters())
                for handle in item.GetMethodImplementations() do
                    let item = reader.GetMethodImplementation handle
                    $".overrides {token item.MethodDeclaration}"
                for handle in item.GetProperties() do
                    ".property " + reader.GetString (reader.GetPropertyDefinition handle).Name
            ]
            for handle in item.GetFields() do
                let field = reader.GetFieldDefinition handle
                let kind = short (field.DecodeSignature(names, null))
                token (FieldDefinitionHandle.op_Implicit handle),
                [ $".field {int field.Attributes} {kind} {reader.GetString field.Name}" ]
            for handle in item.GetMethods() do
                methodPart handle
    ]

/// The sources that a debugger is sent to, with what identifies their text, and how many methods are in each.
let sources (image: byte array) =
    use file = new PEReader(ImmutableArray.Create<byte> image)
    let entry =
        file.ReadDebugDirectory() |> Seq.find (fun entry -> entry.Type = DebugDirectoryEntryType.EmbeddedPortablePdb)
    use symbols = file.ReadEmbeddedPortablePdbDebugDirectoryData entry
    let reader = symbols.GetMetadataReader()
    [
        for handle in reader.MethodDebugInformation do
            let item = reader.GetMethodDebugInformation handle
            if not item.Document.IsNil then
                let document = reader.GetDocument item.Document
                $"{reader.GetString document.Name} {Convert.ToHexString(reader.GetBlobBytes document.Hash)}"
    ]
    |> List.countBy id
    |> List.sort
    |> List.map (fun (name, count) -> $"{name} {count}")
