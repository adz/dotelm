/// Reading instructions and resolving their metadata in the caller's generic context.
module internal DotElm.Cli.Instructions

#nowarn "9" // MetadataReader borrows the CLR's metadata pointer.

open System
open System.Reflection
open System.Reflection.Emit
open System.Reflection.Metadata
open System.Reflection.Metadata.Ecma335
open System.Runtime.CompilerServices
open Microsoft.FSharp.NativeInterop

[<Struct>]
type Instruction = { Offset: int; Code: OpCode; Token: int; Destinations: int list }

let private opCodes =
    lazy
        (dict [
            for field in typeof<OpCodes>.GetFields(BindingFlags.Public ||| BindingFlags.Static) do
                let code = field.GetValue null :?> OpCode
                code.Value, code
        ])

let decode (bytes: byte array) = [
    let mutable at = 0
    while at < bytes.Length do
        let offset = at
        let isLong = bytes[at] = 0xFEuy
        let value = if isLong then int16 (0xFE00 ||| int bytes[at + 1]) else int16 bytes[at]
        at <- at + (if isLong then 2 else 1)
        let code = opCodes.Value[value]
        let size =
            match code.OperandType with
            | OperandType.InlineNone -> 0
            | OperandType.ShortInlineBrTarget
            | OperandType.ShortInlineI
            | OperandType.ShortInlineVar -> 1
            | OperandType.InlineVar -> 2
            | OperandType.InlineI8
            | OperandType.InlineR -> 8
            | OperandType.InlineSwitch -> 4 + 4 * BitConverter.ToInt32(bytes, at)
            | _ -> 4
        let token =
            match size with
            | 0 -> 0
            | 1 -> int bytes[at]
            | 2 -> int (BitConverter.ToUInt16(bytes, at))
            | _ -> BitConverter.ToInt32(bytes, at)
        let next = at + size
        let destinations =
            match code.OperandType with
            | OperandType.ShortInlineBrTarget -> [ next + int (sbyte bytes[at]) ]
            | OperandType.InlineBrTarget -> [ next + token ]
            | OperandType.InlineSwitch -> [
                for index in 1..token -> next + BitConverter.ToInt32(bytes, at + 4 * index)
              ]
            | _ -> []
        { Offset = offset; Code = code; Token = token; Destinations = destinations }
        at <- next
]

let nameOf (method: MethodBase) =
    match method.DeclaringType with
    | null -> $"<Module>.{method.Name}"
    | owner -> $"{owner.Name}.{method.Name}"

let private context (method: MethodBase) =
    let types = if method.IsGenericMethod then method.GetGenericArguments() else [||]
    let owners = if isNull method.DeclaringType then [||] else method.DeclaringType.GetGenericArguments()
    owners, types

let methodAt (caller: MethodBase) token =
    let owners, types = context caller
    caller.Module.ResolveMethod(token, owners, types)

let typeAt (caller: MethodBase) token =
    let owners, types = context caller
    caller.Module.ResolveType(token, owners, types)

let fieldAt (caller: MethodBase) token =
    let owners, types = context caller
    caller.Module.ResolveField(token, owners, types)

// Reflection hides the module type, including its constructor. Read its MethodDef row without executing it.
let private moduleInitializers = ConditionalWeakTable<Module, StrongBox<Result<MethodBase option, string>>>()

let moduleInitializer (part: Module) =
    let read (part: Module) =
        let assembly = part.Assembly
        let mutable bytes = NativePtr.nullPtr<byte>
        let mutable length = 0
        if part <> assembly.ManifestModule || not (assembly.TryGetRawMetadata(&bytes, &length)) then
            Error "could not check for a module initializer"
        else
            let metadata = MetadataReader(bytes, length)
            let globalType = metadata.GetTypeDefinition(MetadataTokens.TypeDefinitionHandle(1))
            globalType.GetMethods()
            |> Seq.tryPick (fun handle ->
                let entry = metadata.GetMethodDefinition handle
                if metadata.StringComparer.Equals(entry.Name, ConstructorInfo.TypeConstructorName) then
                    let entity: EntityHandle = MethodDefinitionHandle.op_Implicit handle
                    Some(part.ResolveMethod(MetadataTokens.GetToken entity))
                else
                    None)
            |> Ok
    moduleInitializers.GetValue(part, fun part -> StrongBox(read part)).Value
