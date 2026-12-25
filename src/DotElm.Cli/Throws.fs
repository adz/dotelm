/// Whether a .NET method can throw, read from its compiled code and that of everything it calls. .NET's metadata does
/// not say. The answer is on the safe side: what a `try` catches still counts as thrown, and so does a call whose
/// target depends on the object. A null is left out, as .NET's compiler looks for those, and `Bind` follows what it
/// says of them. Running out of memory or stack is left out, and so is the start-up of a class.
module DotElm.Cli.Throws

open System
open System.Collections.Generic
open System.Reflection
open System.Reflection.Emit

type private Instruction = {
    Code: OpCode
    /// The number behind the code: for a call or a field, what the module knows it by.
    Token: int
}

let private opCodes =
    lazy
        (dict [
            for field in typeof<OpCodes>.GetFields(BindingFlags.Public ||| BindingFlags.Static) do
                let code = field.GetValue null :?> OpCode
                code.Value, code
        ])

let private decode (bytes: byte array) = [
    let mutable at = 0
    while at < bytes.Length do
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
        { Code = code; Token = if size >= 4 then BitConverter.ToInt32(bytes, at) else 0 }
        at <- at + size
]

/// What an instruction can do: go on, call something else, or fail in the way that is described.
[<RequireQualifiedAccess>]
type private Step =
    | Fine
    | Calls of MethodBase
    | Fails of string

let private nameOf (method: MethodBase) =
    match method.DeclaringType with
    | null -> method.Name
    | owner -> $"{owner.Name}.{method.Name}"

let private inside (method: MethodBase) =
    let types = if method.IsGenericMethod then method.GetGenericArguments() else [||]
    let owners =
        match method.DeclaringType with
        | null -> [||]
        | owner -> owner.GetGenericArguments()
    owners, types

/// The method that runs for a value of exactly this type.
let private onValue (kind: Type) (method: MethodBase) =
    match method with
    | :? MethodInfo as wanted when kind.IsValueType ->
        let all = BindingFlags.Instance ||| BindingFlags.Public ||| BindingFlags.NonPublic
        if wanted.DeclaringType.IsInterface && not wanted.IsGenericMethod && not wanted.IsStatic then
            let map = kind.GetInterfaceMap wanted.DeclaringType
            map.InterfaceMethods
            |> Array.tryFindIndex ((=) wanted)
            |> Option.map (fun index -> map.TargetMethods[index] :> MethodBase)
        else
            kind.GetMethods all
            |> Array.tryFind (fun found -> found.GetBaseDefinition() = wanted.GetBaseDefinition())
            |> Option.map (fun found -> found :> MethodBase)
    | _ -> None

let private call (constrained: Type option) isVirtual (method: MethodBase) =
    let owner = method.DeclaringType
    let depends = Step.Fails $"calls {nameOf method}, and which code that is depends on the object"
    match constrained with
    | _ when typeof<Delegate>.IsAssignableFrom owner ->
        if method.IsConstructor then Step.Fine else Step.Fails "calls a function that it is given"
    | Some kind when method.IsStatic || isVirtual ->
        onValue kind method |> Option.map Step.Calls |> Option.defaultValue depends
    | _ when isVirtual && method.IsVirtual && not method.IsFinal && not owner.IsSealed -> depends
    | _ -> Step.Calls method

/// Each instruction with the one before it, which says more about some.
let private stepOf (method: MethodBase) (previous: Instruction option) (instruction: Instruction) =
    let before = previous |> Option.map _.Code
    let target () =
        let owners, types = inside method
        method.Module.ResolveMethod(instruction.Token, owners, types)
    let code = instruction.Code
    let name = code.Name
    if code = OpCodes.Throw || code = OpCodes.Rethrow then
        match previous with
        | Some made when made.Code = OpCodes.Newobj ->
            let owners, types = inside method
            let made = method.Module.ResolveMethod(made.Token, owners, types)
            Step.Fails $"throws {made.DeclaringType.FullName}"
        | _ -> Step.Fails "has a throw"
    elif code = OpCodes.Newobj then
        call None false (target ())
    elif code = OpCodes.Call || code = OpCodes.Callvirt then
        let constrained =
            match previous with
            | Some hint when hint.Code = OpCodes.Constrained ->
                let owners, types = inside method
                Some(method.Module.ResolveType(hint.Token, owners, types))
            | _ -> None
        call constrained (code = OpCodes.Callvirt) (target ())
    elif code = OpCodes.Div || code = OpCodes.Rem || code = OpCodes.Div_Un || code = OpCodes.Rem_Un then
        let isKnown =
            before
            |> Option.exists (fun it ->
                it.Name.StartsWith "ldc" && it <> OpCodes.Ldc_I4_0 && it <> OpCodes.Ldc_I4_M1 && it <> OpCodes.Ldc_I8)
        if isKnown then Step.Fine else Step.Fails "divides by what may be zero"
    elif name.Contains ".ovf" then
        Step.Fails "calculates with a check for numbers that are too large"
    elif name.StartsWith "ldelem" || name.StartsWith "stelem" || code = OpCodes.Ldlen || code = OpCodes.Newarr then
        Step.Fails "uses an array"
    elif code = OpCodes.Castclass || code = OpCodes.Unbox || code = OpCodes.Unbox_Any || code = OpCodes.Ckfinite then
        Step.Fails "expects a certain type of value"
    elif code = OpCodes.Calli then
        Step.Fails "calls a function by its address"
    else
        Step.Fine

/// .NET's own mathematics is partly in the processor, and that part never throws. Neither does looking at the bits of a
/// number, which .NET writes for any type.
let private isKnownFine (method: MethodBase) =
    match method.DeclaringType with
    | null -> false
    | owner when owner = typeof<Math> || owner = typeof<MathF> -> isNull (method.GetMethodBody())
    | owner -> owner = typeof<BitConverter> && method.Name.Contains "Bits"

let private stepsOf (method: MethodBase) =
    if isKnownFine method then
        []
    else
        match method.GetMethodBody() with
        | null -> [ Step.Fails "has no .NET code to look at" ]
        | body ->
            let instructions = decode (body.GetILAsByteArray())
            let previous = None :: List.map Some instructions |> List.truncate instructions.Length
            List.map2 (stepOf method) previous instructions

/// How many methods are looked at before the answer is that it cannot be told.
let private Most = 5000

/// The shortest way to something that can throw, in words, or none when there is no such thing.
let find (method: MethodBase) : string option =
    let seen = HashSet<MethodBase> [ method ]
    let waiting = Queue [ method, [] ]
    let mutable found = None
    while found.IsNone && waiting.Count > 0 do
        let current, callers = waiting.Dequeue()
        let path = current :: callers
        for step in (if found.IsNone then stepsOf current else []) do
            match step with
            | Step.Fails why when found.IsNone ->
                let names = path |> List.rev |> List.map nameOf |> String.concat ", which calls "
                found <- Some $"{names} {why}"
            | Step.Calls next when seen.Add next -> waiting.Enqueue(next, path)
            | _ -> ()
        if seen.Count > Most then found <- Some $"{nameOf method} calls more than can be looked at"
    found
