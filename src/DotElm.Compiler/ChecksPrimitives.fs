/// The reviewed primitive vocabulary, shared by proof evaluation, dependency checks and the rule audit.
module internal DotElm.Compiler.ChecksPrimitives

[<RequireQualifiedAccess>]
type Operation =
    | Add
    | Subtract
    | Multiply
    /// Elm's `//` as the runtime runs it: by 0 gives 0; by -1 negates, faulting on the smallest Int; else truncates.
    | Divide
    /// `remainderBy`, with the sign of the number, and `modBy`, with the sign of the divisor. Both fault on 0.
    | Remainder
    | Modulo
    | Not
    | And
    | Or
    | Xor
    | Equal
    | NotEqual
    /// Signed less-than, with arguments reversed and/or the result negated.
    | Compare of reverse: bool * inclusive: bool
    | Cons
    /// Never fails, and gives some value of its result's type: the same one for the same arguments. A proof that uses
    /// it holds for every such value, and so for the right one.
    | AnyResult
    | SamplingOnly

type Entry = { View: string; Operation: Operation; Spelling: string option }

let entries =
    [
        "Elm.Kernel.Basics.add", Operation.Add, None
        "Elm.Kernel.Basics.sub", Operation.Subtract, None
        "Elm.Kernel.Basics.mul", Operation.Multiply, None
        "Elm.Kernel.Basics.idiv", Operation.Divide, None
        "Elm.Kernel.Basics.modBy", Operation.Modulo, None
        "Elm.Kernel.Basics.remainderBy", Operation.Remainder, None
        "Elm.Kernel.Basics.pow", Operation.SamplingOnly, None
        "Elm.Kernel.Basics.not", Operation.Not, None
        "Elm.Kernel.Basics.and", Operation.And, None
        "Elm.Kernel.Basics.or", Operation.Or, None
        "Elm.Kernel.Basics.xor", Operation.Xor, None
        "Elm.Kernel.Utils.equal", Operation.Equal, None
        "Elm.Kernel.Utils.notEqual", Operation.NotEqual, None
        "Elm.Kernel.Utils.lt", Operation.Compare(false, false), Some "<"
        "Elm.Kernel.Utils.gt", Operation.Compare(true, false), Some ">"
        "Elm.Kernel.Utils.le", Operation.Compare(true, true), Some "<="
        "Elm.Kernel.Utils.ge", Operation.Compare(false, true), Some ">="
        "Elm.Kernel.List.cons", Operation.Cons, None
        "Elm.Kernel.String.toInt", Operation.AnyResult, None
        "Elm.Kernel.String.length", Operation.AnyResult, None
        "Elm.Kernel.String.contains", Operation.AnyResult, None
        "Elm.Kernel.String.startsWith", Operation.AnyResult, None
        "Elm.Kernel.String.endsWith", Operation.AnyResult, None
    ]
    |> List.map (fun (view, operation, spelling) -> { View = view; Operation = operation; Spelling = spelling })

/// How proofs treat an operation, as docs/checks.md states it.
let describe operation =
    match operation with
    | Operation.Add
    | Operation.Subtract -> "exact on 64-bit Int; a result outside the Int range is a fault"
    | Operation.Multiply -> "exact on 64-bit Int, through a 128-bit product; a result outside the Int range is a fault"
    | Operation.Divide ->
        "exact: by 0 gives 0, by -1 negates (a fault on the smallest Int), otherwise truncates toward 0"
    | Operation.Remainder -> "exact: the sign of the number; a fault by 0"
    | Operation.Modulo -> "exact: the sign of the divisor; a fault by 0"
    | Operation.Not
    | Operation.And
    | Operation.Or
    | Operation.Xor -> "exact"
    | Operation.Equal
    | Operation.NotEqual -> "exact on the values a proof models"
    | Operation.Compare _ -> "exact on Int, signed"
    | Operation.Cons -> "exact"
    | Operation.AnyResult -> "any value of the result's type, the same one for the same arguments; never a fault"
    | Operation.SamplingOnly -> "not modelled: a property that uses it is tested by running it, never proved"

let byView = entries |> List.map (fun entry -> entry.View, entry.Operation) |> Map.ofList
let views = byView |> Map.keys |> Set.ofSeq

let comparisonMutations =
    entries
    |> List.choose (fun entry ->
        match entry.Operation, entry.Spelling with
        | Operation.Compare(reverse, inclusive), Some spelling ->
            entries
            |> List.tryPick (fun other ->
                if other.Operation = Operation.Compare(not reverse, not inclusive) then
                    other.Spelling |> Option.map (fun replacement -> entry.View, other.View, spelling, replacement)
                else
                    None)
        | Operation.Add, _
        | Operation.Subtract, _
        | Operation.Multiply, _
        | Operation.Divide, _
        | Operation.Remainder, _
        | Operation.Modulo, _
        | Operation.Not, _
        | Operation.And, _
        | Operation.Or, _
        | Operation.Xor, _
        | Operation.Equal, _
        | Operation.NotEqual, _
        | Operation.Cons, _
        | Operation.AnyResult, _
        | Operation.SamplingOnly, _
        | Operation.Compare _, None -> None)
