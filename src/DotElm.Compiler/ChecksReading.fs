/// Functions that read the values of a generated case from its numbers.
///
/// A plan of sampled inputs lists every shape that a case can have, of which there may be hundreds. Code for each of
/// them takes far longer to compile than the cases take to run. So there is one function for each type, which all rules
/// share: it reads which form comes next, then the parts of that form.
module internal DotElm.Compiler.ChecksReading

open System
open System.Collections.Generic
open DotElm.Compiler.Checking
open DotElm.Compiler.Core
open DotElm.Compiler.ChecksInput

let private expr kind form : Expr = { Type = kind; Site = 0; Form = form }

/// What tells one form of a type from its others.
let private formName shape =
    match shape.Form with
    | Case(constructor, _, _) -> "case " + constructor.Name
    | Call(name, _) -> "call " + String.concat "." name.Module.Name + "." + name.Name
    | Nil -> "nil"
    | Cons _ -> "cons"
    | _ -> ""

/// The variants of the arguments, when the plan lists them. The rules on what a function input returns look into the
/// slots of the plan, so a plan with a function is read as it is.
let private variants (plan: Plan) =
    if plan.Sizes.Length = 0 || not (List.isEmpty (functionResults plan)) then
        None
    else
        plan.Arguments
        |> List.map (fun argument ->
            match argument.Form with
            | Pick(_, items) -> List.toArray items
            | _ -> invalidOp "Every argument of a sampled plan is a choice between its variants.")
        |> Some

/// The readers that some plans need, in one module.
type Readers(home: ModuleId, plans: Plan seq) =
    /// The forms of each type, with one shape as an example of each.
    let forms = Dictionary<Type, List<string * Shape>>()
    let order = List<Type>()
    let seen = HashSet<Shape>(HashIdentity.Reference)
    let rec learn shape =
        if seen.Add shape then
            let known =
                match forms.TryGetValue shape.Type with
                | true, known -> known
                | _ ->
                    let known = List<string * Shape>()
                    forms[shape.Type] <- known
                    order.Add shape.Type
                    known
            let name = formName shape
            if not (known.Exists(fun (other, _) -> other = name)) then known.Add(name, shape)
            parts shape |> List.iter learn
    do
        for plan in plans do
            variants plan |> Option.iter (List.iter (Array.iter learn))

    let resultOf kind = Type.Tuple [ kind; listType ]
    let nameOf kind = { Module = home; Name = $"read{order.IndexOf kind}" }
    let mutable nextLocal = 5000000
    let fresh () =
        nextLocal <- nextLocal + 1
        nextLocal
    /// Reads one value of each type in turn, then uses them and what is left of the numbers.
    let rec readAll kinds input (useThem: Expr list -> Expr -> Expr) =
        match kinds with
        | [] -> useThem [] input
        | kind :: rest ->
            let read = expr (Type.Function(listType, resultOf kind)) (Core.Form.Global(nameOf kind, []))
            let result = expr (resultOf kind) (Core.Form.Apply(read, [ input ]))
            let binding = { Local = fresh (); Name = "read"; Quantified = []; Body = result }
            let part index kind =
                expr kind (Core.Form.Part(expr result.Type (Core.Form.Local(binding.Local, [])), Step.Item index))
            let body = readAll rest (part 1 listType) (fun values left -> useThem (part 0 kind :: values) left)
            expr body.Type (Core.Form.Let({ Recursive = false; Bindings = [ binding ] }, body))
    let pair (value: Expr) (rest: Expr) = expr (resultOf value.Type) (Core.Form.Tuple [ value; rest ])
    let after (input: Expr) = expr listType (Core.Form.Part(input, Step.Tail))
    /// Reads the parts of a form, and makes its value of them.
    let readForm input (shape: Shape) =
        match shape.Form with
        | Whole _ -> pair (decode input { shape with Form = Whole 0 }) (after input)
        | Bit _ -> pair (decode input { shape with Form = Bit 0 }) (after input)
        | Text _ -> pair (decode input { shape with Form = Text 0 }) (after input)
        | _ ->
            readAll (parts shape |> List.map _.Type) input (fun values rest -> pair (assemble fresh shape values) rest)
    let reader kind =
        let parameter = { Local = 0; Name = "inputs"; Type = listType }
        let input = expr listType (Core.Form.Local(parameter.Local, []))
        let body =
            match List.ofSeq forms[kind] with
            | [ _, only ] -> readForm input only
            | several ->
                let rec choose index =
                    function
                    | [] -> invalidOp "A type that is read has a form."
                    | [ _, last ] -> readForm (after input) last
                    | (_, first) :: rest ->
                        let isIt = isWord input index
                        expr (resultOf kind) (Core.Form.If(isIt, readForm (after input) first, choose (index + 1) rest))
                choose 0 several
        {
            Name = nameOf kind
            Quantified = []
            Body = expr (Type.Function(listType, resultOf kind)) (Core.Form.Lambda([ parameter ], body))
        }

    member val Definitions: Definition list = [ for kind in order -> reader kind ]

    /// Reads the arguments that a plan describes, and uses them.
    member _.Arguments (plan: Plan) (input: Expr) (useThem: Expr list -> Expr) =
        match variants plan with
        | None -> useThem (List.map (decode input) plan.Arguments)
        | Some _ -> readAll (plan.Arguments |> List.map _.Type) input (fun values _ -> useThem values)

    /// The numbers to read, for the values that a plan gives to its slots.
    member _.Numbers (plan: Plan) (values: int64 array) =
        match variants plan with
        | None -> values
        | Some arguments ->
            let numbers = List<int64>()
            let rec write shape =
                match shape.Form with
                | Whole slot
                | Bit slot
                | Text slot -> numbers.Add values[slot]
                | _ ->
                    let known = forms[shape.Type]
                    if known.Count > 1 then
                        let name = formName shape
                        numbers.Add(int64 (known.FindIndex(fun (other, _) -> other = name)))
                    parts shape |> List.iter write
            for items in arguments do
                write items[int values[0]]
            numbers.ToArray()
