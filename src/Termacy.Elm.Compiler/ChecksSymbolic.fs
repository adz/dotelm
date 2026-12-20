/// A deliberately incomplete model of core. Unsupported forms never acquire a truth value.
module internal Termacy.Elm.Compiler.ChecksSymbolic

open System
open System.Collections.Generic
open Termacy.Elm.Compiler.Checking
open Termacy.Elm.Compiler.Core
open Termacy.Elm.Compiler.ChecksBits

exception Unknown of GlobalName * Site * string

type Value =
    | Number of int array
    | Boolean of int
    | Unit
    | Product of Value list
    | Record of Map<string, Value>
    | Case of Constructor * Value list
    | List of Value list
    | Choice of int * Value * Value
    | Opaque of int
    | Literal of string
    | Function of int * (Value list -> Value * int)

type Outcome = Valid | Counterexample of int64 array | Incomplete of GlobalName * Site * string

let solve maximum (trusted: Set<string>) (reviewed: Set<string>) (opaque: Set<GlobalName>) (definitions: Map<GlobalName, Definition>) (root: Definition) (plan: ChecksInput.Plan) expired =
    let d = Diagram(maximum, expired)
    let mutable current = root.Name, root.Body.Site
    let mutable opaqueNext = 0
    let mutable depth = 0
    let mutable steps = 0
    let globalMemo = Dictionary<GlobalName * Type list, Value * int>()
    let rec resultType = function Type.Function(_, rest) -> resultType rest | kind -> kind
    let isOpaque = function Type.Named(name, _) -> opaque.Contains name | _ -> false
    let opaqueValue () = opaqueNext <- opaqueNext + 1; Opaque opaqueNext, 1
    let unknown reason = let name, site = current in raise (Unknown(name, site, reason))
    let rec choose condition yes no =
        if condition = 1 then yes elif condition = 0 then no
        else
            match yes, no with
            | Number a, Number b -> Number(Array.map2 (fun a b -> d.If(condition, a, b)) a b)
            | Boolean a, Boolean b -> Boolean(d.If(condition, a, b))
            | Unit, Unit -> Unit
            | _ -> Choice(condition, yes, no)
    let rec lift work = function
        | Choice(condition, yes, no) -> choose condition (lift work yes) (lift work no)
        | value -> work value
    let boolean value = match value with Boolean value -> value | _ -> unknown "a non-Bool condition is not modelled"
    let number value = match value with Number value -> value | _ -> unknown "non-Int arithmetic is not modelled"
    let rec equal a b =
        steps <- steps + 1
        if steps > 20000 then unknown "structural equality exceeds the 20000-step bound"
        match a, b with
        | Choice(c, y, n), b -> d.If(c, equal y b, equal n b)
        | a, Choice(c, y, n) -> d.If(c, equal a y, equal a n)
        | Number a, Number b -> ChecksBits.equal d a b
        | Boolean a, Boolean b -> d.Not(d.Xor(a, b))
        | Unit, Unit -> 1
        | Product a, Product b | List a, List b ->
            if a.Length <> b.Length then 0 else List.fold2 (fun found a b -> d.And(found, equal a b)) 1 a b
        | Record a, Record b ->
            if Map.keys a |> Seq.toList <> (Map.keys b |> Seq.toList) then 0
            else Map.fold (fun found name a -> d.And(found, equal a b[name])) 1 a
        | Case(a, these), Case(b, those) ->
            if a.Type <> b.Type || a.Index <> b.Index then 0
            else List.fold2 (fun found a b -> d.And(found, equal a b)) 1 these those
        | Opaque a, Opaque b -> if a = b then 1 else unknown "equality of different opaque evaluations is unknown; compare observable data instead"
        | Literal a, Literal b when a = b -> 1
        | Literal a, Literal b ->
            if a.StartsWith("float:", StringComparison.Ordinal) || b.StartsWith("float:", StringComparison.Ordinal) then unknown "equality of different Float literals is not modelled"
            else 0
        | Function _, _ | _, Function _ -> unknown "equality on functions is not modelled"
        | _ ->
            let tag = function Case(c, _) -> c.Name | Unit -> "unit" | Number _ -> "Int" | Boolean _ -> "Bool" | _ -> "data"
            unknown $"equality on {tag a} and {tag b} is not modelled"
    let rec primitive view values =
        match values |> List.tryFindIndex (function Choice _ -> true | _ -> false) with
        | Some index ->
            match values[index] with
            | Choice(condition, yes, no) ->
                let a, safeA = primitive view (List.updateAt index yes values)
                let b, safeB = primitive view (List.updateAt index no values)
                choose condition a b, d.If(condition, safeA, safeB)
            | _ -> failwith "choice"
        | None ->
            let arithmetic subtract a b = let value, safe = ChecksBits.add d subtract (number a) (number b) in Number value, safe
            match view, values with
            | "Elm.Kernel.Basics.add", [ a; b ] -> arithmetic false a b
            | "Elm.Kernel.Basics.sub", [ a; b ] -> arithmetic true a b
            | "Elm.Kernel.Basics.mul", [ a; b ] ->
                let value, safe = ChecksBits.multiply d (number a) (number b)
                Number value, safe
            | "Elm.Kernel.Basics.not", [ a ] -> Boolean(d.Not(boolean a)), 1
            | "Elm.Kernel.Basics.and", [ a; b ] -> Boolean(d.And(boolean a, boolean b)), 1
            | "Elm.Kernel.Basics.or", [ a; b ] -> Boolean(d.Or(boolean a, boolean b)), 1
            | "Elm.Kernel.Basics.xor", [ a; b ] -> Boolean(d.Xor(boolean a, boolean b)), 1
            | "Elm.Kernel.Utils.equal", [ a; b ] -> Boolean(equal a b), 1
            | "Elm.Kernel.Utils.notEqual", [ a; b ] -> Boolean(d.Not(equal a b)), 1
            | "Elm.Kernel.Utils.lt", [ a; b ] -> Boolean(less d (number a) (number b)), 1
            | "Elm.Kernel.Utils.gt", [ a; b ] -> Boolean(less d (number b) (number a)), 1
            | "Elm.Kernel.Utils.le", [ a; b ] -> Boolean(d.Not(less d (number b) (number a))), 1
            | "Elm.Kernel.Utils.ge", [ a; b ] -> Boolean(d.Not(less d (number a) (number b))), 1
            | "Elm.Kernel.List.cons", [ head; List rest ] -> List(head :: rest), 1
            | _ -> unknown $"symbolic operation {view} is not modelled"
    let rec apply head (values: Value list) =
        match head with
        | Choice(condition, yes, no) ->
            let a, safeA = apply yes values
            let b, safeB = apply no values
            choose condition a b, d.If(condition, safeA, safeB)
        | _ when values.IsEmpty -> head, 1
        | Function(arity, work) when values.Length < arity -> Function(arity - values.Length, fun rest -> work (values @ rest)), 1
        | Function(arity, work) ->
            let value, safe = work (List.take arity values)
            let answer, rest = apply value (List.skip arity values)
            answer, d.And(safe, rest)
        | _ -> unknown "application is not modelled"
    let rec narrow path = function
        | Choice(c, yes, no) when d.And(path, c) = 0 -> narrow path no
        | Choice(c, yes, no) when d.And(path, d.Not c) = 0 -> narrow path yes
        | Choice(c, yes, no) -> choose c (narrow (d.And(path, c)) yes) (narrow (d.And(path, d.Not c)) no)
        | value -> value
    let mutable currentPath = 1
    let under path work =
        let previous = currentPath
        currentPath <- path
        try work () finally currentPath <- previous
    let part value step =
        lift (fun value ->
            match value, step with
            | Product values, Step.Item index -> values[index]
            | Record fields, Step.Label name -> fields[name]
            | Case(ctor, values), Step.Argument(wanted, index) when ctor.Type = wanted.Type && ctor.Index = wanted.Index && index < values.Length -> values[index]
            | List(head :: _), Step.Head -> head
            | List(_ :: rest), Step.Tail -> List rest
            | _ -> unknown "projection is not modelled") (narrow currentPath value)
    let rec place subject = function
        | Place.Subject -> subject
        | Place.Part(p, step, _) -> part (place subject p) step
    let constant = function
        | Constant.Number(Integer number) when number >= bigint Int64.MinValue && number <= bigint Int64.MaxValue -> Number(ChecksBits.constant (int64 number))
        | Constant.Number(FloatingPoint(significand, exponent)) -> Literal($"float:{significand}e{exponent}")
        | Constant.Bool value -> Boolean(if value then 1 else 0)
        | Constant.Char rune -> Literal($"char:{rune.Value}")
        | Constant.String text -> Literal("string:" + text)
        | Constant.Unit -> Unit
        | _ -> unknown "literal is not modelled"
    let rec run (name: GlobalName) (locals: Map<Local, Value>) (expr: Expr) : Value * int =
        current <- name, expr.Site
        steps <- steps + 1
        if depth >= 128 || steps > 20000 then unknown "symbolic evaluation has no established bound (128 levels / 20000 steps)"
        if expired () then unknown "quick request time budget exhausted"
        depth <- depth + 1
        try evaluate name locals expr
        finally depth <- depth - 1
    and evaluate (name: GlobalName) (locals: Map<Local, Value>) (expr: Expr) : Value * int =
        let inner = run name locals
        let all expressions =
            let values = List.map inner expressions
            List.map fst values, values |> List.fold (fun safe (_, next) -> d.And(safe, next)) 1
        let bind (parameters: Parameter list) values = List.fold2 (fun locals (p: Parameter) value -> Map.add p.Local value locals) locals parameters values
        match expr.Form with
        | Form.Constant value -> constant value, 1
        | Form.Local(local, _) -> locals[local], 1
        | Form.Global(other, types) ->
            let key = (other, types)
            match globalMemo.TryGetValue key with
            | true, found -> found
            | _ ->
                let found = run other Map.empty definitions[other].Body
                globalMemo[key] <- found
                found
        | Form.External(view, _) ->
            let rec count = function Type.Function(_, rest) -> 1 + count rest | _ -> 0
            let arity = count expr.Type
            if trusted.Contains view then Function(arity, primitive view), 1
            elif reviewed.Contains view && isOpaque (resultType expr.Type) then
                if arity = 0 then opaqueValue () else Function(arity, fun _ -> opaqueValue ()), 1
            else Function(arity, primitive view), 1
        | Form.Constructor(constructor, _) ->
            if constructor.Arity = 0 then Case(constructor, []), 1
            else Function(constructor.Arity, fun items -> Case(constructor, items), 1), 1
        | Form.Lambda(parameters, body) -> Function(parameters.Length, fun values -> run name (bind parameters values) body), 1
        | Form.Apply(head, arguments) ->
            let head, safe = inner head
            let arguments, safeArgs = all arguments
            let value, safeBody = apply head arguments
            value, d.And(safe, d.And(safeArgs, safeBody))
        | Form.If(condition, yes, no) ->
            let condition, safe = inner condition
            match boolean condition with
            | 1 -> let value, rest = inner yes in value, d.And(safe, rest)
            | 0 -> let value, rest = inner no in value, d.And(safe, rest)
            | condition ->
                let a, safeA = inner yes
                let b, safeB = inner no
                choose condition a b, d.And(safe, d.If(condition, safeA, safeB))
        | Form.Negate target ->
            let value, safe = inner target
            let answer, more = primitive "Elm.Kernel.Basics.sub" [ Number(ChecksBits.constant 0L); value ]
            answer, d.And(safe, more)
        | Form.Tuple items -> let values, safe = all items in Product values, safe
        | Form.List items -> let values, safe = all items in List values, safe
        | Form.Record fields -> let values, safe = all (List.map snd fields) in Record(Map.ofList(List.zip (List.map fst fields) values)), safe
        | Form.Update(target, fields) ->
            let target, safe = inner target
            let values, more = all (List.map snd fields)
            lift (function Record known -> Record(List.fold2 (fun known (name, _) value -> Map.add name value known) known fields values) | _ -> unknown "record replacement is not modelled") target, d.And(safe, more)
        | Form.Part(target, step) -> let value, safe = inner target in part value step, safe
        | Form.Let(group, body) ->
            let mutable scope = locals
            let mutable safe = 1
            for binding in group.Bindings do
                let value, next = run name locals binding.Body
                scope <- scope.Add(binding.Local, value)
                safe <- d.And(safe, next)
            let value, more = run name scope body
            value, d.And(safe, more)
        | Form.Match(subject, tree, branches) ->
            let subject, safe = inner subject
            let fits test value =
                let rec testValue = function
                    | Choice(c, a, b) -> d.If(c, testValue a, testValue b)
                    | Case(constructor, _) -> (match test with Test.Case other when constructor.Type = other.Type && constructor.Index = other.Index -> 1 | _ -> 0)
                    | List items -> (match test with Test.Nil when items.IsEmpty -> 1 | Test.Cons when not items.IsEmpty -> 1 | _ -> 0)
                    | value -> (match test with Test.Constant c -> equal (constant c) value | _ -> unknown "pattern test is not modelled")
                testValue value
            let rec decide path = function
                | Tree.Leaf(index, places) ->
                    let branch = branches[index]
                    under path (fun () -> run name (bind branch.Parameters (List.map (place (narrow path subject)) places)) branch.Body)
                | Tree.Switch(at, cases, otherwise) ->
                    let rec alternatives path = function
                        | [] -> match otherwise with Some tree -> decide path tree | None -> Unit, 0
                        | (test, tree) :: rest ->
                            let condition = fits test (place (narrow path subject) at)
                            if d.And(path, d.Not condition) = 0 then decide path tree
                            elif d.And(path, condition) = 0 then alternatives path rest
                            else
                                let a, safeA = decide (d.And(path, condition)) tree
                                let b, safeB = alternatives (d.And(path, d.Not condition)) rest
                                choose condition a b, d.If(condition, safeA, safeB)
                    alternatives path cases
            let value, more = decide 1 tree
            value, d.And(safe, more)
    try
        if expired () then raise Limit
        if plan.Bits |> Array.sumBy (fun bit -> if bit then 1 else 64) |> (<) 512 then unknown "symbolic inputs exceed 512 bits"
        let rec input (shape: ChecksInput.Shape) =
            match shape.Form with
            | ChecksInput.Whole slot -> Number(Array.init 64 (fun bit -> d.Variable(bit * plan.Bits.Length + slot)))
            | ChecksInput.Bit slot -> Boolean(d.Variable slot)
            | ChecksInput.Text slot -> Opaque(-slot - 1)
            | ChecksInput.Unit -> Unit
            | ChecksInput.Tuple items -> Product(List.map input items)
            | ChecksInput.Record fields -> Record(fields |> List.map (fun (name, shape) -> name, input shape) |> Map.ofList)
            | ChecksInput.Case(constructor, _, items) -> Case(constructor, List.map input items)
            | ChecksInput.Nil -> List []
            | ChecksInput.Cons(head, tail) -> lift (function List rest -> List(input head :: rest) | _ -> unknown "list input") (input tail)
            | ChecksInput.Select(slot, yes, no) -> choose (d.Variable slot) (input no) (input yes)
            | ChecksInput.Pick _ | ChecksInput.Call _ -> unknown "recursive inputs are sampled, not proved by induction"
            | ChecksInput.Function _ -> unknown "arbitrary function inputs require the extensional z3 model"
        let values = List.map input plan.Arguments
        let head, safe = run root.Name Map.empty root.Body
        let value, more = apply head values
        let violation = d.Not(d.And(safe, d.And(more, boolean value)))
        match d.Model violation with
        | None -> Valid
        | Some model ->
            let inputs = plan.Bits |> Array.mapi (fun slot isBit ->
                let bit index = match model.TryGetValue index with true, true -> 1UL | _ -> 0UL
                if isBit then int64 (bit slot)
                else [ 0..63 ] |> List.fold (fun value index -> value ||| (bit (index * plan.Bits.Length + slot) <<< index)) 0UL |> int64)
            Counterexample inputs
    with
    | Unknown(name, site, reason) -> Incomplete(name, site, reason)
    | Limit -> let name, site = current in Incomplete(name, site, "Boolean diagram work or quick-time budget exhausted (30000 nodes / 120000 cached decisions)")
    | error -> let name, site = current in Incomplete(name, site, "prover bug: symbolic translation failed: " + error.Message)
