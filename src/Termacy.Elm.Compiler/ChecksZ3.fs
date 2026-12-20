/// A solver over the same lowered core as ChecksSymbolic, but the bit-vector work is handed to the
/// z3 program. An Int is one 64-bit bit-vector and a Bool one Boolean; checked arithmetic keeps the
/// overflow condition as a separate safety Boolean, so a property that would fault is refuted, never
/// proved. Algebraic data are still evaluated here; z3 sees only the bit-vectors and the guards.
module internal Termacy.Elm.Compiler.ChecksZ3

open System
open System.Collections.Generic
open System.Diagnostics
open System.IO
open System.Text.RegularExpressions
open Termacy.Elm.Compiler.Checking
open Termacy.Elm.Compiler.Core

exception Unknown of GlobalName * Site * string

type Outcome = Valid | Counterexample of int64 array | Incomplete of GlobalName * Site * string

type private ZValue =
    | ZInt of string
    | ZBool of string
    | ZUnit
    | ZInvalid
    | ZProduct of ZValue list
    | ZRecord of Map<string, ZValue>
    | ZCase of Constructor * ZValue list
    | ZList of ZValue list
    | ZCons of ZValue * ZValue
    | ZChoice of string * ZValue * ZValue
    | ZOpaque of int
    | ZLiteral of string
    | ZFunction of int * (ZValue list -> ZValue * string)

let private t = "true"
let private f = "false"
let private andT a b = if a = t then b elif b = t then a elif a = f || b = f then f else $"(and {a} {b})"
let private orT a b = if a = t || b = t then t elif a = f then b elif b = f then a else $"(or {a} {b})"
let private notT a = if a = t then f elif a = f then t else $"(not {a})"
let private xorT a b = if a = b then f elif a = t then notT b elif b = t then notT a elif a = f then b elif b = f then a else $"(xor {a} {b})"
let private iteT c a b = if a = b then a elif c = t then a elif c = f then b elif a = t && b = f then c elif a = f && b = t then notT c else $"(ite {c} {a} {b})"
let private bvConstant (number: int64) = $"""(_ bv{uint64 number} 64)"""

/// Finds the z3 program: TERMACY_Z3 overrides; otherwise the one copy in the repository root's
/// tools/z3 is used (walking up from the running assembly), then the copy a publish places beside
/// the tool, then PATH. The 34 MB binary is not copied into every build output.
let findZ3 () =
    match Environment.GetEnvironmentVariable "TERMACY_Z3" with
    | null | "" ->
        let rec inRepo (dir: DirectoryInfo) up =
            if up > 12 || isNull dir then None
            else
                let candidate = Path.Combine(dir.FullName, "tools", "z3", "z3")
                if File.Exists candidate then Some candidate else inRepo dir.Parent (up + 1)
        let beside = Path.Combine(AppContext.BaseDirectory, "libraries", "z3", "z3")
        match inRepo (DirectoryInfo AppContext.BaseDirectory) 0 with
        | Some found -> found
        | None -> if File.Exists beside then beside else "z3"
    | path -> path

type Z3 = { Path: string; Timeout: int }

let private runZ3 (z3: Z3) (script: string) : Result<string, string> =
    try
        let start = ProcessStartInfo(z3.Path)
        start.ArgumentList.Add "-in"
        start.ArgumentList.Add "-memory:256"
        start.RedirectStandardInput <- true
        start.RedirectStandardOutput <- true
        start.RedirectStandardError <- true
        start.UseShellExecute <- false
        use proc = new Process()
        proc.StartInfo <- start
        if not (proc.Start()) then Error "z3 did not start"
        else
            // Read both pipes concurrently so a full pipe can never deadlock the check, and give z3
            // a hard wall-clock budget: on expiry the whole process tree is killed.
            let outputTask = proc.StandardOutput.ReadToEndAsync()
            let errorTask = proc.StandardError.ReadToEndAsync()
            let sending = task {
                do! proc.StandardInput.WriteAsync script
                proc.StandardInput.Close()
            }
            if not (proc.WaitForExit z3.Timeout) then
                try proc.Kill(true) with _ -> ()
                proc.WaitForExit()
                try sending.GetAwaiter().GetResult() with _ -> ()
                Error "z3 exceeded its per-property time limit"
            else
                sending.GetAwaiter().GetResult()
                let output = outputTask.GetAwaiter().GetResult()
                let errors = errorTask.GetAwaiter().GetResult()
                if proc.ExitCode <> 0 then Error ("z3 failed: " + errors.Trim())
                else Ok output
    with
    | :? System.ComponentModel.Win32Exception ->
        Error $"z3 was not found at {z3.Path}; run scripts/restore-z3.sh or set TERMACY_Z3 to its path"
    | :? IOException as error -> Error ("z3 could not run: " + error.Message)

let solveWith (inputRules: Map<Type, Expr list>) (summaries: Map<GlobalName, (Expr * Expr) list>) (types: Map<GlobalName, TypeDefinition>) (z3: Z3) (trusted: Set<string>) (reviewed: Set<string>) (opaque: Set<GlobalName>) (definitions: Map<GlobalName, Definition>) (root: Definition) (plan: ChecksInput.Plan) =
    let mutable current = root.Name, root.Body.Site
    let mutable opaqueNext = 0
    let mutable freshNext = 0
    let mutable steps = 0
    let mutable depth = 0
    let globalMemo = Dictionary<GlobalName * Type list, ZValue * string>()
    let rec resultType = function Type.Function(_, rest) -> resultType rest | kind -> kind
    let isOpaque = function Type.Named(name, _) -> opaque.Contains name | _ -> false
    let opaqueValue () = opaqueNext <- opaqueNext + 1; ZOpaque opaqueNext, t
    let unknown reason = let name, site = current in raise (Unknown(name, site, reason))
    let terms = Dictionary<string * string, string>()
    let opposite = Dictionary<string, string>()
    let conjuncts = Dictionary<string, Set<string>>()
    let mutable currentPath = t
    let bindings = ResizeArray<string>()
    let assumptions = ResizeArray<string>()
    let calls = ResizeArray<GlobalName * ZValue list * ZValue>()
    let mutable openingSummary = Set.empty
    let mutable textSize = 0
    let share sort (text: string) =
        if not (text.StartsWith "(") then text
        else
            match terms.TryGetValue((sort, text)) with
            | true, name -> name
            | _ ->
                textSize <- textSize + text.Length
                if textSize > 1048576 || bindings.Count >= 20000 then unknown "SMT term-size bound exhausted (1 MiB / 20000 terms); simplify the property"
                let name = $"s{bindings.Count}"
                bindings.Add $"(define-fun {name} () {sort} {text})"
                terms[(sort, text)] <- name
                if sort = "Bool" && text.StartsWith("(not ") then
                    let inner = text.Substring(5, text.Length - 6)
                    opposite[name] <- inner
                    opposite[inner] <- name
                name
    let notT a =
        let a = share "Bool" a
        match opposite.TryGetValue a with
        | true, inverse -> inverse
        | _ -> share "Bool" (notT a)
    let andT a b =
        let a, b = share "Bool" a, share "Bool" b
        let parts value = match conjuncts.TryGetValue value with true, found -> found | _ -> Set.singleton value
        let items = Set.union (parts a) (parts b)
        if items |> Set.exists (fun item -> match opposite.TryGetValue item with true, inverse -> items.Contains inverse | _ -> false) then f
        else
            let term = share "Bool" (andT a b)
            if term <> t && term <> f then conjuncts[term] <- items
            term
    let xorT a b = share "Bool" (xorT a b)
    let orT a b = share "Bool" (orT a b)
    let rec compact value =
        steps <- steps + 1
        if steps > 20000 then unknown "symbolic value size exceeds the 20000-step bound"
        match value with
        | ZInt text -> ZInt(share "(_ BitVec 64)" text)
        | ZBool text -> ZBool(share "Bool" text)
        | ZProduct items -> ZProduct(List.map compact items)
        | ZRecord fields -> ZRecord(Map.map (fun _ value -> compact value) fields)
        | ZCase(ctor, items) -> ZCase(ctor, List.map compact items)
        | ZList items -> ZList(List.map compact items)
        | ZCons(head, tail) -> ZCons(compact head, compact tail)
        | ZChoice(condition, yes, no) -> ZChoice(share "Bool" condition, compact yes, compact no)
        | value -> value
    // Structural sameness, so that a conditional whose two sides are already the same value does
    // not become a ZChoice. Without this, bounded list recursion never reaches its base case.
    let rec same a b =
        steps <- steps + 1
        if steps > 20000 then unknown "structural comparison exceeds the 20000-step bound"
        match a, b with
        | ZInt a, ZInt b -> a = b
        | ZBool a, ZBool b -> a = b
        | ZUnit, ZUnit -> true
        | ZProduct a, ZProduct b | ZList a, ZList b -> a.Length = b.Length && List.forall2 same a b
        | ZCons(a, b), ZCons(c, d) -> same a c && same b d
        | ZRecord a, ZRecord b ->
            Map.keys a = Map.keys b && Map.forall (fun key value -> same value a[key]) b
        | ZCase(a, these), ZCase(b, those) -> a.Type = b.Type && a.Index = b.Index && List.forall2 same these those
        | ZChoice(c, a, b), ZChoice(d, e, g) -> c = d && same a e && same b g
        | ZOpaque a, ZOpaque b -> a = b
        | ZFunction _, ZFunction _ -> false
        | _ -> false
    let rec choose condition yes no =
        if same yes no then yes
        else
            match yes, no with
            | ZInt a, ZInt b -> ZInt(iteT condition a b)
            | ZBool a, ZBool b -> ZBool(iteT condition a b)
            | ZUnit, ZUnit -> ZUnit
            | _ -> ZChoice(condition, yes, no)
    let rec lift work = function
        | ZChoice(condition, yes, no) -> choose condition (lift work yes) (lift work no)
        | value -> work value
    let freshBit () = freshNext <- freshNext + 1; $"q{freshNext}"
    let boolean value = match value with ZBool value -> value | ZInvalid -> freshBit () | _ -> unknown "a non-Bool condition is not modelled"
    let number value = match value with ZInt value -> value | ZInvalid -> freshNext <- freshNext + 1; $"p{freshNext}" | _ -> unknown "non-Int arithmetic is not modelled"
    let rec equal a b =
        steps <- steps + 1
        if steps > 20000 then unknown "structural equality exceeds the 20000-step bound"
        match a, b with
        | ZChoice(c, y, n), b -> iteT c (equal y b) (equal n b)
        | a, ZChoice(c, y, n) -> iteT c (equal a y) (equal a n)
        | ZInt a, ZInt b -> $"(= {a} {b})"
        | ZBool a, ZBool b -> notT (xorT a b)
        | ZUnit, ZUnit -> t
        | ZInvalid, _ | _, ZInvalid -> freshBit ()
        | ZCons(a, b), ZCons(c, d) -> andT (equal a c) (equal b d)
        | ZCons(a, b), ZList(h :: tail) | ZList(h :: tail), ZCons(a, b) -> andT (equal a h) (equal b (ZList tail))
        | ZCons _, ZList [] | ZList [], ZCons _ -> f
        | ZProduct a, ZProduct b | ZList a, ZList b ->
            if a.Length <> b.Length then f else List.fold2 (fun found a b -> andT found (equal a b)) t a b
        | ZRecord a, ZRecord b ->
            if Map.keys a |> Seq.toList <> (Map.keys b |> Seq.toList) then f
            else Map.fold (fun found name a -> andT found (equal a b[name])) t a
        | ZCase(a, these), ZCase(b, those) ->
            if a.Type <> b.Type || a.Index <> b.Index then f
            else List.fold2 (fun found a b -> andT found (equal a b)) t these those
        | ZOpaque a, ZOpaque b -> if a = b then t else unknown "equality of different opaque evaluations is unknown; compare observable data instead"
        | ZLiteral a, ZLiteral b when a = b -> t
        | ZLiteral a, ZLiteral b ->
            if a.StartsWith("float:", StringComparison.Ordinal) || b.StartsWith("float:", StringComparison.Ordinal) then unknown "equality of different Float literals is not modelled"
            else f
        | ZFunction _, _ | _, ZFunction _ -> unknown "equality on functions is not modelled"
        | _ ->
            let tag = function ZCase(c, _) -> c.Name | ZUnit -> "unit" | ZInt _ -> "Int" | ZBool _ -> "Bool" | _ -> "data"
            unknown $"equality on {tag a} and {tag b} is not modelled"
    let rec primitive view values =
        match values |> List.tryFindIndex (function ZChoice _ -> true | _ -> false) with
        | Some index ->
            match values[index] with
            | ZChoice(condition, yes, no) ->
                let a, safeA = primitive view (List.updateAt index yes values)
                let b, safeB = primitive view (List.updateAt index no values)
                choose condition a b, iteT condition safeA safeB
            | _ -> failwith "choice"
        | None ->
            match view, values with
            | "Elm.Kernel.Basics.add", [ a; b ] ->
                let a, b = number a, number b
                ZInt $"(bvadd {a} {b})", notT $"(bvsaddo {a} {b})"
            | "Elm.Kernel.Basics.sub", [ a; b ] ->
                let a, b = number a, number b
                ZInt $"(bvsub {a} {b})", notT $"(bvssubo {a} {b})"
            | "Elm.Kernel.Basics.mul", [ a; b ] ->
                let a, b = number a, number b
                ZInt $"(bvmul {a} {b})", notT $"(bvsmulo {a} {b})"
            | "Elm.Kernel.Basics.not", [ a ] -> ZBool(notT (boolean a)), t
            | "Elm.Kernel.Basics.and", [ a; b ] -> ZBool(andT (boolean a) (boolean b)), t
            | "Elm.Kernel.Basics.or", [ a; b ] -> ZBool(orT (boolean a) (boolean b)), t
            | "Elm.Kernel.Basics.xor", [ a; b ] -> ZBool(xorT (boolean a) (boolean b)), t
            | "Elm.Kernel.Utils.equal", [ a; b ] -> ZBool(equal a b), t
            | "Elm.Kernel.Utils.notEqual", [ a; b ] -> ZBool(notT (equal a b)), t
            | "Elm.Kernel.Utils.lt", [ a; b ] -> ZBool $"(bvslt {number a} {number b})", t
            | "Elm.Kernel.Utils.gt", [ a; b ] -> ZBool $"(bvsgt {number a} {number b})", t
            | "Elm.Kernel.Utils.le", [ a; b ] -> ZBool $"(bvsle {number a} {number b})", t
            | "Elm.Kernel.Utils.ge", [ a; b ] -> ZBool $"(bvsge {number a} {number b})", t
            | "Elm.Kernel.List.cons", [ head; tail ] -> (match tail with ZList rest -> ZList(head :: rest) | _ -> ZCons(head, tail)), t
            | _ -> unknown $"symbolic operation {view} is not modelled"
    let rec apply head (values: ZValue list) =
        match head with
        | ZChoice(condition, yes, no) ->
            let a, safeA = apply yes values
            let b, safeB = apply no values
            choose condition a b, iteT condition safeA safeB
        | _ when values.IsEmpty -> head, t
        | ZFunction(arity, work) when values.Length < arity -> ZFunction(arity - values.Length, fun rest -> work (values @ rest)), t
        | ZFunction(arity, work) ->
            let value, safe = work (List.take arity values)
            let answer, rest = apply value (List.skip arity values)
            answer, andT safe rest
        | _ -> unknown "application is not modelled"
    // A value unconstrained by the proof inputs. Projections reach it only on a match branch the
    // guard discards, so it cannot change the answer; it exists to keep projections total.
    let rec fresh kind =
        match kind with
        | kind when kind = ChecksInput.intType ->
            freshNext <- freshNext + 1
            ZInt $"p{freshNext}"
        | kind when kind = ChecksInput.boolType ->
            freshNext <- freshNext + 1
            ZBool $"q{freshNext}"
        | Type.Unit -> ZUnit
        | Type.Tuple items -> ZProduct(List.map fresh items)
        | Type.Record(fields, None) -> ZRecord(fields |> Map.map (fun _ item -> fresh item))
        | Type.Named(name, [ element ]) when name = { Module = { Package = "elm/core@1.0.5"; Name = [ "List" ] }; Name = "List" } -> ZList []
        | _ -> ZInvalid
    let rec arbitrary active kind =
        match kind with
        | kind when kind = ChecksInput.intType || kind = ChecksInput.boolType -> fresh kind
        | Type.Unit -> ZUnit
        | Type.Named(name, _) when name.Module.Package = "elm/core@1.0.5" && name.Module.Name = [ "String" ] -> fst (opaqueValue ())
        | Type.Tuple items -> ZProduct(List.map (arbitrary active) items)
        | Type.Record(fields, None) -> ZRecord(Map.map (fun _ -> arbitrary active) fields)
        | Type.Named(name, given) when not (Set.contains kind active) ->
            match Map.tryFind name types with
            | Some definition when not definition.Cases.IsEmpty ->
                let cases = definition.Cases |> List.map (fun (ctor, fields) -> ZCase(ctor, fields |> List.map (Types.instantiate definition.Parameters given >> arbitrary (Set.add kind active))))
                let rec select = function
                    | [ value ] -> value
                    | first :: rest -> choose (freshBit ()) first (select rest)
                    | [] -> unknown "contract result has no finite constructors"
                select cases
            | _ -> unknown "contract result has no established symbolic model"
        | _ -> unknown "recursive or function-valued contract results have no established symbolic model"
    let rec narrow path = function
        | ZChoice(c, yes, no) when andT path c = f -> narrow path no
        | ZChoice(c, yes, no) when andT path (notT c) = f -> narrow path yes
        | value -> value
    let under path work =
        let previous = currentPath
        currentPath <- path
        try work () finally currentPath <- previous
    let part value step target =
        lift (fun value ->
            match value, step with
            | ZProduct values, Step.Item index -> values[index]
            | ZRecord fields, Step.Label name -> fields[name]
            | ZCase(ctor, values), Step.Argument(wanted, index) when ctor.Type = wanted.Type && ctor.Index = wanted.Index && index < values.Length -> values[index]
            | ZList(head :: _), Step.Head -> head
            | ZList(_ :: rest), Step.Tail -> ZList rest
            | ZCons(head, _), Step.Head -> head
            | ZCons(_, tail), Step.Tail -> tail
            | _ -> fresh target) (narrow currentPath value)
    let rec place subject = function
        | Place.Subject -> subject
        | Place.Part(p, step, kind) -> part (place subject p) step kind
    let constant = function
        | Constant.Number(Integer number) when number >= bigint Int64.MinValue && number <= bigint Int64.MaxValue -> ZInt(bvConstant (int64 number))
        | Constant.Number(FloatingPoint(significand, exponent)) -> ZLiteral($"float:{significand}e{exponent}")
        | Constant.Bool value -> ZBool(if value then t else f)
        | Constant.Char rune -> ZLiteral($"char:{rune.Value}")
        | Constant.String text -> ZLiteral("string:" + text)
        | Constant.Unit -> ZUnit
        | _ -> unknown "literal is not modelled"
    let rec run (name: GlobalName) (locals: Map<Local, ZValue>) (expr: Expr) : ZValue * string =
        current <- name, expr.Site
        steps <- steps + 1
        if depth >= 128 || steps > 20000 then unknown "symbolic evaluation has no established bound (128 levels / 20000 steps)"
        depth <- depth + 1
        try
            let value, safe = evaluate name locals expr
            compact value, share "Bool" safe
        finally depth <- depth - 1
    and evaluate (name: GlobalName) (locals: Map<Local, ZValue>) (expr: Expr) : ZValue * string =
        let inner = run name locals
        let all expressions =
            let values = List.map inner expressions
            List.map fst values, values |> List.fold (fun safe (_, next) -> andT safe next) t
        let bind (parameters: Parameter list) values = List.fold2 (fun locals (p: Parameter) value -> Map.add p.Local value locals) locals parameters values
        match expr.Form with
        | Form.Constant value -> constant value, t
        | Form.Local(local, _) -> locals[local], t
        | Form.Global(other, given) when summaries.ContainsKey other ->
            let rec arrows args = function Type.Function(a, b) -> arrows (a :: args) b | result -> List.rev args, result
            let arguments, result = arrows [] expr.Type
            ZFunction(arguments.Length, fun values ->
                if openingSummary.Contains other then unknown "a contract predicate depends cyclically on its function"
                openingSummary <- openingSummary.Add other
                try
                    let mutable safe = t
                    let premises = ResizeArray<string>()
                    let constraints = ResizeArray<string>()
                    let value =
                        calls |> Seq.tryPick (fun (callee, before, result) -> if callee = other && List.forall2 same before values then Some result else None)
                        |> Option.defaultWith (fun () ->
                            let resultValue = arbitrary Set.empty result
                            for callee, before, beforeResult in calls do
                                if callee = other then
                                    let sameArguments = List.fold2 (fun condition a b -> andT condition (equal a b)) t before values
                                    assumptions.Add(orT (notT sameArguments) (equal beforeResult resultValue))
                            calls.Add(other, values, resultValue)
                            resultValue)
                    for requires, ensures in summaries[other] do
                        let count = fst (arrows [] requires.Type) |> List.length
                        let inputs = List.take count values
                        let condition, conditionSafe = run other Map.empty requires
                        let condition, more = apply condition inputs
                        let condition = boolean condition
                        safe <- andT safe (andT conditionSafe (andT more condition))
                        premises.Add condition
                        let promise, promiseSafe = run other Map.empty ensures
                        let promise, more = apply promise (inputs @ [ value ])
                        constraints.Add(andT promiseSafe (andT more (boolean promise)))
                    let premise = premises |> Seq.fold andT t
                    let constraint' = constraints |> Seq.fold andT t
                    assumptions.Add(orT (notT (andT currentPath premise)) constraint')
                    value, safe
                finally openingSummary <- openingSummary.Remove other), t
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
            if trusted.Contains view then ZFunction(arity, primitive view), t
            elif reviewed.Contains view && isOpaque (resultType expr.Type) then
                if arity = 0 then opaqueValue () else ZFunction(arity, fun _ -> opaqueValue ()), t
            else ZFunction(arity, primitive view), t
        | Form.Constructor(constructor, _) ->
            if constructor.Arity = 0 then ZCase(constructor, []), t
            else ZFunction(constructor.Arity, fun items -> ZCase(constructor, items), t), t
        | Form.Lambda(parameters, body) -> ZFunction(parameters.Length, fun values -> run name (bind parameters values) body), t
        | Form.Apply(head, arguments) ->
            let head, safe = inner head
            let arguments, safeArgs = all arguments
            let value, safeBody = apply head arguments
            value, andT safe (andT safeArgs safeBody)
        | Form.If(condition, yes, no) ->
            let condition, safe = inner condition
            match boolean condition with
            | c when c = t -> let value, rest = inner yes in value, andT safe rest
            | c when c = f -> let value, rest = inner no in value, andT safe rest
            | condition ->
                let a, safeA = under (andT currentPath condition) (fun () -> inner yes)
                let b, safeB = under (andT currentPath (notT condition)) (fun () -> inner no)
                choose condition a b, andT safe (iteT condition safeA safeB)
        | Form.Negate target ->
            let value, safe = inner target
            let answer, more = primitive "Elm.Kernel.Basics.sub" [ ZInt(bvConstant 0L); value ]
            answer, andT safe more
        | Form.Tuple items -> let values, safe = all items in ZProduct values, safe
        | Form.List items -> let values, safe = all items in ZList values, safe
        | Form.Record fields -> let values, safe = all (List.map snd fields) in ZRecord(Map.ofList (List.zip (List.map fst fields) values)), safe
        | Form.Update(target, fields) ->
            let target, safe = inner target
            let values, more = all (List.map snd fields)
            lift (function ZRecord known -> ZRecord(List.fold2 (fun known (name, _) value -> Map.add name value known) known fields values) | _ -> unknown "record replacement is not modelled") target, andT safe more
        | Form.Part(target, step) -> let value, safe = inner target in part value step expr.Type, safe
        | Form.Let(group, body) ->
            let mutable scope = locals
            let mutable safe = t
            for binding in group.Bindings do
                let value, next = run name locals binding.Body
                scope <- scope.Add(binding.Local, value)
                safe <- andT safe next
            let value, more = run name scope body
            value, andT safe more
        | Form.Match(subject, tree, branches) ->
            let subject, safe = inner subject
            let fits test value =
                let rec testValue = function
                    | ZChoice(c, a, b) -> iteT c (testValue a) (testValue b)
                    | ZCase(constructor, _) -> (match test with Test.Case other when constructor.Type = other.Type && constructor.Index = other.Index -> t | _ -> f)
                    | ZList items -> (match test with Test.Nil when items.IsEmpty -> t | Test.Cons when not items.IsEmpty -> t | _ -> f)
                    | ZCons _ -> (match test with Test.Cons -> t | _ -> f)
                    | ZInvalid -> freshBit ()
                    | value -> (match test with Test.Constant c -> equal (constant c) value | _ -> unknown "pattern test is not modelled")
                testValue value
            // The path is the conjunction of tests that led here. A branch whose test contradicts
            // it is skipped, which is what makes structural recursion over a bounded list reach its
            // base case instead of evaluating the impossible non-empty branch forever.
            let rec decide path = function
                | Tree.Leaf(index, places) ->
                    let branch = branches[index]
                    under path (fun () -> run name (bind branch.Parameters (List.map (place (narrow path subject)) places)) branch.Body)
                | Tree.Switch(at, cases, otherwise) ->
                    let rec alternatives path = function
                        | [] -> match otherwise with Some tree -> decide path tree | None -> unknown "an exhaustive match had no reachable case"
                        | [ (test, tree) ] when otherwise.IsNone ->
                            // The checker proved one case always matches, so the last case of an
                            // exhaustive switch is forced once the earlier ones failed; there is no
                            // default to merge with.
                            decide (andT path (fits test (place (narrow path subject) at))) tree
                        | (test, tree) :: rest ->
                            let condition = fits test (place (narrow path subject) at)
                            if andT path condition = f then alternatives path rest
                            elif andT path (notT condition) = f then decide (andT path condition) tree
                            else
                                let a, safeA = decide (andT path condition) tree
                                let b, safeB = alternatives (andT path (notT condition)) rest
                                choose condition a b, iteT condition safeA safeB
                    alternatives path cases
            let value, more = decide currentPath tree
            value, andT safe more
    and assumeRules kind value =
        match value with
        | ZChoice(condition, yes, no) ->
            under (andT currentPath condition) (fun () -> assumeRules kind yes)
            under (andT currentPath (notT condition)) (fun () -> assumeRules kind no)
        | _ ->
            for rule in Map.tryFind kind inputRules |> Option.defaultValue [] do
                let predicate, safe = run root.Name Map.empty rule
                let result, more = apply predicate [ value ]
                assumptions.Add(orT (notT currentPath) (andT safe (andT more (boolean result))))
            match kind, value with
            | Type.Tuple kinds, ZProduct values -> List.iter2 assumeRules kinds values
            | Type.Record(kinds, _), ZRecord values -> kinds |> Map.iter (fun label kind -> assumeRules kind values[label])
            | Type.Named(name, given), ZCase(ctor, values) ->
                match Map.tryFind name types with
                | Some definition ->
                    let kinds = definition.Cases |> List.find (fst >> (=) ctor) |> snd |> List.map (Types.instantiate definition.Parameters given)
                    List.iter2 assumeRules kinds values
                | None -> ()
            | _ -> ()
    let mutable functionNext = 0
    let rec input (shape: ChecksInput.Shape) : ZValue =
        match shape.Form with
        | ChecksInput.Whole slot -> ZInt $"v{slot}"
        | ChecksInput.Bit slot -> ZBool $"v{slot}"
        | ChecksInput.Text slot -> ZOpaque(-slot - 1)
        | ChecksInput.Unit -> ZUnit
        | ChecksInput.Tuple items -> ZProduct(List.map input items)
        | ChecksInput.Record fields -> ZRecord(fields |> List.map (fun (name, shape) -> name, input shape) |> Map.ofList)
        | ChecksInput.Case(constructor, _, items) -> ZCase(constructor, List.map input items)
        | ChecksInput.Nil -> ZList []
        | ChecksInput.Cons(head, tail) -> lift (function ZList rest -> ZList(input head :: rest) | tail -> ZCons(input head, tail)) (input tail)
        | ChecksInput.Select(slot, yes, no) -> choose $"v{slot}" (input no) (input yes)
        | ChecksInput.Pick _ | ChecksInput.Call _ -> unknown "recursive inputs are sampled, not proved by induction"
        | ChecksInput.Function(keys, result, _) ->
            functionNext <- functionNext + 1
            let identity = { root.Name with Name = $"$inputFunction/{functionNext}" }
            ZFunction(keys.Length, fun values ->
                let previous = calls |> Seq.filter (fun (name, _, _) -> name = identity) |> Seq.toList
                match previous |> List.tryPick (fun (_, before, value) -> if List.forall2 same before values then Some value else None) with
                | Some value -> assumeRules result.Type value; value, t
                | None ->
                    let value = arbitrary Set.empty result.Type
                    assumeRules result.Type value
                    for _, before, beforeResult in previous do
                        let sameArguments = List.fold2 (fun condition a b -> andT condition (equal a b)) t before values
                        assumptions.Add(orT (notT sameArguments) (equal beforeResult value))
                    calls.Add(identity, values, value)
                    value, t)
    try
        let values = List.map input plan.Arguments
        let head, safe = run root.Name Map.empty root.Body
        let value, more = apply head values
        let violation = notT (andT safe (andT more (boolean value)))
        let declarations =
            [ for slot in 0 .. plan.Bits.Length - 1 ->
                  if plan.Bits[slot] then $"(declare-const v{slot} Bool)" else $"(declare-const v{slot} (_ BitVec 64))" ]
        let freshDeclarations =
            [ for slot in 1 .. freshNext do
                  yield $"(declare-const p{slot} (_ BitVec 64))"
                  yield $"(declare-const q{slot} Bool)" ]
        let requested = [ for slot in 0 .. plan.Bits.Length - 1 -> $"v{slot}" ] |> String.concat " "
        let prefix = String.concat "\n" ([ "(set-option :timeout " + string z3.Timeout + ")"; "(set-logic QF_BV)" ] @ declarations @ freshDeclarations @ List.ofSeq bindings @ (assumptions |> Seq.map (fun term -> $"(assert {term})") |> Seq.toList) @ [ $"(assert {violation})" ])
        match runZ3 z3 (prefix + "\n(check-sat)\n") with
        | Error reason -> Incomplete(root.Name, root.Body.Site, reason)
        | Ok first ->
            let sat = Regex.Match(first, @"^\s*sat\s*$", RegexOptions.Multiline).Success
            let unsat = Regex.Match(first, @"^\s*unsat\s*$", RegexOptions.Multiline).Success
            if unsat then Valid
            elif not sat then Incomplete(root.Name, root.Body.Site, "z3 could not decide the query within its time limit")
            elif functionNext > 0 then
                Incomplete(root.Name, root.Body.Site, "arbitrary-function model admits a failure; no sampled concrete function reproduced it; try a smaller property")
            else
                match runZ3 z3 (prefix + $"\n(check-sat)\n(get-value ({requested}))\n") with
                | Error reason -> Incomplete(root.Name, root.Body.Site, reason)
                | Ok output ->
                    let inputs = plan.Bits |> Array.mapi (fun slot isBit ->
                        let wanted = $"v{slot}"
                        let found = Regex.Match(output, $@"\(({wanted})\s+(#x[0-9a-fA-F]+|true|false)\)")
                        if not found.Success then raise (Unknown(root.Name, root.Body.Site, "z3 returned no value for an input"))
                        let text = found.Groups[2].Value
                        if isBit then (if text = "true" then 1L else 0L)
                        else
                            let bytes = BitConverter.GetBytes(Convert.ToUInt64(text.Substring 2, 16))
                            BitConverter.ToInt64(bytes, 0))
                    Counterexample inputs
    with
    | Unknown(name, site, reason) -> Incomplete(name, site, reason)
    | :? IOException as error -> Incomplete(root.Name, root.Body.Site, "z3 could not run: " + error.Message)
    | error -> Incomplete(root.Name, root.Body.Site, "prover bug: z3 translation failed: " + error.Message)

let solve z3 trusted reviewed opaque definitions root plan =
    solveWith Map.empty Map.empty Map.empty z3 trusted reviewed opaque definitions root plan
