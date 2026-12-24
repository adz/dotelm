/// Writes a program in dotelm's flat form as C. Every value takes one word. Nothing here asks .NET for its meaning.
module Gen

open System
open System.Text
open System.Collections.Generic
open DotElm.Compiler
open DotElm.Compiler.Checking
open DotElm.Compiler.Core
open DotElm.Compiler.Generate
open DotElm.Compiler.Generate.Flat

let private primitive (t: Type) =
    match t with
    | Type.Named(n, []) when n.Module.Package.StartsWith "elm/core@" -> n.Name
    | _ -> ""

type private Writer(p: Program) =
    let bodies, heads, literals = StringBuilder(), StringBuilder(), StringBuilder()
    let instances = Dictionary<string, string>()
    let texts, equals = Dictionary<string, string>(), Dictionary<string, string>()
    let pending = Queue<unit -> unit>()
    let mutable count = 0
    let fresh prefix =
        count <- count + 1
        $"{prefix}{count}"
    let clean (s: string) = String.collect (fun c -> if Char.IsAsciiLetterOrDigit c then string c else "_") s
    member _.Out = heads.ToString() + literals.ToString() + bodies.ToString()
    member _.Drain() =
        while pending.Count > 0 do
            pending.Dequeue () ()

    member _.Text(s: string) =
        match texts.TryGetValue s with
        | true, n -> n
        | _ ->
            let n = fresh "t"
            literals.AppendLine(
                $"""static const S {n} = {{ {s.Length}, {{ {String.Join(",", s |> Seq.map (int >> string))} }} }};"""
            )
            |> ignore
            texts[s] <- $"(V)&{n}"
            texts[s]

    member _.Cases(name) = p.Types[name].Info
    member this.CaseTest(c: Constructor, v) =
        let cases = this.Cases(c.Type).Cases |> List.map fst
        let boxed = cases |> List.filter (fun c -> c.Arity > 0)
        if c.Arity = 0 then $"{v} == {c.Index}"
        elif boxed.Length = cases.Length then (if cases.Length = 1 then "1" else $"P({v})[0] == {c.Index}")
        elif boxed.Length = 1 then $"BOX({v})"
        else $"(BOX({v}) && P({v})[0] == {c.Index})"

    /// An expression that says whether two values of a type are equal.
    member this.Equal(t: Type, a, b) =
        match primitive t with
        | "Int"
        | "Char"
        | "Bool"
        | "Order" -> $"({a} == {b})"
        | "Float" -> $"(fl({a}) == fl({b}))"
        | "String" -> $"text_eq({a}, {b})"
        | _ ->
            let key = string t
            let f =
                match equals.TryGetValue key with
                | true, n -> n
                | _ ->
                    let n = fresh "eq"
                    equals[key] <- n
                    heads.AppendLine $"static V {n}(V a, V b);" |> ignore
                    pending.Enqueue(fun () ->
                        let all pairs =
                            match pairs with
                            | [] -> "1"
                            | _ -> String.Join(" && ", pairs)
                        let part t i = this.Equal(t, $"P(a)[{i}]", $"P(b)[{i}]")
                        let body =
                            match t with
                            | Type.Unit -> "return 1;"
                            | Type.Tuple items -> $"return {all (List.mapi (fun i t -> part t i) items)};"
                            | Type.Record(fields, _) ->
                                $"return {all (fields |> Map.toList |> List.mapi (fun i (_, t) -> part t i))};"
                            | Type.Named(name, [ item ]) when name.Name = "List" ->
                                $"while (a && b) {{ if (!{part item 0}) return 0; a = P(a)[1]; b = P(b)[1]; }} return a == b;"
                            | Type.Named(name, given) ->
                                let info = this.Cases name
                                let env = Flat.given info.Parameters given
                                let one (c: Constructor, kinds) =
                                    $"case {c.Index}: return {all (kinds |> List.mapi (fun i t -> part (substitute env t) (i + 1)))};"
                                let boxed =
                                    info.Cases
                                    |> List.filter (fun (c, _) -> c.Arity > 0)
                                    |> List.map one
                                    |> String.concat " "
                                $"if (!BOX(a) || !BOX(b)) return a == b; if (P(a)[0] != P(b)[0]) return 0; switch (P(a)[0]) {{ {boxed} }} return 0;"
                            | _ -> failwith $"no equality for {t}"
                        bodies.AppendLine $"static V {n}(V a, V b) {{ {body} }}" |> ignore)
                    n
            $"{f}({a}, {b})"

    /// An expression that copies a value of a type to where memory is taken now. What a program keeps is copied; the rest
    /// is given back unread. Values cannot refer to newer ones, so there are no cycles.
    member this.Copy(t: Type, v) =
        match t with
        | Type.Unit -> v
        | _ when List.contains (primitive t) [ "Int"; "Char"; "Bool"; "Order"; "Float" ] -> v
        | _ when primitive t = "String" -> $"copy_text({v})"
        | _ ->
            let key = "copy " + string t
            match equals.TryGetValue key with
            | true, n -> $"{n}({v})"
            | _ ->
                let n = fresh "copy"
                equals[key] <- n
                heads.AppendLine $"static V {n}(V a);" |> ignore
                pending.Enqueue(fun () ->
                    let made from (items: Type list) =
                        let set =
                            items
                            |> List.mapi (fun i t ->
                                let v = this.Copy(t, $"P(a)[{i + from}]") in $"p[{i + from}] = {v};")
                            |> String.concat " "
                        let tag = if from = 1 then "p[0] = P(a)[0];" else ""
                        $"V* p = al({items.Length + from}); {tag} {set} return (V)p;"
                    let body =
                        match t with
                        | Type.Tuple items -> made 0 items
                        | Type.Record(fields, _) -> made 0 (fields |> Map.toList |> List.map snd)
                        | Type.Named(name, [ item ]) when name.Name = "List" ->
                            let head = this.Copy(item, "P(a)[0]")
                            $"V first = 0; V* last = &first; for (; a; a = P(a)[1]) {{ V h = {head}; V* p = al(2); p[0] = h; p[1] = 0; *last = (V)p; last = p + 1; }} return first;"
                        | Type.Named(name, given) ->
                            let info = this.Cases name
                            let env = Flat.given info.Parameters given
                            let one (c: Constructor, kinds) =
                                $"case {c.Index}: {{ {made 1 (List.map (substitute env) kinds)} }}"
                            let boxed =
                                info.Cases
                                |> List.filter (fun (c, _) -> c.Arity > 0)
                                |> List.map one
                                |> String.concat " "
                            $"if (!BOX(a)) return a; switch (P(a)[0]) {{ {boxed} }} return 0;"
                        | _ -> failwith $"no copy of {t}"
                    bodies.AppendLine $"static V {n}(V a) {{ {body} }}" |> ignore)
                $"{n}({v})"

    /// The C function for a method with these types.
    member this.Instance(m: Method, env: Given) =
        let key = $"{m.Id} " + String.Join(";", m.Keys |> List.map (fun k -> string (substitute env k)))
        match instances.TryGetValue key with
        | true, n -> n
        | _ ->
            let n = fresh (clean m.Name + "_")
            instances[key] <- n
            let all = m.Captures @ m.Parameters
            let ps =
                if all.IsEmpty then "void" else String.Join(", ", all |> List.map (fun q -> "V " + this.Name q.Local))
            heads.AppendLine $"static V {n}({ps});" |> ignore
            pending.Enqueue(fun () ->
                let out = StringBuilder()
                this.Tail(out, m, env, m.Body)
                bodies.AppendLine $"static V {n}({ps}) {{\n  for (;;) {{\n{out}  }}\n}}" |> ignore)
            n
    member _.Name(local: int) = if local < 0 then $"m{-local}" else $"l{local}"

    member this.Step(parent: Type, step, v) =
        match step with
        | Step.Item i -> $"P({v})[{i}]"
        | Step.Head -> $"P({v})[0]"
        | Step.Tail -> $"P({v})[1]"
        | Step.Argument(_, i) -> $"P({v})[{i + 1}]"
        | Step.Label name ->
            match parent with
            | Type.Record(fields, _) -> $"P({v})[{fields |> Map.toList |> List.findIndex (fst >> (=) name)}]"
            | _ -> failwith "a label of no record"

    member this.Box(out: StringBuilder, stack, items: string list) =
        let n = fresh "b"
        if stack then
            out.AppendLine $"V {n}[{items.Length}];" |> ignore
        else
            out.AppendLine $"V* {n} = al({items.Length});" |> ignore
        items |> List.iteri (fun i v -> out.AppendLine $"{n}[{i}] = {v};" |> ignore)
        $"(V){n}"

    member this.Constant(t: Type, c) =
        match c with
        | Constant.Bool b -> if b then "1" else "0"
        | Constant.Char r -> string r.Value
        | Constant.String s -> this.Text s
        | Constant.Unit -> "0"
        | Constant.Number n ->
            let isFloat = primitive t = "Float"
            match n with
            | NumericLiteral.Integer i when not isFloat ->
                if i = bigint Int64.MinValue then "INT64_MIN" else $"INT64_C({i})"
            | NumericLiteral.Integer i -> $"vf({i}.0)"
            | NumericLiteral.FloatingPoint(s, e) -> $"vf({s}e{e})"

    /// Writes what must happen first, and gives the value as an expression without effects.
    member this.Value(out: StringBuilder, m: Method, env: Given, code: Code) : string =
        let value c = this.Value(out, m, env, c)
        let kept c =
            let v = value c in
            (if v.Length < 24 then
                 v
             else
                 let n = fresh "v" in
                 out.AppendLine $"V {n} = {v};" |> ignore
                 n)
        let into f =
            let n = fresh "r" in
            out.AppendLine $"V {n};" |> ignore
            f n
            n
        let call (called: Method) given items =
            let env = Map.fold (fun all k t -> Map.add k (substitute env t) all) env given
            let captured = called.Captures |> List.map (fun q -> this.Name q.Local)
            let f = this.Instance(called, env)
            let n = fresh "c"
            let items = captured @ items
            out.AppendLine $"""V {n} = {f}({String.Join(", ", items)});""" |> ignore
            n
        match code.Op with
        | Op.Constant c -> this.Constant(substitute env code.Type, c)
        | Op.Local l -> this.Name l
        | Op.Value(v, given) -> if v.Definition.IsSome && v.Keys.IsEmpty then $"g{v.Id}" else call v given []
        | Op.Call(called, given, items) -> call called given (List.map kept items)
        | Op.Closure(called, given) ->
            let env = Map.fold (fun all k t -> Map.add k (substitute env t) all) env given
            let f = this.Instance(called, env)
            let w = fresh "w"
            let total = called.Captures.Length + called.Parameters.Length
            let held = called.Captures.Length
            let pass = String.Join(", ", [ for i in 0 .. total - 1 -> $"a[{i}]" ])
            heads.AppendLine $"static V {w}(V* a);" |> ignore
            bodies.AppendLine $"static V {w}(V* a) {{ return {f}({pass}); }}" |> ignore
            this.Box(
                out,
                false,
                [ $"(V){w}"; string (total - held); string held ]
                @ (called.Captures |> List.map (fun q -> this.Name q.Local))
            )
        | Op.Again _ -> failwith "a loop that is not last"
        | Op.External(view, types, items) ->
            this.External(out, view, List.map (substitute env) types, List.map kept items)
        | Op.Case(c, items) ->
            if items.IsEmpty then string c.Index else this.Box(out, false, string c.Index :: List.map kept items)
        | Op.Tuple items -> this.Box(out, false, List.map kept items)
        | Op.List items ->
            (List.map kept items, "0")
            ||> List.foldBack (fun h t ->
                let n = fresh "n" in
                out.AppendLine $"V {n} = cons({h}, {t});" |> ignore
                n)
        | Op.Record fields ->
            let made = fields |> List.map (fun (n, c) -> n, kept c) |> Map.ofList
            this.Box(out, false, made |> Map.toList |> List.map snd)
        | Op.Update(target, fields) ->
            let t = kept target
            let made = fields |> List.map (fun (n, c) -> n, kept c) |> Map.ofList
            match substitute env target.Type with
            | Type.Record(all, _) ->
                this.Box(
                    out,
                    false,
                    all
                    |> Map.toList
                    |> List.mapi (fun i (n, _) ->
                        match Map.tryFind n made with
                        | Some v -> v
                        | None -> $"P({t})[{i}]")
                )
            | _ -> failwith "an update of no record"
        | Op.Part(target, step) -> this.Step(substitute env target.Type, step, kept target)
        | Op.Apply(head, items) ->
            let f, items = kept head, List.map kept items
            let n = fresh "c"
            out.AppendLine $"""V {n} = ap({f}, {items.Length}, (V[]){{ {String.Join(", ", items)} }});""" |> ignore
            n
        | Op.Negate c ->
            if primitive (substitute env code.Type) = "Float" then $"vf(-fl({value c}))" else $"sub(0, {value c})"
        | Op.If(c, y, n) ->
            // `a && b` and `a || b` are written this way.
            let simple (x: Code) =
                let o = StringBuilder() in
                let v = this.Value(o, m, env, x) in
                if o.Length = 0 then Some v else None
            let test = value c
            match simple y, simple n with
            | Some y, Some n -> $"({test} ? {y} : {n})"
            | _ ->
                into (fun r ->
                    out.AppendLine $"if ({test}) {{" |> ignore
                    let v = this.Value(out, m, env, y) in
                    out.AppendLine $"{r} = {v}; }} else {{" |> ignore
                    let v = this.Value(out, m, env, n) in
                    out.AppendLine $"{r} = {v}; }}" |> ignore)
        | Op.Let(q, v, body) ->
            let v = value v
            out.AppendLine $"V {this.Name q.Local} = {v};" |> ignore
            value body
        | Op.Match(subject, tree, branches) ->
            into (fun r ->
                this.Match(
                    out,
                    m,
                    env,
                    subject,
                    tree,
                    branches,
                    fun body -> let v = this.Value(out, m, env, body) in out.AppendLine $"{r} = {v};" |> ignore
                ))

    member this.External(out: StringBuilder, view: string, types, items) =
        let kind =
            match types with
            | t :: _ -> primitive t
            | [] -> ""
        let compare op a b =
            match kind with
            | "Float" -> $"(fl({a}) {op} fl({b}))"
            | "Int"
            | "Char" -> $"({a} {op} {b})"
            | k -> failwith $"compare {k}"
        let number op f a b = if kind = "Float" then $"vf(fl({a}) {op} fl({b}))" else $"{f}({a}, {b})"
        let name = view.Replace("Elm.Kernel.", "")
        match name, items with
        | "Utils.equal", [ a; b ] -> this.Equal(types.Head, a, b)
        | "Utils.notEqual", [ a; b ] -> $"!{this.Equal(types.Head, a, b)}"
        | "Utils.lt", [ a; b ] -> compare "<" a b
        | "Utils.le", [ a; b ] -> compare "<=" a b
        | "Utils.gt", [ a; b ] -> compare ">" a b
        | "Utils.ge", [ a; b ] -> compare ">=" a b
        | "Utils.append", [ a; b ] when kind = "String" -> $"append({a}, {b})"
        | "Basics.add", [ a; b ] -> number "+" "add" a b
        | "Basics.sub", [ a; b ] -> number "-" "sub" a b
        | "Basics.mul", [ a; b ] -> number "*" "mul" a b
        | "Basics.idiv", [ a; b ] -> $"idiv({a}, {b})"
        | "Basics.modBy", [ a; b ] -> $"modby({a}, {b})"
        | "Basics.not", [ a ] -> $"!{a}"
        | "Basics.toFloat", [ a ] -> $"vf((double){a})"
        | "Basics.fdiv", [ a; b ] -> $"vf(fl({a}) / fl({b}))"
        | "Basics.log", [ a ] -> $"vf(log(fl({a})))"
        | "Basics.ceiling", [ a ] -> $"whole(ceil(fl({a})))"
        | "Basics.floor", [ a ] -> $"whole(floor(fl({a})))"
        | "Bitwise.and", [ a; b ] -> $"(V)((int32_t){a} & (int32_t){b})"
        | "Bitwise.shiftLeftBy", [ by; n ] -> $"(V)(int32_t)((uint32_t){n} << ({by} & 31))"
        | "Bitwise.shiftRightZfBy", [ by; n ] -> $"(V)((uint32_t){n} >> ({by} & 31))"
        | "Char.toCode", [ a ] -> a
        | "List.cons", [ a; b ] -> $"cons({a}, {b})"
        | "List.reverse", [ a ] -> $"reverse({a})"
        | "String.length", [ a ] -> $"TX({a})->n"
        | "String.characters", [ a ] -> $"characters({a})"
        | "String.slice", [ a; b; c ] -> $"slice({a}, {b}, {c})"
        | "String.foldl", [ a; b; c ] -> $"text_foldl({a}, {b}, {c})"
        | "JsArray.empty", [] -> "(V)&no_items"
        | "JsArray.length", [ a ] -> $"P({a})[0]"
        | "JsArray.unsafeGet", [ a; b ] -> $"item({a}, {b})"
        | "JsArray.initializeFromList", [ a; b ] -> $"from_list({a}, {b})"
        | _ -> failwith $"{view} is not written in C yet"

    /// The subject of a match is made on the stack when nothing but its parts is used.
    member this.Match(out: StringBuilder, m, env, subject, tree, branches, finish) =
        let rec keepsWhole tree =
            match tree with
            | Tree.Leaf(_, places) -> List.contains Place.Subject places
            | Tree.Switch(_, cases, rest) -> List.exists (snd >> keepsWhole) cases || Option.exists keepsWhole rest
        let stack = not (keepsWhole tree)
        let kept c =
            let v = this.Value(out, m, env, c) in
            (if v.Length < 24 then
                 v
             else
                 let n = fresh "v" in
                 out.AppendLine $"V {n} = {v};" |> ignore
                 n)
        let made =
            match subject.Op with
            | Op.Case(c, items) when not items.IsEmpty -> this.Box(out, stack, string c.Index :: List.map kept items)
            | Op.Tuple items -> this.Box(out, stack, List.map kept items)
            | Op.External("Elm.Kernel.String.at", _, [ place; text ]) ->
                let place, text = kept place, kept text
                let b, s, i = fresh "b", fresh "s", fresh "i"
                out.AppendLine($"V {i} = {place} < 0 ? 0 : {place}; V {b}[2], {b}n; V {s};") |> ignore
                let box = if stack then $"(V){b}" else failwith "at"
                out.AppendLine
                    $"if (likely({i} < TX({text})->n)) {{ {b}[0] = 0; {b}[1] = char_at(TX({text}), {i}, &{b}n); {s} = {box}; }} else {s} = 1;"
                |> ignore
                s
            | _ -> this.Value(out, m, env, subject)
        let s = fresh "s"
        out.AppendLine $"V {s} = {made};" |> ignore
        let rec place at : string * Type =
            match at with
            | Place.Subject -> s, substitute env subject.Type
            | Place.Part(parent, step, kind) -> let v, t = place parent in this.Step(t, step, v), substitute env kind
        let branches = Array.ofList branches
        let uses = Array.zeroCreate branches.Length
        let rec countUses tree =
            match tree with
            | Tree.Leaf(b, _) -> uses[b] <- uses[b] + 1
            | Tree.Switch(_, cases, rest) ->
                List.iter (snd >> countUses) cases
                Option.iter countUses rest
        countUses tree
        let labels = branches |> Array.map (fun _ -> fresh "B")
        let after = fresh "E"
        branches
        |> Array.iteri (fun b (parameters, _) ->
            for q in parameters do
                out.AppendLine $"V {this.Name q.Local};" |> ignore)
        let rec decide tree =
            match tree with
            | Tree.Leaf(b, places) ->
                let parameters, body = branches[b]
                List.iter2
                    (fun (q: Parameter) at -> out.AppendLine $"{this.Name q.Local} = {fst (place at)};" |> ignore)
                    parameters
                    places
                if uses[b] = 1 then finish body else out.AppendLine $"goto {labels[b]};" |> ignore
            | Tree.Switch(at, cases, rest) ->
                let v, kind = place at
                let cases, last =
                    match rest with
                    | Some r -> cases, r
                    | None -> List.take (cases.Length - 1) cases, snd (List.last cases)
                for test, tree in cases do
                    let condition =
                        match test with
                        | Test.Nil -> $"!{v}"
                        | Test.Cons -> v
                        | Test.Case c -> this.CaseTest(c, v)
                        | Test.Constant c -> this.Equal(kind, v, this.Constant(kind, c))
                    out.AppendLine $"if ({condition}) {{" |> ignore
                    decide tree
                    out.AppendLine "} else {" |> ignore
                decide last
                for _ in cases do
                    out.AppendLine "}" |> ignore
        decide tree
        if uses |> Array.exists (fun n -> n > 1) then
            out.AppendLine $"goto {after};" |> ignore
            uses
            |> Array.iteri (fun b n ->
                if n > 1 then
                    out.AppendLine $"{labels[b]}: {{" |> ignore
                    finish (snd branches[b])
                    out.AppendLine $"}} goto {after};" |> ignore)
            out.AppendLine $"{after}: ;" |> ignore

    member this.Tail(out: StringBuilder, m: Method, env, code: Code) =
        let tail = fun c -> this.Tail(out, m, env, c)
        match code.Op with
        | Op.If(c, y, n) ->
            let v = this.Value(out, m, env, c)
            out.AppendLine $"if ({v}) {{" |> ignore
            tail y
            out.AppendLine "} else {" |> ignore
            tail n
            out.AppendLine "}" |> ignore
        | Op.Let(q, v, body) ->
            let v = this.Value(out, m, env, v)
            out.AppendLine $"V {this.Name q.Local} = {v};" |> ignore
            tail body
        | Op.Match(subject, tree, branches) -> this.Match(out, m, env, subject, tree, branches, tail)
        | Op.Again items ->
            let made =
                List.zip m.Parameters items
                |> List.map (fun (q, c) ->
                    match c.Op with
                    | Op.Local l when l = q.Local -> None
                    | _ ->
                        let v = this.Value(out, m, env, c) in
                        let n = fresh "x" in
                        out.AppendLine $"V {n} = {v};" |> ignore
                        Some(q, n))
            for q, n in List.choose id made do
                out.AppendLine $"{this.Name q.Local} = {n};" |> ignore
            out.AppendLine "continue;" |> ignore
        | _ -> let v = this.Value(out, m, env, code) in out.AppendLine $"return {v};" |> ignore

    member this.Program(roots: (Method * string) list) =
        for v in p.Values do
            heads.AppendLine $"static V g{v.Id};" |> ignore
        let starts = [ for v in p.Values -> $"  g{v.Id} = {this.Instance(v, Map.empty)}();" ]
        let copies = [
            for m, name in roots -> (let v = this.Copy(m.Result, "a") in $"static V KEEP_{name}(V a) {{ return {v}; }}")
        ]
        let named = [ for m, name in roots -> $"#define {name} {this.Instance(m, Map.empty)}" ]
        this.Drain()
        String.Join(
            "\n",
            [
                "#include \"runtime.h\""
                this.Out
                yield! named
                yield! copies
                "static void start(void) {"
                yield! starts
                "}"
            ]
        )

[<EntryPoint>]
let main args =
    let L = IO.Path.Combine(__SOURCE_DIRECTORY__, "lexer") + "/"
    let p = Front.program [ L + "Lexing.elm"; L + "Letters.elm" ] [ "Lexing", "scan" ]
    let scan = p.Methods |> List.find (fun m -> m.Name = "scan")
    IO.File.WriteAllText(args[0], Writer(p).Program [ scan, "SCAN" ])
    0
