/// Reads core as `CoreTold.elm` writes it.
module DotElm.Compiler.Core.CoreRead

open System
open System.Collections.Generic
open System.Globalization
open System.Security.Cryptography
open System.Text
open DotElm.Compiler
open DotElm.Compiler.Checking
open DotElm.Compiler.Core

/// `Contents` has the types that hold others, each with the function that lists what is in one.
type Program = { Contents: Map<GlobalName, GlobalName>; Modules: Map<ModuleId, Module> }

/// Names that came before, so that each is only made once, and the types by their numbers.
type private Known() =
    let homes = Dictionary<string, ModuleId>()
    let names = Dictionary<string, GlobalName>()
    let cases = Dictionary<string, Constructor>()
    let types = List<Type>()
    let kept (known: Dictionary<string, 'item>) make text =
        match known.TryGetValue text with
        | true, item -> item
        | _ ->
            let item = make text
            known[text] <- item
            item
    let home package (name: string) = { Package = package; Name = name.Split '.' |> List.ofArray }
    member _.Home text =
        kept
            homes
            (fun text ->
                match text.Split ' ' with
                | [| package; name |] -> home package name
                | _ -> raise (FormatException $"not a module: {text}"))
            text
    member this.Name text =
        kept
            names
            (fun text ->
                let last = text.LastIndexOf ' '
                { Module = this.Home(text.Substring(0, last)); Name = text.Substring(last + 1) })
            text
    member this.Case text =
        kept
            cases
            (fun text ->
                let words = text.Split ' '
                {
                    Type = this.Name $"{words[0]} {words[1]} {words[2]}"
                    Index = Int32.Parse words[3]
                    Name = words[4]
                    Arity = Int32.Parse words[5]
                })
            text
    member _.Type(number: int) = types[number]
    /// The next type, from the line that says what it is made of.
    member this.Add(text: string) =
        let words = text.Split ' '
        let from start = words |> Seq.skip start |> Seq.map (Int32.Parse >> this.Type) |> List.ofSeq
        types.Add(
            match words[0] with
            | "v" -> Type.Variable(Int32.Parse words[1])
            | "u" -> Type.Unit
            | "n" -> Type.Named(this.Name $"{words[1]} {words[2]} {words[3]}", from 4)
            | "f" -> Type.Function(this.Type(Int32.Parse words[1]), this.Type(Int32.Parse words[2]))
            | "t" -> Type.Tuple(from 1)
            | "r" ->
                let tail = if words[1] = "-" then None else Some(Int32.Parse words[1])
                let names = words[2].Split(',', StringSplitOptions.RemoveEmptyEntries) |> List.ofArray
                Type.Record(List.zip names (from 3) |> Map.ofList, tail)
            | other -> raise (FormatException $"not a type: {other}")
        )

/// The type of an item, or of a part of it, when the type of the whole says it.
let private partOf step kind =
    match step, kind with
    | Step.Item index, Type.Tuple items -> List.tryItem index items
    | Step.Label name, Type.Record(fields, _) -> fields.TryFind name
    | Step.Head, Type.Named(_, [ item ]) -> Some item
    | Step.Tail, _ -> Some kind
    | _ -> None

let rec private resultOf count kind =
    match count, kind with
    | 0, _ -> Some kind
    | _, Type.Function(_, result) -> resultOf (count - 1) result
    | _ -> None

/// The type of each of this many arguments, where the function's type says it.
let rec private argumentsOf count kind =
    match count, kind with
    | 0, _ -> []
    | _, Type.Function(argument, result) -> Some argument :: argumentsOf (count - 1) result
    | _ -> None :: argumentsOf (count - 1) kind

let private unescaped (text: string) =
    if text.Contains '\\' then
        let out = StringBuilder()
        let mutable at = 0
        while at < text.Length do
            if text[at] = '\\' then
                at <- at + 1
                out.Append(
                    match text[at] with
                    | 'n' -> '\n'
                    | 'r' -> '\r'
                    | other -> other
                )
                |> ignore
            else
                out.Append text[at] |> ignore
            at <- at + 1
        out.ToString()
    else
        text

/// The lines, read from the first to the last. `textOf` gives the source with a path.
type private Reader(lines: string array, known: Known, textOf: string -> string) =
    let mutable at = 0
    let next () =
        at <- at + 1
        lines[at - 1]
    let number (text: string) = Int32.Parse(text, CultureInfo.InvariantCulture)
    let line () = unescaped (next ())
    let several read = List.init (number (next ())) (fun _ -> read ())
    let optional read = several read |> List.tryHead
    let heads = Dictionary<GlobalName, Scheme>()
    let locals = Dictionary<int, Scheme>()
    /// What a line says of a type: its number, `=` when what is around it says it, or `.` when its parts do.
    let rec said () =
        let text = next ()
        if text[0] = '@' then
            known.Add(text.Substring 1)
            said ()
        else
            text
    let kind () = known.Type(number (said ()))
    let expectedOr (expected: Type option) =
        match said () with
        | "=" -> expected |> Option.defaultWith (fun () -> raise (FormatException "nothing says this type"))
        | text -> known.Type(number text)
    let name () = known.Name(next ())
    let range () =
        match next().Split ' ' |> Array.map number with
        | [| offset; row; column; endOffset; endRow; endColumn |] -> {
            Start = { Offset = offset; Line = row; Column = column }
            End = { Offset = endOffset; Line = endRow; Column = endColumn }
          }
        | _ -> raise (FormatException "not a range")
    let variable () =
        match next().Split ' ' with
        | [| id; limit; recordOnly |] -> {
            Id = number id
            Constraint =
                match limit with
                | "any" -> Constraint.Any
                | "number" -> Constraint.Number
                | "comparable" -> Constraint.Comparable
                | "appendable" -> Constraint.Appendable
                | "compappend" -> Constraint.CompAppend
                | other -> raise (FormatException $"not a limit: {other}")
            RecordOnly = (recordOnly = "1")
          }
        | _ -> raise (FormatException "not a type variable")
    let truth () = next () = "1"
    /// A number and a name.
    let numbered () =
        let text = next ()
        let space = text.IndexOf ' '
        number (text.Substring(0, space)), text.Substring(space + 1)

    let step () =
        let text = next ()
        match text.IndexOf ' ' with
        | -1 -> if text = "head" then Step.Head else Step.Tail
        | space ->
            let rest = text.Substring(space + 1)
            match text.Substring(0, space) with
            | "item" -> Step.Item(number rest)
            | "label" -> Step.Label rest
            | _ ->
                let space = rest.IndexOf ' '
                Step.Argument(known.Case(rest.Substring(space + 1)), number (rest.Substring(0, space)))

    let constant () =
        match next () with
        | "number" -> Constant.Number(Lexer.number (next ()))
        | "bool" -> Constant.Bool(truth ())
        | "char" -> Constant.Char(Rune.GetRuneAt(line (), 0))
        | "text" -> Constant.String(line ())
        | _ -> Constant.Unit

    /// `subject` is the type of what is looked at.
    let rec place subject =
        match next () with
        | "subject" -> Place.Subject
        | _ ->
            let inner = place subject
            let step = step ()
            let around =
                match inner with
                | Place.Subject -> subject
                | Place.Part(_, _, kind) -> kind
            Place.Part(inner, step, expectedOr (partOf step around))

    let rec tree subject =
        match next () with
        | "leaf" ->
            let branch = number (next ())
            Tree.Leaf(branch, several (fun () -> place subject))
        | "switch" ->
            let at = place subject
            let cases = several (fun () -> tested subject)
            Tree.Switch(at, cases, optional (fun () -> tree subject))
        | _ -> raise (FormatException(line ()))

    and tested subject =
        let test =
            match next () with
            | "case" -> Test.Case(known.Case(next ()))
            | "nil" -> Test.Nil
            | "cons" -> Test.Cons
            | _ -> Test.Constant(constant ())
        test, tree subject

    let knowing local quantified kind = locals[local] <- { Variables = quantified; Body = kind }

    let instantiated (scheme: Scheme) types = Types.instantiate scheme.Variables types scheme.Body

    /// `kind` is the type of the function that they are of.
    let parameters kind =
        let count = number (next ())
        kind
        |> Option.map (argumentsOf count)
        |> Option.defaultValue (List.replicate count None)
        |> List.map (fun expected ->
            let local, name = numbered ()
            let kind = expectedOr expected
            knowing local [] kind
            { Local = local; Name = name; Type = kind })

    /// `expected` is the type that what is around it gives it.
    let rec expression (expected: Type option) : Expr =
        match said () with
        | "." ->
            let site, word = numbered ()
            let form = form None word
            { Type = fromParts form; Site = site; Form = form }
        | text ->
            let kind =
                match text, expected with
                | "=", Some kind -> kind
                | _ -> known.Type(number text)
            let site, word = numbered ()
            { Type = kind; Site = site; Form = form (Some kind) word }

    and fromParts form : Type =
        let found =
            match form with
            | Form.Local(local, types) -> Some(instantiated locals[local] types)
            | Form.Global(name, types) -> Some(instantiated heads[name] types)
            | Form.Tuple items -> Some(Type.Tuple(items |> List.map _.Type))
            | Form.Record fields ->
                Some(Type.Record(fields |> List.map (fun (name, item) -> name, item.Type) |> Map.ofList, None))
            | Form.Update(target, _) -> Some target.Type
            | Form.Part(target, step) -> partOf step target.Type
            | Form.Apply(head, items) -> resultOf items.Length head.Type
            | Form.Negate item -> Some item.Type
            | Form.If(_, yes, _) -> Some yes.Type
            | Form.Let(_, body) -> Some body.Type
            | Form.Match(_, _, first :: _) -> Some first.Body.Type
            | _ -> None
        found |> Option.defaultWith (fun () -> raise (FormatException "its parts do not say this type"))

    /// `kind` is the type of the whole, if that is known already.
    and form (kind': Type option) word =
        match word with
        | "constant" -> Form.Constant(constant ())
        | "local" ->
            let local = number (next ())
            Form.Local(local, several kind)
        | "global" ->
            let name = name ()
            Form.Global(name, several kind)
        | "external" ->
            let view = line ()
            Form.External(view, several kind)
        | "constructor" ->
            let case = known.Case(next ())
            Form.Constructor(case, several kind)
        | "tuple" -> Form.Tuple(several (fun () -> expression None))
        | "list" ->
            let item = kind' |> Option.bind (partOf Step.Head)
            Form.List(several (fun () -> expression item))
        | "record" -> Form.Record(several (fun () -> labelled kind'))
        | "update" ->
            let target = expression kind'
            Form.Update(target, several (fun () -> labelled (Some target.Type)))
        | "part" ->
            let target = expression None
            Form.Part(target, step ())
        | "lambda" ->
            let parameters = parameters kind'
            Form.Lambda(parameters, expression (kind' |> Option.bind (resultOf parameters.Length)))
        | "apply" ->
            let head = expression None
            let count = number (next ())
            Form.Apply(head, argumentsOf count head.Type |> List.map expression)
        | "negate" -> Form.Negate(expression kind')
        | "if" ->
            let test = expression None
            let yes = expression kind'
            Form.If(test, yes, expression kind')
        | "let" ->
            let recursive = truth ()
            let bindings = bindings ()
            Form.Let({ Recursive = recursive; Bindings = bindings }, expression kind')
        | "match" ->
            let subject = expression None
            let decisions = tree subject.Type
            Form.Match(subject, decisions, several (fun () -> branch kind'))
        | _ -> raise (FormatException(line ()))

    /// `kind` is the type of the record that has it.
    and labelled kind =
        let name = line ()
        name, expression (kind |> Option.bind (partOf (Step.Label name)))

    /// First all their names and types, because each may name the others.
    and bindings () =
        several (fun () ->
            let local, name = numbered ()
            let quantified = several variable
            let kind = kind ()
            knowing local quantified kind
            local, name, quantified, kind)
        |> List.map (fun (local, name, quantified, kind) -> {
            Local = local
            Name = name
            Quantified = quantified
            Body = expression (Some kind)
        })

    and branch kind : Branch =
        let parameters = parameters None
        { Parameters = parameters; Body = expression kind }

    /// One that has no head, because no expression can name it.
    let definition () : Definition =
        let name = name ()
        let quantified = several variable
        { Name = name; Quantified = quantified; Body = expression None }

    let withHead () : Definition =
        let name = name ()
        let head = heads[name]
        { Name = name; Quantified = head.Variables; Body = expression (Some head.Body) }

    let typeDefinition () : TypeDefinition =
        let name = name ()
        let parameters = several variable
        let case () =
            let case = known.Case(next ())
            case, several kind
        { Name = name; Parameters = parameters; Cases = several case }

    let invariant () : Invariant =
        let definition = definition ()
        let target = kind ()
        { Definition = definition; Target = target; Text = line () }

    let condition () : Condition =
        let owner = name ()
        let words = next().Split ' '
        let predicate = expression None
        let text = line ()
        {
            Function = owner
            Kind = if words[0] = "requires" then Requires else Ensures
            Number = number words[1]
            Predicate = predicate
            Text = text
            Range = range ()
        }

    let located read =
        let range = range ()
        { Range = range; Value = read () }

    let rec syntax () : Located<TypeSyntax> =
        located (fun () ->
            match next () with
            | "variable" -> TypeVariable(located line)
            | "name" -> TypeName(located (fun () -> line().Split '.' |> List.ofArray))
            | "application" ->
                let head = syntax ()
                TypeApplication(head, several syntax)
            | "function" ->
                let argument = syntax ()
                FunctionType(argument, syntax ())
            | "unit" -> UnitType
            | "tuple" -> TupleType(several syntax)
            | _ ->
                let tail = optional (fun () -> located line)
                RecordType(tail, several (fun () -> located field)))

    and field () : TypeField =
        let name = located line
        { Name = name; Type = syntax () }

    let written () : Module =
        let path = line ()
        let id = known.Home(next ())
        let annotations =
            several (fun () ->
                let name = name ()
                name, syntax ())
        let conditions = several condition
        let invariants = several invariant
        let types = several typeDefinition
        let definitions =
            several (fun () ->
                let recursive = truth ()
                recursive, several withHead)
        let exports = several line
        let externals =
            several (fun () ->
                let view = line ()
                let variables = several variable
                view, { Variables = variables; Body = kind () })
        let sites = several range
        let text = textOf path
        {
            Id = id
            Path = path
            SourceText = text
            Annotations = Map.ofList annotations
            Conditions = conditions
            Invariants = invariants
            SourceHash = SHA256.HashData(Encoding.UTF8.GetBytes text)
            Document = path
            Types = types
            Definitions = definitions
            Exports = Set.ofList exports
            Externals = Map.ofList externals
            Sites = Array.ofList sites
        }

    member _.Program() : Program =
        let contents =
            several (fun () ->
                let kind = name ()
                kind, name ())
        for name, head in
            several (fun () ->
                let name = name ()
                let variables = several variable
                name, { Variables = variables; Body = kind () }) do
            heads[name] <- head
        let modules = several written
        { Contents = Map.ofList contents; Modules = modules |> List.map (fun item -> item.Id, item) |> Map.ofList }

/// The program that this text has.
let program textOf (text: string) : Program = Reader(text.Split '\n', Known(), textOf).Program()
