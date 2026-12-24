/// Short numbers that stand for code: two pieces of code have the same one only if they say the same. Where something
/// is written, and how its names and type variables happen to be numbered, makes no difference.
module DotElm.Compiler.Core.Fingerprints

open System
open System.Collections.Generic
open System.IO
open System.Security.Cryptography
open System.Text
open DotElm.Compiler
open DotElm.Compiler.Checking
open DotElm.Compiler.Core

type Fingerprint = UInt128

/// Writes code so that nothing else is written the same: each kind has its number, and each text and list its length.
type Writer() =
    let bytes = new MemoryStream()
    let out = new BinaryWriter(bytes, Encoding.UTF8)
    let numbered = Dictionary<struct (bool * int), int>()
    /// The numbers of local names and type variables, counted from the first that is met.
    let position isType id =
        match numbered.TryGetValue(struct (isType, id)) with
        | true, known -> known
        | _ ->
            numbered[struct (isType, id)] <- numbered.Count
            numbered.Count - 1
    member _.Number(value: int) = out.Write value
    member _.Text(value: string) = out.Write value
    member _.Flag(value: bool) = out.Write value
    member _.Fingerprint(value: Fingerprint) = out.Write(value.ToString "x32")
    member this.Many (write: 'a -> unit) (items: 'a list) =
        this.Number items.Length
        List.iter write items
    member this.Name(name: GlobalName) =
        this.Text name.Module.Package
        this.Many this.Text name.Module.Name
        this.Text name.Name
    member this.Local(local: Local) = this.Number(position false local)

    member this.Type(kind: Type) =
        match kind with
        | Type.Variable id ->
            this.Number 0
            this.Number(position true id)
        | Type.Named(name, items) ->
            this.Number 1
            this.Name name
            this.Many this.Type items
        | Type.Function(argument, result) ->
            this.Number 2
            this.Type argument
            this.Type result
        | Type.Unit -> this.Number 3
        | Type.Tuple items ->
            this.Number 4
            this.Many this.Type items
        | Type.Record(fields, tail) ->
            this.Number 5
            fields
            |> Map.toList
            |> this.Many(fun (name, item) ->
                this.Text name
                this.Type item)
            this.Many (position true >> this.Number) (Option.toList tail)
        | Type.Poison ids ->
            this.Number 6
            this.Many this.Text ids

    member this.Quantified(variables: TypeVariable list) =
        variables
        |> this.Many(fun variable ->
            this.Number(position true variable.Id)
            this.Flag variable.RecordOnly
            this.Number(
                match variable.Constraint with
                | Constraint.Any -> 0
                | Constraint.Number -> 1
                | Constraint.Comparable -> 2
                | Constraint.Appendable -> 3
                | Constraint.CompAppend -> 4
            ))

    member this.Constructor(it: Constructor) =
        this.Name it.Type
        this.Number it.Index
        this.Text it.Name
        this.Number it.Arity

    member this.Constant(value: Constant) =
        match value with
        | Constant.Number(Integer number) ->
            this.Number 0
            this.Text(number.ToString Globalization.CultureInfo.InvariantCulture)
        | Constant.Number(FloatingPoint(significand, exponent)) ->
            this.Number 1
            this.Text(significand.ToString Globalization.CultureInfo.InvariantCulture)
            this.Text(exponent.ToString Globalization.CultureInfo.InvariantCulture)
        | Constant.Bool value ->
            this.Number 2
            this.Flag value
        | Constant.Char rune ->
            this.Number 3
            this.Number rune.Value
        | Constant.String text ->
            // A text may hold half of a surrogate pair, which UTF-8 cannot tell from another.
            this.Number 4
            this.Number text.Length
            for char in text do
                out.Write(uint16 char)
        | Constant.Unit -> this.Number 5

    member this.Step(step: Step) =
        match step with
        | Step.Item index ->
            this.Number 0
            this.Number index
        | Step.Head -> this.Number 1
        | Step.Tail -> this.Number 2
        | Step.Argument(constructor, index) ->
            this.Number 3
            this.Constructor constructor
            this.Number index
        | Step.Label name ->
            this.Number 4
            this.Text name

    member this.Place(place: Place) =
        match place with
        | Place.Subject -> this.Number 0
        | Place.Part(inner, step, kind) ->
            this.Number 1
            this.Place inner
            this.Step step
            this.Type kind

    member private this.Test(test: Test) =
        match test with
        | Test.Case constructor ->
            this.Number 0
            this.Constructor constructor
        | Test.Nil -> this.Number 1
        | Test.Cons -> this.Number 2
        | Test.Constant value ->
            this.Number 3
            this.Constant value

    member private this.Tree(tree: Tree) =
        match tree with
        | Tree.Leaf(branch, places) ->
            this.Number 0
            this.Number branch
            this.Many this.Place places
        | Tree.Switch(place, cases, otherwise) ->
            this.Number 1
            this.Place place
            cases
            |> this.Many(fun (test, rest) ->
                this.Test test
                this.Tree rest)
            this.Many this.Tree (Option.toList otherwise)

    member this.Parameter(it: Parameter) =
        this.Local it.Local
        this.Text it.Name
        this.Type it.Type

    /// What a form has besides the expressions it is made of.
    member private this.Head(form: Form) =
        let kind number = this.Number number
        match form with
        | Form.Constant value ->
            kind 0
            this.Constant value
        | Form.Local(local, types) ->
            kind 1
            this.Local local
            this.Many this.Type types
        | Form.Global(name, types) ->
            kind 2
            this.Name name
            this.Many this.Type types
        | Form.External(view, types) ->
            kind 3
            this.Text view
            this.Many this.Type types
        | Form.Constructor(constructor, types) ->
            kind 4
            this.Constructor constructor
            this.Many this.Type types
        | Form.Tuple _ -> kind 5
        | Form.List _ -> kind 6
        | Form.Record fields ->
            kind 7
            this.Many (fst >> this.Text) fields
        | Form.Update(_, fields) ->
            kind 8
            this.Many (fst >> this.Text) fields
        | Form.Part(_, step) ->
            kind 9
            this.Step step
        | Form.Lambda(parameters, _) ->
            kind 10
            this.Many this.Parameter parameters
        | Form.Apply _ -> kind 11
        | Form.Negate _ -> kind 12
        | Form.If _ -> kind 13
        | Form.Let(group, _) ->
            kind 14
            this.Flag group.Recursive
            group.Bindings
            |> this.Many(fun binding ->
                this.Local binding.Local
                this.Text binding.Name
                this.Quantified binding.Quantified)
        | Form.Match(_, tree, branches) ->
            kind 15
            this.Tree tree
            branches |> this.Many(fun branch -> this.Many this.Parameter branch.Parameters)

    member this.Expression(item: Expr) =
        this.Type item.Type
        this.Head item.Form
        this.Many this.Expression (Exprs.children item.Form)

    member this.TypeDefinition(it: TypeDefinition) =
        this.Name it.Name
        this.Quantified it.Parameters
        it.Cases
        |> this.Many(fun (constructor, items) ->
            this.Constructor constructor
            this.Many this.Type items)

    member _.Finish() : Fingerprint =
        out.Flush()
        let hash = SHA256.HashData(ReadOnlySpan(bytes.GetBuffer(), 0, int bytes.Length))
        Buffers.Binary.BinaryPrimitives.ReadUInt128BigEndian(ReadOnlySpan hash)

let make (write: Writer -> unit) : Fingerprint =
    let writer = Writer()
    write writer
    writer.Finish()

let ofExpression (item: Expr) = make (fun writer -> writer.Expression item)

let ofDefinition (definition: Definition) =
    make (fun writer ->
        writer.Name definition.Name
        writer.Quantified definition.Quantified
        writer.Expression definition.Body)
