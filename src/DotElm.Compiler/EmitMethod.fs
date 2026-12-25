/// Writes one method body without changing the order of instructions, locals or labels.
module internal DotElm.Compiler.Generate.EmitMethod

open System
open System.Collections.Generic
open System.Globalization
open System.Reflection
open System.Reflection.Emit
open DotElm
open DotElm.Compiler
open DotElm.Compiler.Checking
open DotElm.Compiler.Core
open DotElm.Compiler.Generate.Flat
open DotElm.Compiler.Generate.Library

/// The classes that functions of one to five arguments extend.
let functionClasses = [|
    typedefof<Fn<_, _>>
    typedefof<Fn2<_, _, _>>
    typedefof<Fn3<_, _, _, _>>
    typedefof<Fn4<_, _, _, _, _>>
    typedefof<Fn5<_, _, _, _, _, _>>
|]
let private applyMethods = [| 2..5 |] |> Array.map (fun count -> typeof<Apply>.GetMethod $"Call{count}")
let private giveMethods = [| 2..5 |] |> Array.map (fun count -> typeof<Apply>.GetMethod $"Give{count}")
let maximumCallArguments = functionClasses.Length
let private stackContinuations =
    typeof<Stack>.GetMethods()
    |> Array.filter (fun method -> method.Name = "Continue")
    |> Array.map (fun method -> method.GetParameters().Length - 3, method)
    |> Map.ofArray
let private delegateClasses =
    [
        typedefof<Func<_>>
        typedefof<Func<_, _>>
        typedefof<Func<_, _, _>>
        typedefof<Func<_, _, _, _>>
        typedefof<Func<_, _, _, _, _>>
    ]
    @ [ for count in 5..16 -> typeof<obj>.Assembly.GetType $"System.Func`{count + 1}" ]
    |> Array.ofList

let isRuntimeType (kind: System.Type) = typeof<obj>.GetType().IsInstanceOfType kind
// .NET has separate member lookup paths for existing classes and classes still being built.
let fieldOn (owner: System.Type) (field: FieldInfo) =
    match owner.IsGenericType, isRuntimeType owner with
    | false, _ -> field
    | true, true -> owner.GetField field.Name
    | true, false -> TypeBuilder.GetField(owner, field)
let constructorOn (owner: System.Type) (constructor: System.Reflection.ConstructorInfo) =
    match owner.IsGenericType, isRuntimeType owner with
    | false, _ -> constructor
    | true, true -> owner.GetConstructors()[0]
    | true, false -> TypeBuilder.GetConstructor(owner, constructor)
let methodOn (owner: System.Type) (method: MethodInfo) =
    match owner.IsGenericType, isRuntimeType owner with
    | false, _ -> method
    | true, true ->
        match owner.GetMethod(method.Name, method.GetParameters() |> Array.map (fun _ -> typeof<obj>)) with
        | null -> owner.GetMethod method.Name
        | found -> found
    | true, false -> TypeBuilder.GetMethod(owner, method)
let definitionOf (owner: System.Type) = if owner.IsGenericType then owner.GetGenericTypeDefinition() else owner
let at (owner: System.Type) (types: System.Type array) = if types.Length = 0 then owner else owner.MakeGenericType types
let methodAt (method: MethodInfo) (types: System.Type array) =
    if types.Length = 0 then method else method.MakeGenericMethod types

let packed (range: SourceRange) =
    let column value = int64 (min value 0xfff)
    (int64 range.Start.Line <<< 44)
    ||| (column range.Start.Column <<< 32)
    ||| (int64 range.End.Line <<< 12)
    ||| column range.End.Column
let sequencePoint (instructions: ILGenerator) document (range: SourceRange) =
    // Reflection.Emit's columns are unsigned 16-bit, even when an Elm source line is much longer.
    let first = min 65534 range.Start.Column
    let last = min 65535 range.End.Column
    let last = if range.Start.Line = range.End.Line then max (first + 1) last else last
    instructions.MarkSequencePoint(document, range.Start.Line, first, range.End.Line, last)

let private numericValue literal =
    let text =
        match literal with
        | Integer number -> string number
        | FloatingPoint(significand, exponent) -> $"{significand}e{exponent}"
    Double.Parse(text, CultureInfo.InvariantCulture)
let private unsafeAs =
    typeof<System.Runtime.CompilerServices.Unsafe>.GetMethods()
    |> Array.find (fun method -> method.Name = "As" && method.GetGenericArguments().Length = 1)

type Case = { Class: System.Type; Make: System.Reflection.ConstructorInfo; Items: FieldInfo array; Only: FieldInfo }
type RecordClass = { Class: System.Type; Make: System.Reflection.ConstructorInfo; Fields: FieldInfo array }

type References = {
    Clr: Type -> System.Type
    Method: Method -> Given -> MethodInfo
    Accessors: Dictionary<int, MethodInfo>
    Stored: Dictionary<int, FieldBuilder>
    Given: Method -> Given -> System.Type array
    Closure: Method -> struct (System.Type * ConstructorBuilder * FieldBuilder)
    Case: Constructor -> Case
    Record: string list -> RecordClass
    Label: string -> struct (System.Type * MethodInfo * MethodInfo)
    External: string -> Binding * Scheme * int array
    /// A field of the method's module for a value that is the same each time.
    Once: Code -> FieldInfo
}

type private Slot =
    | Argument of int
    | Variable of LocalBuilder

type private MatchEmission = {
    Code: Code
    Subject: Code
    Root: Slot
    Branches: (Parameter list * Code) array
    Shared: (Label * LocalBuilder list) option array
    Branch: Code -> unit
}

// The JIT follows expressions on its ordinary stack. Spill periodically rather than mirroring an unbounded Elm tree.
let private expressionSpillInterval = 24
// Small lists avoid an intermediate array; larger lists avoid a deeply nested constructor expression in the JIT.
let private maximumInlineListLength = 16

let private isNumber primitive kind =
    match kind with
    | Type.Named(name, []) -> TypeText.primitive name = Some primitive
    | _ -> false

let private placeType subject place =
    match place with
    | Place.Subject -> subject.Type
    | Place.Part(_, _, kind) -> kind

let rec private isClosed kind =
    match kind with
    | Type.Variable _
    | Type.Record _ -> false
    | Type.Named(_, kinds)
    | Type.Tuple kinds -> List.forall isClosed kinds
    | Type.Function(argument, result) -> isClosed argument && isClosed result
    | _ -> true

type Writer(item: Method, instructions: ILGenerator, source, references: References) =
    let clr = references.Clr
    let locals = Dictionary<Local, Slot>()
    let arguments = item.Captures @ item.Parameters
    let location = $"""{item.Home.Path} {String.Join(".", item.Home.Id.Name)}.{item.Owner}"""
    let mutable lastPoint = -1
    let mutable depth = 0
    let mutable isInOnce = false
    let mutable restart = Unchecked.defaultof<Label>

    do arguments |> List.iteri (fun index parameter -> locals[parameter.Local] <- Argument index)

    member private _.Mark(code: Code) =
        let range = item.Home.Sites[code.Site]
        if range.Start.Line > 0 && instructions.ILOffset <> lastPoint then
            sequencePoint instructions source range
            lastPoint <- instructions.ILOffset

    member private _.Site(code: Code) =
        instructions.Emit(OpCodes.Ldstr, location)
        instructions.Emit(OpCodes.Ldc_I8, packed item.Home.Sites[code.Site])

    member private _.Push(slot: Slot) =
        match slot with
        | Argument index -> instructions.Emit(OpCodes.Ldarg, int16 index)
        | Variable local -> instructions.Emit(OpCodes.Ldloc, local)

    member private this.GuardStack() =
        let enough = instructions.DefineLabel()
        instructions.Emit(OpCodes.Call, typeof<Stack>.GetMethod "HasRoom")
        instructions.Emit(OpCodes.Brtrue, enough)
        let kinds = [|
            for argument in arguments do
                clr argument.Type
            clr item.Result
        |]
        if arguments.Length < delegateClasses.Length then
            let definition = delegateClasses[arguments.Length]
            let kind = definition.MakeGenericType kinds
            instructions.Emit OpCodes.Ldnull
            instructions.Emit(OpCodes.Ldftn, references.Method item Map.empty)
            instructions.Emit(OpCodes.Newobj, constructorOn kind (definition.GetConstructors()[0]))
            arguments |> List.iteri (fun index _ -> instructions.Emit(OpCodes.Ldarg, int16 index))
            this.Site item.Body
            instructions.Emit(OpCodes.Call, stackContinuations[arguments.Length].MakeGenericMethod kinds)
            instructions.Emit OpCodes.Ret
        else
            this.Site item.Body
            instructions.Emit(OpCodes.Call, typeof<Faults>.GetMethod "TooDeep")
            instructions.Emit OpCodes.Throw
        instructions.MarkLabel enough

    /// Reads a part of the value on the stack.
    member private _.Step(kind: Type, part: Step) =
        match part with
        | Step.Item index ->
            let owner = clr kind
            instructions.Emit(OpCodes.Ldfld, fieldOn owner ((definitionOf owner).GetField $"Item{index}"))
        | Step.Head ->
            let owner = clr kind
            instructions.Emit(OpCodes.Ldfld, fieldOn owner (typedefof<ElmList<_>>.GetField "Head"))
        | Step.Tail ->
            let owner = clr kind
            instructions.Emit(OpCodes.Call, methodOn owner (typedefof<ElmList<_>>.GetMethod "get_Tail"))
        | Step.Argument(constructor, index) ->
            let case = references.Case constructor
            let owner = at case.Class (clr kind).GenericTypeArguments
            instructions.Emit(OpCodes.Call, unsafeAs.MakeGenericMethod owner)
            instructions.Emit(OpCodes.Ldfld, fieldOn owner case.Items[index])
        | Step.Label name ->
            match kind with
            | Type.Record(fields, None) ->
                let names = fields |> Map.toList |> List.map fst
                instructions.Emit(
                    OpCodes.Ldfld,
                    fieldOn (clr kind) (references.Record names).Fields[List.findIndex ((=) name) names]
                )
            | Type.Record(fields, Some _) ->
                let struct (contract, getter, _) = references.Label name
                let self = clr kind
                instructions.Emit(OpCodes.Box, self)
                instructions.Emit(OpCodes.Callvirt, methodOn (contract.MakeGenericType(clr fields[name], self)) getter)
            | _ -> invalidOp "only a record has labels"

    member private this.Number(code: Code, kind, literal) =
        match literal with
        | Integer number when isNumber Primitive.Int kind -> instructions.Emit(OpCodes.Ldc_I8, int64 number)
        | FloatingPoint _ when isNumber Primitive.Int kind -> invalidOp "an Int has no fraction"
        | _ when isNumber Primitive.Float kind -> instructions.Emit(OpCodes.Ldc_R8, numericValue literal)
        | Integer number when number >= IntRange.min && number <= IntRange.max ->
            instructions.Emit(OpCodes.Ldc_I8, int64 number)
            instructions.Emit(OpCodes.Ldc_R8, numericValue literal)
            instructions.Emit(OpCodes.Call, typeof<Number>.GetMethod("Literal").MakeGenericMethod(clr kind))
        | _ ->
            let description =
                match literal with
                | Integer number -> string number
                | FloatingPoint _ -> "a fraction"
            instructions.Emit(OpCodes.Ldstr, description)
            instructions.Emit(OpCodes.Ldc_R8, numericValue literal)
            this.Site code
            instructions.Emit(OpCodes.Call, typeof<Number>.GetMethod("Large").MakeGenericMethod(clr kind))

    member private _.Unit() =
        let local = instructions.DeclareLocal typeof<DotElm.Unit>
        instructions.Emit(OpCodes.Ldloc, local)

    member private this.Constant(code: Code, constant) =
        match constant with
        | Constant.Number literal -> this.Number(code, code.Type, literal)
        | Constant.Bool value -> instructions.Emit(if value then OpCodes.Ldc_I4_1 else OpCodes.Ldc_I4_0)
        | Constant.Char rune ->
            instructions.Emit(OpCodes.Ldc_I4, rune.Value)
            instructions.Emit(OpCodes.Newobj, typeof<System.Text.Rune>.GetConstructor [| typeof<int> |])
        | Constant.String text -> instructions.Emit(OpCodes.Ldstr, text)
        | Constant.Unit -> this.Unit()

    /// Leaves a value on the stack, spilling only at the same expression depths as the source traversal.
    member private this.Value(code: Code) =
        depth <- depth + 1
        this.WriteCode(false, code)
        if depth % expressionSpillInterval = 0 then
            let local = instructions.DeclareLocal(clr code.Type)
            instructions.Emit(OpCodes.Stloc, local)
            instructions.Emit(OpCodes.Ldloc, local)
        depth <- depth - 1

    member private this.Keep(code: Code) =
        let local = instructions.DeclareLocal(clr code.Type)
        this.Value code
        instructions.Emit(OpCodes.Stloc, local)
        local

    member private _.Stored(called: Method, given) =
        match references.Accessors.TryGetValue called.Id with
        | true, accessor ->
            let types = references.Given called given
            let method = if types.Length = 0 then accessor else accessor.MakeGenericMethod types
            instructions.Emit(OpCodes.Call, method)
        | _ -> instructions.Emit(OpCodes.Ldsfld, references.Stored[called.Id])

    member private this.Call(code: Code, called: Method, given, items) =
        for capture in called.Captures do
            this.Push locals[capture.Local]
        List.iter this.Value items
        this.Mark code
        instructions.Emit(OpCodes.Call, references.Method called given)

    member private this.Closure(called: Method, given) =
        let struct (owner, constructor, singleton) = references.Closure called
        let self = at owner (references.Given called given)
        if isNull singleton then
            for capture in called.Captures do
                this.Push locals[capture.Local]
            instructions.Emit(OpCodes.Newobj, constructorOn self constructor)
        else
            instructions.Emit(OpCodes.Ldsfld, fieldOn self singleton)

    member private this.Restart(items) =
        List.iter this.Value items
        for index in arguments.Length - 1 .. -1 .. item.Captures.Length do
            instructions.Emit(OpCodes.Starg, int16 index)
        instructions.Emit(OpCodes.Br, restart)

    member private this.External(code: Code, view, given, items) =
        let binding, scheme, order = references.External view
        for argument, taken in List.zip items (Flat.arguments items.Length scheme.Body) do
            this.Value argument
            match taken with
            | Type.Record(fields, None) ->
                let record = references.Record(fields |> Map.toList |> List.map fst)
                let owner = clr argument.Type
                let whole = instructions.DeclareLocal owner
                instructions.Emit(OpCodes.Stloc, whole)
                for field in record.Fields do
                    instructions.Emit(OpCodes.Ldloc, whole)
                    instructions.Emit(OpCodes.Ldfld, fieldOn owner field)
            | _ -> ()
        if binding.Placed then this.Site code
        this.Mark code
        let types = order |> Array.map (fun index -> clr (List.item index given))
        let chosen =
            match binding.WithLiteral, List.tryLast items with
            | Some literal, Some { Op = Op.Constant(Constant.Number(Integer _)) } -> literal
            | _ -> binding.Method
        let chosen =
            if item.IsMarked && Marks.isChange view then
                chosen.DeclaringType.GetMethod(chosen.Name + "Marked")
            else
                chosen
        let method = if types.Length = 0 then chosen else chosen.MakeGenericMethod types
        instructions.Emit(OpCodes.Call, method)

    member private _.CallMark(name, kind) =
        let method = typeof<Marks>.GetMethod(name: string).MakeGenericMethod [| (kind: System.Type) |]
        instructions.Emit(OpCodes.Call, method)

    /// Where any record may come, .NET has to be told that it is a value that can have a mark.
    member private _.AsPart(kind: System.Type) =
        if kind.IsGenericParameter then
            instructions.Emit(OpCodes.Box, kind)
            instructions.Emit(OpCodes.Call, unsafeAs.MakeGenericMethod [| typeof<ElmPart> |])

    member private this.PushPart slot =
        this.Push slot
        match slot with
        | Argument index -> this.AsPart(clr arguments[index].Type)
        | Variable local -> this.AsPart local.LocalType

    member private _.IsShared() = instructions.Emit(OpCodes.Ldfld, typeof<ElmPart>.GetField "Shared")

    /// Writes into the old value when nobody else has it, and else does what `copy` writes. Leaves the value.
    member private this.WriteOrCopy(old: unit -> unit, on: System.Type, fields: (FieldInfo * LocalBuilder) list, copy) =
        let isShared, isDone = instructions.DefineLabel(), instructions.DefineLabel()
        old ()
        this.IsShared()
        instructions.Emit(OpCodes.Brtrue, isShared)
        for field, local in fields do
            old ()
            instructions.Emit(OpCodes.Ldloc, local)
            instructions.Emit(OpCodes.Stfld, fieldOn on field)
        old ()
        instructions.Emit(OpCodes.Br, isDone)
        instructions.MarkLabel isShared
        copy ()
        instructions.MarkLabel isDone

    member private this.Reuse(code: Code, local, constructor, items: Code list) =
        let case = references.Case constructor
        // A type that a library has in C# may not be changed.
        if case.Items |> Array.exists _.IsInitOnly then
            this.Case(code, constructor, items)
        else
            this.WriteReuse(code, local, case, items)

    member private this.WriteReuse(code: Code, local, case: Case, items: Code list) =
        let self = at case.Class (clr code.Type).GenericTypeArguments
        let kept = items |> List.map this.Keep
        let result = instructions.DeclareLocal(clr code.Type)
        let old = instructions.DeclareLocal self
        this.Push locals[local]
        instructions.Emit(OpCodes.Call, unsafeAs.MakeGenericMethod [| self |])
        instructions.Emit(OpCodes.Stloc, old)
        let push () = instructions.Emit(OpCodes.Ldloc, old)
        this.WriteOrCopy(
            push,
            self,
            List.zip (List.ofArray case.Items) kept,
            fun () ->
                for item in kept do
                    instructions.Emit(OpCodes.Ldloc, item)
                instructions.Emit(OpCodes.Newobj, constructorOn self case.Make)
        )
        instructions.Emit(OpCodes.Stloc, result)
        instructions.Emit(OpCodes.Ldloc, result)

    member private this.Change(target: Code, fields) =
        match target.Type with
        | Type.Record(all, None) ->
            let self = clr target.Type
            let before = this.Keep target
            let kept = fields |> List.map (fun (name, value) -> name, this.Keep value)
            let names = all |> Map.toList |> List.map fst
            let record = references.Record names
            let field name = record.Fields[List.findIndex ((=) name) names]
            this.WriteOrCopy(
                (fun () -> instructions.Emit(OpCodes.Ldloc, before)),
                self,
                kept |> List.map (fun (name, local) -> field name, local),
                fun () ->
                    for name, kind in Map.toList all do
                        match List.tryFind (fst >> (=) name) kept with
                        | Some(_, local) -> instructions.Emit(OpCodes.Ldloc, local)
                        | None ->
                            instructions.Emit(OpCodes.Ldloc, before)
                            instructions.Emit(OpCodes.Ldfld, fieldOn self (field name))
                            this.CallMark("Shared", clr kind)
                    instructions.Emit(OpCodes.Newobj, constructorOn self record.Make)
            )
        // A record of which only some fields are known here is copied by itself.
        | _ ->
            let before = this.Keep target
            instructions.Emit(OpCodes.Ldloc, before)
            this.AsPart(clr target.Type)
            instructions.Emit(OpCodes.Callvirt, typeof<ElmPart>.GetMethod "ShareParts")
            this.UpdateOpen(
                clr target.Type,
                before,
                (match target.Type with
                 | Type.Record(all, _) -> all
                 | _ -> Map.empty),
                fields |> List.map (fun (name, value) -> name, this.Keep value)
            )

    member private this.Case(code: Code, constructor, items: Code list) =
        let case = references.Case constructor
        let self = at case.Class (clr code.Type).GenericTypeArguments
        if items.IsEmpty then
            instructions.Emit(OpCodes.Ldsfld, fieldOn self case.Only)
        else
            List.iter this.Value items
            instructions.Emit(OpCodes.Newobj, constructorOn self case.Make)

    member private this.Tuple(code: Code, items) =
        List.iter this.Value items
        let owner = clr code.Type
        instructions.Emit(OpCodes.Newobj, constructorOn owner ((definitionOf owner).GetConstructors()[0]))

    member private this.List(code: Code, items: Code list) =
        let owner = clr code.Type
        let definition = typedefof<ElmList<_>>
        if items.Length <= maximumInlineListLength then
            List.iter this.Value items
            instructions.Emit(OpCodes.Ldsfld, fieldOn owner (definition.GetField "Empty"))
            for _ in items do
                instructions.Emit(OpCodes.Newobj, constructorOn owner (definition.GetConstructors()[0]))
        else
            let kind = owner.GenericTypeArguments[0]
            instructions.Emit(OpCodes.Ldc_I4, items.Length)
            instructions.Emit(OpCodes.Newarr, kind)
            let array = instructions.DeclareLocal(kind.MakeArrayType())
            instructions.Emit(OpCodes.Stloc, array)
            items
            |> List.iteri (fun index argument ->
                instructions.Emit(OpCodes.Ldloc, array)
                instructions.Emit(OpCodes.Ldc_I4, index)
                this.Value argument
                instructions.Emit(OpCodes.Stelem, kind))
            instructions.Emit(OpCodes.Ldloc, array)
            instructions.Emit(OpCodes.Call, methodOn owner (definition.GetMethod "Of"))

    member private this.Record(code: Code, fields) =
        let names = fields |> List.map fst |> List.sortWith (fun left right -> String.CompareOrdinal(left, right))
        let owner = clr code.Type
        if names = List.map fst fields then
            for _, value in fields do
                this.Value value
        else
            let kept = fields |> List.map (fun (name, value) -> name, this.Keep value) |> Map.ofList
            for name in names do
                instructions.Emit(OpCodes.Ldloc, kept[name])
        instructions.Emit(OpCodes.Newobj, constructorOn owner (references.Record names).Make)

    member private _.UpdateClosed
        (self: System.Type, before: LocalBuilder, fields: Map<string, Type>, kept: (string * LocalBuilder) list)
        =
        let names = fields |> Map.toList |> List.map fst
        let record = references.Record names
        names
        |> List.iteri (fun index name ->
            match List.tryFind (fst >> (=) name) kept with
            | Some(_, local) -> instructions.Emit(OpCodes.Ldloc, local)
            | None ->
                instructions.Emit(OpCodes.Ldloc, before)
                instructions.Emit(OpCodes.Ldfld, fieldOn self record.Fields[index]))
        instructions.Emit(OpCodes.Newobj, constructorOn self record.Make)

    member private _.UpdateOpen
        (self: System.Type, before: LocalBuilder, fields: Map<string, Type>, kept: (string * LocalBuilder) list)
        =
        instructions.Emit(OpCodes.Ldloc, before)
        for name, local in kept do
            let struct (contract, _, copy) = references.Label name
            instructions.Emit(OpCodes.Box, self)
            instructions.Emit(OpCodes.Ldloc, local)
            instructions.Emit(OpCodes.Callvirt, methodOn (contract.MakeGenericType(clr fields[name], self)) copy)

    member private this.Update(target: Code, fields) =
        let self = clr target.Type
        let before = this.Keep target
        let kept = fields |> List.map (fun (name, value) -> name, this.Keep value)
        match target.Type with
        | Type.Record(all, None) -> this.UpdateClosed(self, before, all, kept)
        | Type.Record(all, Some _) -> this.UpdateOpen(self, before, all, kept)
        | _ -> invalidOp "only a record is updated"

    /// Everything new is worked out before the first of it is written, as in `{ a | x = a.y, y = a.x }`.
    member private this.Overwrite(target: Code, fields) =
        match target.Type with
        | Type.Record(all, None) ->
            let self = clr target.Type
            let before = this.Keep target
            let kept = fields |> List.map (fun (name, value) -> name, this.Keep value)
            let names = all |> Map.toList |> List.map fst
            let record = references.Record names
            for name, local in kept do
                instructions.Emit(OpCodes.Ldloc, before)
                instructions.Emit(OpCodes.Ldloc, local)
                instructions.Emit(OpCodes.Stfld, fieldOn self record.Fields[List.findIndex ((=) name) names])
            instructions.Emit(OpCodes.Ldloc, before)
        // A record of which only some fields are known here is copied by itself.
        | _ -> this.Update(target, fields)

    member private this.ApplyArguments(code: Code, kind, items: (Code * LocalBuilder option) list) =
        let now, rest = List.splitAt (min maximumCallArguments items.Length) items
        for argument, local in now do
            match local with
            | Some local -> instructions.Emit(OpCodes.Ldloc, local)
            | None -> this.Value argument
        let result = after now.Length kind
        let kinds = [|
            for argument in Flat.arguments now.Length kind do
                clr argument
            clr result
        |]
        this.Mark code
        if now.Length = 1 then
            let owner = typedefof<Fn<_, _>>.MakeGenericType kinds
            instructions.Emit(
                OpCodes.Callvirt,
                methodOn owner (typedefof<Fn<_, _>>.GetMethod(if item.IsMarked then "Give" else "Call"))
            )
        else
            let methods = if item.IsMarked then giveMethods else applyMethods
            instructions.Emit(OpCodes.Call, methods[now.Length - 2].MakeGenericMethod kinds)
        if not rest.IsEmpty then this.ApplyArguments(code, result, rest)

    member private this.Apply(code: Code, head: Code, items: Code list) =
        this.Value head
        // All arguments come before the first call, even when one call cannot take them all.
        let arguments =
            if items.Length <= maximumCallArguments then
                items |> List.map (fun argument -> argument, None)
            else
                items |> List.map (fun argument -> argument, Some(this.Keep argument))
        this.ApplyArguments(code, head.Type, arguments)

    member private this.Negate(code: Code, inner) =
        this.Value inner
        this.Site code
        this.Mark code
        instructions.Emit(OpCodes.Call, typeof<Number>.GetMethod("Negate").MakeGenericMethod(clr code.Type))

    /// Runs one of several pieces of code and goes on after them all.
    member private this.Join(tail, code: Code) =
        if tail then
            (fun branch -> this.WriteCode(true, branch)), ignore
        else
            let result = instructions.DeclareLocal(clr code.Type)
            let after = instructions.DefineLabel()
            (fun branch ->
                this.Value branch
                instructions.Emit(OpCodes.Stloc, result)
                instructions.Emit(OpCodes.Br, after)),
            (fun () ->
                instructions.MarkLabel after
                instructions.Emit(OpCodes.Ldloc, result))

    member private this.If(tail, code: Code, condition, whenTrue, whenFalse) =
        this.Value condition
        let branch, finish = this.Join(tail, code)
        // A chain of these is flat, however long.
        let rec branches whenTrue (whenFalse: Code) =
            let other = instructions.DefineLabel()
            instructions.Emit(OpCodes.Brfalse, other)
            branch whenTrue
            instructions.MarkLabel other
            match whenFalse.Op with
            | Op.If(condition, whenTrue, whenFalse) ->
                this.Value condition
                branches whenTrue whenFalse
            | _ -> branch whenFalse
        branches whenTrue whenFalse
        finish ()

    member private _.SharedBranches(tree, branches: (Parameter list * Code) array) =
        let leads = Array.zeroCreate<int> branches.Length
        let rec count tree =
            match tree with
            | Tree.Leaf(index, _) -> leads[index] <- leads[index] + 1
            | Tree.Switch(_, cases, otherwise) ->
                List.iter (snd >> count) cases
                Option.iter count otherwise
        count tree
        branches
        |> Array.mapi (fun index (parameters, _) ->
            if leads[index] < 2 then
                None
            else
                Some(
                    instructions.DefineLabel(),
                    [ for parameter in parameters -> instructions.DeclareLocal(clr parameter.Type) ]
                ))

    /// Reads a place only when no test above it has already done so.
    member private this.Find(state: MatchEmission, known: Map<Place, Slot>, place) =
        match Map.tryFind place known, place with
        | Some slot, _ -> slot, known
        | None, Place.Part(inner, part, kind) ->
            let slot, known = this.Find(state, known, inner)
            this.Push slot
            this.Step(placeType state.Subject inner, part)
            let local = instructions.DeclareLocal(clr kind)
            instructions.Emit(OpCodes.Stloc, local)
            Variable local, known.Add(place, Variable local)
        | None, Place.Subject -> state.Root, known

    /// A part of a value with a mark gets one too, and so does what is further in.
    member private this.Inherit(state: MatchEmission, known: Map<Place, Slot>, parameters, places, slots) =
        let rec around place =
            match place with
            | Place.Part(whole, _, _) -> whole :: around whole
            | Place.Subject -> []
        for parameter: Parameter, place, slot in List.zip3 parameters places slots do
            if item.Inheriting.Contains parameter.Local && place <> Place.Subject then
                let isShared, isDone = instructions.DefineLabel(), instructions.DefineLabel()
                for whole in around place do
                    // A list has no mark, so what was in one always gets its own.
                    if Marks.isMarkable (placeType state.Subject whole) then
                        this.PushPart(if whole = Place.Subject then state.Root else known[whole])
                        this.IsShared()
                        instructions.Emit(OpCodes.Brtrue, isShared)
                    else
                        instructions.Emit(OpCodes.Br, isShared)
                instructions.Emit(OpCodes.Br, isDone)
                instructions.MarkLabel isShared
                this.Push slot
                this.CallMark("Shared", clr parameter.Type)
                instructions.Emit OpCodes.Pop
                instructions.MarkLabel isDone

    member private this.Leaf(state: MatchEmission, known, index, places) =
        let parameters, body = state.Branches[index]
        let slots, known =
            ((([]: Slot list), known), places)
            ||> List.fold (fun (slots, known) place ->
                let slot, known = this.Find(state, known, place)
                slot :: slots, known)
        let slots = List.rev slots
        if not item.Inheriting.IsEmpty then this.Inherit(state, known, parameters, places, slots)
        match state.Shared[index] with
        | None ->
            List.iter2
                (fun (parameter: Parameter) slot ->
                    match slot with
                    | Variable local -> local.SetLocalSymInfo parameter.Name
                    | Argument _ -> ()
                    locals[parameter.Local] <- slot)
                parameters
                slots
            state.Branch body
        | Some(label, targets) ->
            List.iter2
                (fun (target: LocalBuilder) slot ->
                    this.Push slot
                    instructions.Emit(OpCodes.Stloc, target))
                targets
                slots
            instructions.Emit(OpCodes.Br, label)

    member private this.TagSwitch(state: MatchEmission, known, slot, tested, fallback) =
        let labels =
            tested
            |> List.map (fun (test, tree) ->
                (match test with
                 | Test.Case constructor -> constructor.Index
                 | _ -> -1),
                instructions.DefineLabel(),
                tree)
        let rest = instructions.DefineLabel()
        this.Push slot
        instructions.Emit(OpCodes.Ldfld, typeof<ElmUnion>.GetField "Tag")
        let table = Array.create ((labels |> List.map (fun (tag, _, _) -> tag) |> List.max) + 1) rest
        for tag, label, _ in labels do
            table[tag] <- label
        instructions.Emit(OpCodes.Switch, table)
        instructions.MarkLabel rest
        this.Decide(state, known, fallback)
        for _, label, tree in labels do
            instructions.MarkLabel label
            this.Decide(state, known, tree)

    member private this.ConstantTest(code: Code, kind, constant, next: Label) =
        match constant with
        | Constant.Bool value -> instructions.Emit((if value then OpCodes.Brfalse else OpCodes.Brtrue), next)
        | Constant.String text ->
            instructions.Emit(OpCodes.Ldstr, text)
            instructions.Emit(OpCodes.Call, typeof<string>.GetMethod("Equals", [| typeof<string>; typeof<string> |]))
            instructions.Emit(OpCodes.Brfalse, next)
        | Constant.Char rune ->
            instructions.Emit(OpCodes.Ldc_I4, rune.Value)
            instructions.Emit(OpCodes.Newobj, typeof<System.Text.Rune>.GetConstructor [| typeof<int> |])
            instructions.Emit(OpCodes.Call, typeof<System.Text.Rune>.GetMethod "op_Equality")
            instructions.Emit(OpCodes.Brfalse, next)
        | Constant.Number literal when isNumber Primitive.Int kind || isNumber Primitive.Float kind ->
            this.Number(code, kind, literal)
            instructions.Emit(OpCodes.Bne_Un, next)
        | Constant.Number(Integer whole) ->
            instructions.Emit(OpCodes.Ldc_I8, int64 whole)
            instructions.Emit(OpCodes.Ldc_R8, numericValue (Integer whole))
            instructions.Emit(OpCodes.Call, typeof<Number>.GetMethod("Is").MakeGenericMethod(clr kind))
            instructions.Emit(OpCodes.Brfalse, next)
        | Constant.Number(FloatingPoint _)
        | Constant.Unit -> invalidOp "not something a pattern can hold"

    member private this.Test(code: Code, kind, test, next: Label) =
        match test with
        | Test.Case constructor ->
            instructions.Emit(OpCodes.Ldfld, typeof<ElmUnion>.GetField "Tag")
            instructions.Emit(OpCodes.Ldc_I4, constructor.Index)
            instructions.Emit(OpCodes.Bne_Un, next)
        | Test.Nil
        | Test.Cons ->
            instructions.Emit(OpCodes.Call, methodOn (clr kind) (typedefof<ElmList<_>>.GetMethod "get_Tail"))
            instructions.Emit((if test.IsNil then OpCodes.Brtrue else OpCodes.Brfalse), next)
        | Test.Constant constant -> this.ConstantTest(code, kind, constant, next)

    member private this.Decide(state: MatchEmission, known, tree) =
        match tree with
        | Tree.Leaf(index, places) -> this.Leaf(state, known, index, places)
        | Tree.Switch(place, cases, otherwise) ->
            let slot, known = this.Find(state, known, place)
            let kind = placeType state.Subject place
            // Without a default, the last case needs no test.
            let tested, fallback =
                match otherwise with
                | Some tree -> cases, tree
                | None -> List.take (cases.Length - 1) cases, snd (List.last cases)
            match tested with
            | (Test.Case _, _) :: _ :: _ :: _ -> this.TagSwitch(state, known, slot, tested, fallback)
            | _ ->
                for test, tree in tested do
                    let next = instructions.DefineLabel()
                    this.Push slot
                    this.Test(state.Code, kind, test, next)
                    this.Decide(state, known, tree)
                    instructions.MarkLabel next
                this.Decide(state, known, fallback)

    member private _.WriteShared(state: MatchEmission) =
        state.Branches
        |> Array.iteri (fun index (parameters, body) ->
            match state.Shared[index] with
            | Some(label, targets) ->
                instructions.MarkLabel label
                List.iter2
                    (fun (parameter: Parameter) (target: LocalBuilder) ->
                        target.SetLocalSymInfo parameter.Name
                        locals[parameter.Local] <- Variable target)
                    parameters
                    targets
                state.Branch body
            | None -> ())

    member private this.Match(tail, code: Code, subject: Code, tree, branches) =
        let root =
            match subject.Op with
            | Op.Local local -> locals[local]
            | _ -> Variable(this.Keep subject)
        let branch, finish = this.Join(tail, code)
        let branches = Array.ofList branches
        let state = {
            Code = code
            Subject = subject
            Root = root
            Branches = branches
            Shared = this.SharedBranches(tree, branches)
            Branch = branch
        }
        this.Decide(state, Map.empty, tree)
        this.WriteShared state
        finish ()

    /// Makes a value the first time that the program gets here. Two threads may both make it, and either one will do.
    member private this.Once(code: Code) =
        let field = references.Once code
        let ready = instructions.DefineLabel()
        instructions.Emit(OpCodes.Ldsfld, field)
        instructions.Emit OpCodes.Dup
        instructions.Emit(OpCodes.Brtrue, ready)
        instructions.Emit OpCodes.Pop
        isInOnce <- true
        this.WriteNew code
        isInOnce <- false
        instructions.Emit OpCodes.Dup
        instructions.Emit(OpCodes.Stsfld, field)
        instructions.MarkLabel ready

    member private this.WriteValue(code: Code) =
        let isWorthKeeping =
            match code.Op with
            | Op.Case(_, _ :: _)
            | Op.List(_ :: _) -> not isInOnce && not item.IsValue && Marks.isFixed code && isClosed code.Type
            // every other form: it makes nothing that could be kept.
            | _ -> false
        if isWorthKeeping then this.Once code else this.WriteNew code

    member private this.WriteNew(code: Code) =
        match code.Op with
        | Op.Constant constant -> this.Constant(code, constant)
        | Op.Local local -> this.Push locals[local]
        | Op.Value(called, given) -> this.Stored(called, given)
        | Op.Call(called, given, items) -> this.Call(code, called, given, items)
        | Op.Closure(called, given) -> this.Closure(called, given)
        | Op.External(view, given, items) -> this.External(code, view, given, items)
        | Op.Case(constructor, items) -> this.Case(code, constructor, items)
        | Op.Tuple items -> this.Tuple(code, items)
        | Op.List items -> this.List(code, items)
        | Op.Record fields -> this.Record(code, fields)
        | Op.Update(target, fields) -> this.Update(target, fields)
        | Op.Overwrite(target, fields) -> this.Overwrite(target, fields)
        | Op.Change(target, fields) -> this.Change(target, fields)
        | Op.Reuse(local, constructor, items) -> this.Reuse(code, local, constructor, items)
        | Op.Shared value ->
            this.Value value
            this.CallMark("Shared", clr value.Type)
        | Op.SharedIf(local, value) ->
            this.Value value
            this.PushPart locals[local]
            this.IsShared()
            this.CallMark("SharedIf", clr value.Type)
        | Op.Sharing(captures, value) ->
            for capture in captures do
                this.Push locals[capture.Local]
                this.CallMark("Shared", clr capture.Type)
                instructions.Emit OpCodes.Pop
            this.Value value
        | Op.Part(target, part) ->
            this.Value target
            this.Step(target.Type, part)
        | Op.Apply(head, items) -> this.Apply(code, head, items)
        | Op.Negate inner -> this.Negate(code, inner)
        | Op.Again _
        | Op.If _
        | Op.Let _
        | Op.Match _ -> invalidOp "control flow does not write a single value"

    member private this.WriteCode(tail, code: Code) =
        this.Mark code
        match code.Op with
        | Op.Again items -> this.Restart items
        | Op.If(condition, whenTrue, whenFalse) -> this.If(tail, code, condition, whenTrue, whenFalse)
        | Op.Let(parameter, value, body) ->
            let local = this.Keep value
            local.SetLocalSymInfo parameter.Name
            locals[parameter.Local] <- Variable local
            this.WriteCode(tail, body)
        | Op.Match(subject, tree, branches) -> this.Match(tail, code, subject, tree, branches)
        | Op.Constant _
        | Op.Local _
        | Op.Value _
        | Op.Call _
        | Op.Closure _
        | Op.External _
        | Op.Case _
        | Op.Tuple _
        | Op.List _
        | Op.Record _
        | Op.Update _
        | Op.Overwrite _
        | Op.Change _
        | Op.Reuse _
        | Op.Shared _
        | Op.SharedIf _
        | Op.Sharing _
        | Op.Part _
        | Op.Apply _
        | Op.Negate _ ->
            this.WriteValue code
            if tail then instructions.Emit OpCodes.Ret

    member this.Write() =
        if item.Guarded then this.GuardStack()
        restart <- instructions.DefineLabel()
        instructions.MarkLabel restart
        this.WriteCode(true, item.Body)
