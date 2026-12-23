/// Writes core as text. Two modules with the same text do the same, wherever their source was written.
module DotElm.Compiler.Core.CoreText

open System
open System.Globalization
open System.Text
open DotElm.Compiler
open DotElm.Compiler.Checking
open DotElm.Compiler.Core

let private qualified (name: GlobalName) = String.Join(".", name.Module.Name) + "." + name.Name

let rec typeText kind =
    match kind with
    | Type.Variable id -> $"'{id}"
    | Type.Named(name, []) -> qualified name
    | Type.Named(name, items) -> $"""({qualified name} {String.Join(" ", List.map typeText items)})"""
    | Type.Function(argument, result) -> $"({typeText argument} -> {typeText result})"
    | Type.Unit -> "()"
    | Type.Tuple items -> $"""({String.Join(", ", List.map typeText items)})"""
    | Type.Record(fields, tail) ->
        let rest =
            match tail with
            | Some id -> $"'{id} | "
            | None -> ""
        "{" + rest + String.Join(", ", [ for KeyValue(name, item) in fields -> $"{name}: {typeText item}" ]) + "}"
    | Type.Poison _ -> "?"

/// What a type variable is limited to.
let limit constraint' =
    match constraint' with
    | Constraint.Any -> "any"
    | Constraint.Number -> "number"
    | Constraint.Comparable -> "comparable"
    | Constraint.Appendable -> "appendable"
    | Constraint.CompAppend -> "compappend"

let private variables (quantified: TypeVariable list) =
    if quantified.IsEmpty then
        ""
    else
        let one (variable: TypeVariable) =
            let limit =
                match variable.Constraint with
                | Constraint.Any -> ""
                | other -> " " + limit other
            $"""'{variable.Id}{limit}{if variable.RecordOnly then " record" else ""}"""
        $"""<{String.Join(", ", List.map one quantified)}>"""
let private given types = if List.isEmpty types then "" else $"""<{String.Join(", ", List.map typeText types)}>"""

let constant value =
    match value with
    | Constant.Number(Integer number) -> number.ToString CultureInfo.InvariantCulture
    | Constant.Number(FloatingPoint(significand, exponent)) ->
        $"{significand.ToString CultureInfo.InvariantCulture}e{exponent.ToString CultureInfo.InvariantCulture}"
    | Constant.Bool value -> if value then "True" else "False"
    | Constant.Char rune -> Printer.characterLiteral rune
    | Constant.String text -> Printer.stringLiteral text
    | Constant.Unit -> "()"

let step value =
    match value with
    | Step.Item index -> $".{index}"
    | Step.Head -> ".head"
    | Step.Tail -> ".tail"
    | Step.Argument(constructor, index) -> $".{constructor.Name}.{index}"
    | Step.Label name -> $".{name}"
let rec private place value =
    match value with
    | Place.Subject -> "subject"
    | Place.Part(inner, part, _) -> place inner + step part
let test value =
    match value with
    | Test.Case constructor -> constructor.Name
    | Test.Nil -> "[]"
    | Test.Cons -> "::"
    | Test.Constant value -> constant value

let write (item: Module) : string =
    let out = StringBuilder()
    let line indent (text: string) = out.Append(' ', indent * 2).Append(text).Append('\n') |> ignore
    let name (local: Local) (text: string) = $"{text}_{local}"
    let names = Collections.Generic.Dictionary<Local, string>()
    let bind local text =
        names[local] <- name local text
        names[local]
    let parameters (items: Parameter list) =
        String.Join(" ", items |> List.map (fun item -> $"({bind item.Local item.Name}: {typeText item.Type})"))
    let rec tree indent value =
        match value with
        | Tree.Leaf(branch, places) ->
            line indent $"""branch {branch}{String.Join("", places |> List.map (fun item -> " " + place item))}"""
        | Tree.Switch(at, cases, otherwise) ->
            line indent $"switch {place at}"
            for value, rest in cases do
                line (indent + 1) (test value)
                tree (indent + 2) rest
            match otherwise with
            | Some rest ->
                line (indent + 1) "otherwise"
                tree (indent + 2) rest
            | None -> ()
    let rec expression indent before (expr: Expr) =
        let line = fun indent text -> line indent (if text = "" then before else before + text)
        let inner items =
            for item in items do
                expression (indent + 1) "" item
        match expr.Form with
        | Form.Constant value ->
            line
                indent
                $"""{constant value}{match value with
                                     | Constant.Number _ -> " : " + typeText expr.Type
                                     | _ -> ""}"""
        | Form.Local(local, types) -> line indent (names[local] + given types)
        | Form.Global(name, types) -> line indent (qualified name + given types)
        | Form.External(view, types) -> line indent ("external " + view + given types)
        | Form.Constructor(constructor, types) -> line indent ("constructor " + constructor.Name + given types)
        | Form.Tuple items ->
            line indent "tuple"
            inner items
        | Form.List items ->
            line indent $"list : {typeText expr.Type}"
            inner items
        | Form.Record fields ->
            line indent "record"
            for name, item in fields do
                expression (indent + 1) $"{name} = " item
        | Form.Update(target, fields) ->
            line indent "update"
            expression (indent + 1) "" target
            for name, item in fields do
                expression (indent + 1) $"{name} = " item
        | Form.Part(target, part) ->
            let rec chain (target: Expr) after =
                match target.Form with
                | Form.Part(inner, part) -> chain inner (step part + after)
                | Form.Local(local, types) -> line indent (names[local] + given types + after)
                | _ ->
                    line indent ("part " + after)
                    expression (indent + 1) "" target
            chain target (step part)
        | Form.Lambda(items, body) ->
            line indent ("function " + parameters items)
            expression (indent + 1) "" body
        | Form.Apply(head, items) ->
            line indent "apply"
            inner (head :: items)
        | Form.Negate item ->
            line indent "negate"
            inner [ item ]
        | Form.If(condition, yes, no) ->
            line indent "if"
            inner [ condition ]
            expression (indent + 1) "then " yes
            expression (indent + 1) "else " no
        | Form.Let(group, body) ->
            line indent (if group.Recursive then "let recursive" else "let")
            for binding in group.Bindings do
                bind binding.Local binding.Name |> ignore
            for binding in group.Bindings do
                expression (indent + 1) $"{names[binding.Local]}{variables binding.Quantified} = " binding.Body
            expression indent "" body
        | Form.Match(subject, decisions, branches) ->
            line indent "match"
            expression (indent + 1) "" subject
            tree (indent + 1) decisions
            branches
            |> List.iteri (fun index branch ->
                let items = parameters branch.Parameters
                expression (indent + 1) $"""{index}{if items = "" then "" else " " + items}: """ branch.Body)
    Deep.run (fun () ->
        line 0 $"""module {String.Join(".", item.Id.Name)} from {item.Id.Package}"""
        for definition in item.Types do
            line 0 $"""type {qualified definition.Name}{variables definition.Parameters}"""
            for constructor, arguments in definition.Cases do
                line 1 (String.Join(" ", constructor.Name :: List.map typeText arguments))
        for KeyValue(view, scheme) in item.Externals do
            line 0 $"external {view}{variables scheme.Variables} : {typeText scheme.Body}"
        for recursive, members in item.Definitions do
            for definition in members do
                let visible = if item.Exports.Contains definition.Name.Name then "export " else ""
                line
                    0
                    $"""{visible}{if recursive then "recursive " else ""}{definition.Name.Name}{variables definition.Quantified} : {typeText definition.Body.Type}"""
                expression 1 "" definition.Body
        out.ToString())

/// Where each site is, for reading beside the text.
let sites (item: Module) : string =
    String.Join(
        "",
        item.Sites
        |> Array.mapi (fun index range ->
            $"{index} {range.Start.Line}:{range.Start.Column}-{range.End.Line}:{range.End.Column}\n")
    )
