namespace Termacy.Elm.Compiler

open System
open System.Globalization

/// A deliberately simple test printer. It knows only the typed syntax, not tokens
/// or original layout. Parentheses make it independent of operator precedence.
module Printer =
    let private pad n = String(' ', n)
    let private join separator values = String.concat separator values
    let private parens text = "(" + text + ")"
    let private qualified (name: QualifiedName) = join "." name.Value

    let private numeric =
        function
        | Integer value -> value.ToString(CultureInfo.InvariantCulture)
        | FloatingPoint(significand, exponent) ->
            significand.ToString(CultureInfo.InvariantCulture)
            + "e"
            + exponent.ToString(CultureInfo.InvariantCulture)

    let private escaped (text: string) =
        text
        |> Seq.map (function
            | '\\' -> "\\\\"
            | '"' -> "\\\""
            | '\'' -> "\\'"
            | '\n' -> "\\n"
            | '\r' -> "\\r"
            | '\t' -> "\\t"
            | c when Char.IsControl c -> "\\u{" + (int c).ToString("X4", CultureInfo.InvariantCulture) + "}"
            | c -> string c)
        |> String.concat ""

    /// A string literal exactly as Elm source writes it.
    let stringLiteral (text: string) = "\"" + escaped text + "\""
    /// A character literal exactly as Elm source writes it.
    let characterLiteral (value: Text.Rune) = "'" + escaped (value.ToString()) + "'"

    let rec private typeText (syntax: Located<TypeSyntax>) =
        match syntax.Value with
        | TypeVariable id -> id.Value
        | TypeName id -> qualified id
        | TypeApplication(head, arguments) -> parens (join " " (typeText head :: List.map typeText arguments))
        | FunctionType(argument, result) -> parens (typeText argument + " -> " + typeText result)
        | UnitType -> "()"
        | TupleType items -> parens (items |> List.map typeText |> join ", ")
        | RecordType(extension, fields) ->
            let prefix =
                extension |> Option.map (fun id -> id.Value + " | ") |> Option.defaultValue ""

            "{ "
            + prefix
            + (fields
               |> List.map (fun field -> field.Value.Name.Value + " : " + typeText field.Value.Type)
               |> join ", ")
            + " }"

    let rec private patternText (pattern: Located<Pattern>) =
        match pattern.Value with
        | VariablePattern id -> id.Value
        | WildcardPattern -> "_"
        | NumberPattern value -> numeric value
        | StringPattern value -> stringLiteral value
        | CharacterPattern value -> characterLiteral value
        | ConstructorPattern(id, []) -> qualified id
        | ConstructorPattern(id, arguments) -> parens (join " " (qualified id :: List.map patternText arguments))
        | UnitPattern -> "()"
        | TuplePattern items -> parens (items |> List.map patternText |> join ", ")
        | ListPattern items -> "[" + (items |> List.map patternText |> join ", ") + "]"
        | RecordPattern fields -> "{ " + (fields |> List.map (fun id -> id.Value) |> join ", ") + " }"
        | ConsPattern(head, tail) -> parens (patternText head + " :: " + patternText tail)
        | AliasPattern(pattern, id) -> parens (patternText pattern + " as " + id.Value)

    let rec private expressionText indent (expression: Located<Expression>) =
        let expr = expressionText indent

        match expression.Value with
        | Reference id -> qualified id
        | NumberLiteral value -> numeric value
        | StringLiteral value -> stringLiteral value
        | CharacterLiteral value -> characterLiteral value
        | UnitExpression -> "()"
        | TupleExpression items -> parens (items |> List.map expr |> join ", ")
        | ListExpression items -> "[" + (items |> List.map expr |> join ", ") + "]"
        | RecordExpression fields -> "{ " + recordFields indent fields + " }"
        | RecordUpdate(id, fields) -> "{ " + id.Value + " | " + recordFields indent fields + " }"
        | FieldAccess(record, field) -> parens (expr record) + "." + field.Value
        | Accessor field -> "." + field.Value
        | OperatorFunction op -> parens op.Value
        | Application(head, arguments) -> parens (join " " (expr head :: List.map expr arguments))
        | OperatorChain(first, rest) ->
            parens (
                expr first
                + (rest
                   |> List.map (fun (op, value) -> " " + op.Value + " " + expr value)
                   |> join "")
            )
        | Negation value -> "(-" + parens (expr value) + ")"
        | IfExpression _ -> conditionalText indent expression
        | Lambda(arguments, body) ->
            parens ("\\" + (arguments |> List.map patternText |> join " ") + " -> " + expr body)
        | LetExpression(declarations, body) ->
            "(\n"
            + pad indent
            + "let\n"
            + (declarations |> List.map (declarationText (indent + 4)) |> join "\n")
            + "\n"
            + pad indent
            + "in\n"
            + pad (indent + 4)
            + expressionText (indent + 4) body
            + "\n"
            + pad indent
            + ")"
        | CaseExpression(subject, branches) ->
            "(case "
            + expr subject
            + " of\n"
            + (branches
               |> List.map (fun branch ->
                   pad (indent + 4)
                   + patternText branch.Value.Pattern
                   + " ->\n"
                   + pad (indent + 8)
                   + expressionText (indent + 8) branch.Value.Body)
               |> join "\n")
            + "\n"
            + pad indent
            + ")"

    and private conditionalText indent (expression: Located<Expression>) =
        let text = Text.StringBuilder("(")
        let mutable remaining = expression
        let mutable running = true

        while running do
            match remaining.Value with
            | IfExpression(condition, yes, no) ->
                text
                    .Append("if ")
                    .Append(expressionText indent condition)
                    .Append(" then ")
                    .Append(expressionText indent yes)
                    .Append(" else ")
                |> ignore

                remaining <- no
            | _ ->
                text.Append(expressionText indent remaining).Append(')') |> ignore
                running <- false

        text.ToString()

    and private recordFields indent (fields: Located<RecordField> list) =
        fields
        |> List.map (fun field -> field.Value.Name.Value + " = " + expressionText indent field.Value.Expression)
        |> join ", "

    and private declarationText indent (declaration: Located<Declaration>) =
        let value =
            match declaration.Value with
            | ValueDeclaration(head, body) ->
                let head =
                    match head with
                    | Named(id, arguments) -> join " " (id.Value :: List.map patternText arguments)
                    | Destructuring pattern -> patternText pattern

                head + " =\n" + pad (indent + 4) + expressionText (indent + 4) body
            | ConditionedValue(head, conditions, body) ->
                let head =
                    match head with
                    | Named(name, arguments) -> join " " (name.Value :: List.map patternText arguments)
                    | Destructuring argument -> patternText argument

                head
                + " =\n"
                + (conditions
                   |> List.map (fun condition ->
                       pad (indent + 4)
                       + (if condition.Value.Kind = Requires then
                              "requires "
                          else
                              "ensures ")
                       + expressionText (indent + 4) condition.Value.Body)
                   |> join "\n")
                + "\n"
                + pad (indent + 4)
                + expressionText (indent + 4) body
            | InvariantDeclaration(_, argument, body) ->
                "invariant " + patternText argument + " -> " + expressionText indent body
            | TypeAnnotation(id, syntax) -> id.Value + " : " + typeText syntax
            | TypeAlias(id, variables, syntax) ->
                "type alias "
                + join " " (id.Value :: List.map (fun id -> id.Value) variables)
                + " = "
                + typeText syntax
            | CustomType(id, variables, []) -> "type " + join " " (id.Value :: List.map (fun id -> id.Value) variables)
            | CustomType(id, variables, constructors) ->
                "type "
                + join " " (id.Value :: List.map (fun id -> id.Value) variables)
                + " = "
                + (constructors
                   |> List.map (fun constructor ->
                       join " " (constructor.Value.Name.Value :: List.map typeText constructor.Value.Arguments))
                   |> join " | ")
            | PortDeclaration(id, syntax) -> "port " + id.Value + " : " + typeText syntax
            | InfixDeclaration(associativity, precedence, op, id) ->
                let associativity =
                    match associativity with
                    | Left -> "left"
                    | Right -> "right"
                    | Non -> "non"

                $"infix {associativity} {precedence} ({op.Value}) = {id.Value}"

        pad indent + value

    let private exposing (syntax: Located<Exposing>) =
        "exposing ("
        + (match syntax.Value with
           | ExposeAll -> ".."
           | Explicit items ->
               items
               |> List.map (fun item ->
                   match item.Value with
                   | ExposedValue id -> id.Value
                   | ExposedType(id, constructors) -> id.Value + (if constructors then "(..)" else "")
                   | ExposedOperator op -> parens op.Value)
               |> join ", ")
        + ")"

    let printModule (tree: Module) =
        let header = tree.Header.Value

        let prefix, suffix =
            match header.Kind with
            | Ordinary -> "module ", ""
            | Port -> "port module ", ""
            | Foreign -> "foreign module ", ""
            | Effect entries ->
                "effect module ",
                " where { "
                + (entries
                   |> List.map (fun entry -> entry.Value.Name.Value + " = " + entry.Value.Type.Value)
                   |> join ", ")
                + " }"

        let imports =
            tree.Imports
            |> List.map (fun import ->
                "import "
                + qualified import.Value.Name
                + (import.Value.Alias
                   |> Option.map (fun id -> " as " + id.Value)
                   |> Option.defaultValue "")
                + (import.Value.Exposing
                   |> Option.map (fun syntax -> " " + exposing syntax)
                   |> Option.defaultValue ""))
        // Comment positions remain available to real formatters; the test printer
        // puts comments before the header so they cannot interfere with layout.
        let comments = tree.Comments |> List.map (fun comment -> comment.Value.Text)

        join
            "\n\n"
            (comments
             @ [ prefix + qualified header.Name + suffix + " " + exposing header.Exposing ]
             @ imports
             @ List.map (declarationText 0) tree.Declarations)
        + "\n"
