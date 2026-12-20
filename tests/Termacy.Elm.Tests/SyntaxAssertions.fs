module Termacy.Elm.Tests.SyntaxAssertions

open Termacy.Elm.Compiler

let private origin = { Offset = 0; Line = 0; Column = 0 }
let private nowhere = { Start = origin; End = origin }

let private clean f (node: Located<'a>) =
    { Value = f node.Value
      Range = nowhere }

let private id node = clean (fun value -> value) node

let rec private typeSyntax syntax =
    clean
        (function
        | TypeVariable name -> TypeVariable(id name)
        | TypeName name -> TypeName(id name)
        | TypeApplication(head, args) -> TypeApplication(typeSyntax head, List.map typeSyntax args)
        | FunctionType(arg, result) -> FunctionType(typeSyntax arg, typeSyntax result)
        | UnitType -> UnitType
        | TupleType items -> TupleType(List.map typeSyntax items)
        | RecordType(row, fields) ->
            RecordType(
                Option.map id row,
                fields
                |> List.map (
                    clean (fun field ->
                        { Name = id field.Name
                          Type = typeSyntax field.Type })
                )
            ))
        syntax

let rec private pattern syntax =
    clean
        (function
        | VariablePattern name -> VariablePattern(id name)
        | WildcardPattern -> WildcardPattern
        | NumberPattern value -> NumberPattern value
        | StringPattern value -> StringPattern value
        | CharacterPattern value -> CharacterPattern value
        | ConstructorPattern(name, args) -> ConstructorPattern(id name, List.map pattern args)
        | UnitPattern -> UnitPattern
        | TuplePattern items -> TuplePattern(List.map pattern items)
        | ListPattern items -> ListPattern(List.map pattern items)
        | RecordPattern fields -> RecordPattern(List.map id fields)
        | ConsPattern(head, tail) -> ConsPattern(pattern head, pattern tail)
        | AliasPattern(inner, name) -> AliasPattern(pattern inner, id name))
        syntax

let rec private expression syntax =
    clean
        (function
        | Reference name -> Reference(id name)
        | NumberLiteral value -> NumberLiteral value
        | StringLiteral value -> StringLiteral value
        | CharacterLiteral value -> CharacterLiteral value
        | UnitExpression -> UnitExpression
        | TupleExpression items -> TupleExpression(List.map expression items)
        | ListExpression items -> ListExpression(List.map expression items)
        | RecordExpression fields -> RecordExpression(List.map field fields)
        | RecordUpdate(name, fields) -> RecordUpdate(id name, List.map field fields)
        | FieldAccess(record, name) -> FieldAccess(expression record, id name)
        | Accessor name -> Accessor(id name)
        | OperatorFunction name -> OperatorFunction(id name)
        | Application(head, args) -> Application(expression head, List.map expression args)
        | OperatorChain(head, chain) ->
            OperatorChain(expression head, chain |> List.map (fun (op, arg) -> id op, expression arg))
        | Negation arg -> Negation(expression arg)
        | IfExpression(condition, yes, no) -> IfExpression(expression condition, expression yes, expression no)
        | Lambda(args, body) -> Lambda(List.map pattern args, expression body)
        | LetExpression(bindings, body) -> LetExpression(List.map declaration bindings, expression body)
        | CaseExpression(subject, branches) ->
            CaseExpression(
                expression subject,
                branches
                |> List.map (
                    clean (fun branch ->
                        { Pattern = pattern branch.Pattern
                          Body = expression branch.Body })
                )
            ))
        syntax

and private field syntax =
    clean
        (fun (field: RecordField) ->
            { Name = id field.Name
              Expression = expression field.Expression })
        syntax

and private declaration syntax =
    clean
        (function
        | ValueDeclaration(head, body) ->
            let head =
                match head with
                | Named(name, args) -> Named(id name, List.map pattern args)
                | Destructuring inner -> Destructuring(pattern inner)

            ValueDeclaration(head, expression body)
        | ConditionedValue(head, conditions, body) ->
            let head =
                match head with
                | Named(name, arguments) -> Named(id name, List.map pattern arguments)
                | Destructuring argument -> Destructuring(pattern argument)

            ConditionedValue(
                head,
                conditions
                |> List.map (
                    clean (fun condition ->
                        { Kind = condition.Kind
                          Body = expression condition.Body })
                ),
                expression body
            )
        | InvariantDeclaration(target, argument, body) ->
            InvariantDeclaration(id target, pattern argument, expression body)
        | TypeAnnotation(name, inner) -> TypeAnnotation(id name, typeSyntax inner)
        | TypeAlias(name, variables, inner) -> TypeAlias(id name, List.map id variables, typeSyntax inner)
        | CustomType(name, variables, constructors) ->
            CustomType(
                id name,
                List.map id variables,
                constructors
                |> List.map (
                    clean (fun constructor ->
                        { Name = id constructor.Name
                          Arguments = List.map typeSyntax constructor.Arguments })
                )
            )
        | PortDeclaration(name, inner) -> PortDeclaration(id name, typeSyntax inner)
        | InfixDeclaration(associativity, precedence, op, name) ->
            InfixDeclaration(associativity, precedence, id op, id name))
        syntax

let private exports =
    clean (function
        | ExposeAll -> ExposeAll
        | Explicit items ->
            Explicit(
                items
                |> List.map (
                    clean (function
                        | ExposedValue name -> ExposedValue(id name)
                        | ExposedType(name, constructors) -> ExposedType(id name, constructors)
                        | ExposedOperator name -> ExposedOperator(id name))
                )
            ))

/// Deliberately exhaustive: a new syntax case must be included in round-trip comparison.
let withoutPositions (tree: Module) =
    { Range = nowhere
      Header =
        tree.Header
        |> clean (fun header ->
            { Kind =
                match header.Kind with
                | Ordinary -> Ordinary
                | Port -> Port
                | Foreign -> Foreign
                | Effect entries ->
                    Effect(
                        entries
                        |> List.map (
                            clean (fun entry ->
                                { Name = id entry.Name
                                  Type = id entry.Type })
                        )
                    )
              Name = id header.Name
              Exposing = exports header.Exposing })
      Imports =
        tree.Imports
        |> List.map (
            clean (fun import ->
                { Name = id import.Name
                  Alias = Option.map id import.Alias
                  Exposing = Option.map exports import.Exposing })
        )
      Declarations = List.map declaration tree.Declarations
      Comments = tree.Comments |> List.map (clean (fun comment -> comment)) }
