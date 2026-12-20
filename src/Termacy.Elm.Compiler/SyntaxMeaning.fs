/// The syntax distinctions a formatter must preserve, excluding layout and Elm's permitted import/exposing normalisation.
module Termacy.Elm.Compiler.SyntaxMeaning

open System

let private nowhere =
    { Start = { Offset = 0; Line = 0; Column = 0 }
      End = { Offset = 0; Line = 0; Column = 0 } }

let private clean transform (syntax: Located<'a>) =
    { Value = transform syntax.Value
      Range = nowhere }

let private name syntax = clean id syntax

let private number =
    function
    | Integer value -> Integer value
    | FloatingPoint(significand, exponent) ->
        let rec strip significand exponent =
            if significand = 0I || significand % 10I <> 0I then
                FloatingPoint(significand, exponent)
            else
                strip (significand / 10I) (exponent + 1I)

        strip significand exponent

let rec private kind syntax =
    clean
        (function
        | TypeVariable variable -> TypeVariable(name variable)
        | TypeName target -> TypeName(name target)
        | TypeApplication(head, arguments) -> TypeApplication(kind head, List.map kind arguments)
        | FunctionType(argument, result) -> FunctionType(kind argument, kind result)
        | UnitType -> UnitType
        | TupleType items -> TupleType(List.map kind items)
        | RecordType(extension, fields) ->
            RecordType(
                Option.map name extension,
                fields
                |> List.map (
                    clean (fun field ->
                        { Name = name field.Name
                          Type = kind field.Type })
                )
            ))
        syntax

let rec private pattern syntax =
    clean
        (function
        | VariablePattern variable -> VariablePattern(name variable)
        | WildcardPattern -> WildcardPattern
        | NumberPattern value -> NumberPattern(number value)
        | StringPattern value -> StringPattern value
        | CharacterPattern value -> CharacterPattern value
        | ConstructorPattern(constructor, arguments) -> ConstructorPattern(name constructor, List.map pattern arguments)
        | UnitPattern -> UnitPattern
        | TuplePattern items -> TuplePattern(List.map pattern items)
        | ListPattern items -> ListPattern(List.map pattern items)
        | RecordPattern fields -> RecordPattern(List.map name fields)
        | ConsPattern(head, tail) -> ConsPattern(pattern head, pattern tail)
        | AliasPattern(inner, alias) -> AliasPattern(pattern inner, name alias))
        syntax

let private binding =
    function
    | Named(identifier, arguments) -> Named(name identifier, List.map pattern arguments)
    | Destructuring inner -> Destructuring(pattern inner)

let rec private expression syntax =
    clean
        (function
        | Reference target -> Reference(name target)
        | NumberLiteral value -> NumberLiteral(number value)
        | StringLiteral value -> StringLiteral value
        | CharacterLiteral value -> CharacterLiteral value
        | UnitExpression -> UnitExpression
        | TupleExpression items -> TupleExpression(List.map expression items)
        | ListExpression items -> ListExpression(List.map expression items)
        | RecordExpression fields -> RecordExpression(List.map field fields)
        | RecordUpdate(target, fields) -> RecordUpdate(name target, List.map field fields)
        | FieldAccess(target, label) -> FieldAccess(expression target, name label)
        | Accessor label -> Accessor(name label)
        | OperatorFunction operator -> OperatorFunction(name operator)
        | Application(head, arguments) -> Application(expression head, List.map expression arguments)
        | OperatorChain(head, rest) ->
            OperatorChain(
                expression head,
                rest
                |> List.map (fun (operator, argument) -> name operator, expression argument)
            )
        | Negation inner -> Negation(expression inner)
        | IfExpression(condition, whenTrue, whenFalse) ->
            IfExpression(expression condition, expression whenTrue, expression whenFalse)
        | Lambda(arguments, body) -> Lambda(List.map pattern arguments, expression body)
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
            { Name = name field.Name
              Expression = expression field.Expression })
        syntax

and private declaration syntax =
    clean
        (function
        | ValueDeclaration(head, body) -> ValueDeclaration(binding head, expression body)
        | ConditionedValue(head, conditions, body) ->
            ConditionedValue(
                binding head,
                conditions
                |> List.map (
                    clean (fun condition ->
                        { Kind = condition.Kind
                          Body = expression condition.Body })
                ),
                expression body
            )
        | InvariantDeclaration(target, argument, body) ->
            InvariantDeclaration(name target, pattern argument, expression body)
        | TypeAnnotation(identifier, annotation) -> TypeAnnotation(name identifier, kind annotation)
        | TypeAlias(identifier, variables, body) -> TypeAlias(name identifier, List.map name variables, kind body)
        | CustomType(identifier, variables, constructors) ->
            CustomType(
                name identifier,
                List.map name variables,
                constructors
                |> List.map (
                    clean (fun constructor ->
                        { Name = name constructor.Name
                          Arguments = List.map kind constructor.Arguments })
                )
            )
        | PortDeclaration(identifier, annotation) -> PortDeclaration(name identifier, kind annotation)
        | InfixDeclaration(associativity, precedence, operator, target) ->
            InfixDeclaration(associativity, precedence, name operator, name target))
        syntax

let private exposedKey =
    function
    | ExposedValue identifier -> "v:" + identifier.Value
    | ExposedType(identifier, constructors) -> "t:" + identifier.Value + (if constructors then "(..)" else "")
    | ExposedOperator operator -> "o:" + operator.Value

let private exposed syntax =
    clean
        (function
        | ExposedValue identifier -> ExposedValue(name identifier)
        | ExposedType(identifier, constructors) -> ExposedType(name identifier, constructors)
        | ExposedOperator operator -> ExposedOperator(name operator))
        syntax

let private exposing syntax =
    clean
        (function
        | ExposeAll -> ExposeAll
        | Explicit items -> Explicit(items |> List.map exposed |> List.sortBy (fun item -> exposedKey item.Value)))
        syntax

let private imports (items: Located<Import> list) =
    items
    |> List.groupBy (fun item -> item.Value.Name.Value)
    |> List.sortBy fst
    |> List.map (fun (_, group) ->
        let exposures = group |> List.choose _.Value.Exposing

        let exposedItems =
            exposures
            |> List.collect (fun exposure ->
                match exposure.Value with
                | Explicit items -> List.map exposed items
                | ExposeAll -> [])
            |> List.distinctBy (fun item -> exposedKey item.Value)
            |> List.sortBy (fun item -> exposedKey item.Value)

        let selection =
            if exposures |> List.exists (fun exposure -> exposure.Value = ExposeAll) then
                Some { Value = ExposeAll; Range = nowhere }
            elif exposedItems.IsEmpty then
                None
            else
                Some
                    { Value = Explicit exposedItems
                      Range = nowhere }

        { Value =
            { Name = name group.Head.Value.Name
              Alias = group |> List.tryPick _.Value.Alias |> Option.map name
              Exposing = selection }
          Range = nowhere })

let private tree (source: Module) =
    { Range = nowhere
      Header =
        source.Header
        |> clean (fun header ->
            { Kind =
                match header.Kind with
                | Effect entries ->
                    Effect(
                        entries
                        |> List.map (
                            clean (fun entry ->
                                { Name = name entry.Name
                                  Type = name entry.Type })
                        )
                    )
                | other -> other
              Name = name header.Name
              Exposing = exposing header.Exposing })
      Imports = imports source.Imports
      Declarations = List.map declaration source.Declarations
      Comments = [] }

let private documentation (text: string) (source: Module) =
    source.Comments
    |> List.choose (fun comment ->
        if comment.Value.Kind <> DocumentationComment then
            None
        else
            let owner =
                source.Declarations
                |> List.tryFindIndex (fun declaration ->
                    declaration.Range.Start.Offset >= comment.Range.End.Offset
                    && String.IsNullOrWhiteSpace(
                        text.Substring(
                            comment.Range.End.Offset,
                            declaration.Range.Start.Offset - comment.Range.End.Offset
                        )
                    ))

            let identity =
                owner
                |> Option.map (fun index ->
                    match source.Declarations[index].Value with
                    | ValueDeclaration(Named(identifier, _), _)
                    | ConditionedValue(Named(identifier, _), _, _)
                    | TypeAnnotation(identifier, _)
                    | PortDeclaration(identifier, _) -> "value:" + identifier.Value
                    | TypeAlias(identifier, _, _)
                    | CustomType(identifier, _, _) -> "type:" + identifier.Value
                    | InfixDeclaration(_, _, operator, _) -> "operator:" + operator.Value
                    | InvariantDeclaration _
                    | ValueDeclaration _
                    | ConditionedValue _ -> "declaration:" + string index)

            Some identity)

/// Documentation may change layout, but never which definition it belongs to. Other comments retain the existing formatter guarantees.
let equivalent (beforeText: string) (before: Module) (afterText: string) (after: Module) =
    let kinds source =
        source.Comments |> List.map _.Value.Kind

    let lines source =
        source.Comments
        |> List.choose (fun comment ->
            if comment.Value.Kind = LineComment then
                Some(comment.Value.Text.TrimEnd())
            else
                None)

    tree before = tree after
    && kinds before = kinds after
    && lines before = lines after
    && documentation beforeText before = documentation afterText after
