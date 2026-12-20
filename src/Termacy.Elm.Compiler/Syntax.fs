namespace Termacy.Elm.Compiler

/// Columns count Unicode code points from one; offsets count UTF-16 code units. There are several of these for every
/// word of source, so they are kept inside what they belong to and not as objects of their own.
[<Struct>]
type Position = { Offset: int; Line: int; Column: int }

[<Struct>]
type SourceRange = { Start: Position; End: Position }

type Located<'a> = { Value: 'a; Range: SourceRange }
type Identifier = Located<string>
type QualifiedName = Located<string list>

type CommentKind =
    | LineComment
    | BlockComment
    | DocumentationComment

type Comment = { Kind: CommentKind; Text: string }

/// Exact decimal values avoid imposing the target's numeric limits during parsing.
/// A floating value is significand * 10^exponent, with its floating kind preserved.
type NumericLiteral =
    | Integer of bigint
    | FloatingPoint of significand: bigint * exponent: bigint

type TypeSyntax =
    | TypeVariable of Identifier
    | TypeName of QualifiedName
    | TypeApplication of Located<TypeSyntax> * Located<TypeSyntax> list
    | FunctionType of Located<TypeSyntax> * Located<TypeSyntax>
    | UnitType
    | TupleType of Located<TypeSyntax> list
    | RecordType of Identifier option * Located<TypeField> list

and TypeField =
    { Name: Identifier
      Type: Located<TypeSyntax> }

type Pattern =
    | VariablePattern of Identifier
    | WildcardPattern
    | NumberPattern of NumericLiteral
    | StringPattern of string
    | CharacterPattern of System.Text.Rune
    | ConstructorPattern of QualifiedName * Located<Pattern> list
    | UnitPattern
    | TuplePattern of Located<Pattern> list
    | ListPattern of Located<Pattern> list
    | RecordPattern of Identifier list
    | ConsPattern of Located<Pattern> * Located<Pattern>
    | AliasPattern of Located<Pattern> * Identifier

type ConditionKind =
    | Requires
    | Ensures

type Expression =
    | Reference of QualifiedName
    | NumberLiteral of NumericLiteral
    | StringLiteral of string
    | CharacterLiteral of System.Text.Rune
    | UnitExpression
    | TupleExpression of Located<Expression> list
    | ListExpression of Located<Expression> list
    | RecordExpression of Located<RecordField> list
    | RecordUpdate of Identifier * Located<RecordField> list
    | FieldAccess of Located<Expression> * Identifier
    | Accessor of Identifier
    | OperatorFunction of Identifier
    | Application of Located<Expression> * Located<Expression> list
    | OperatorChain of Located<Expression> * (Identifier * Located<Expression>) list
    | Negation of Located<Expression>
    | IfExpression of Located<Expression> * Located<Expression> * Located<Expression>
    | Lambda of Located<Pattern> list * Located<Expression>
    | LetExpression of Located<Declaration> list * Located<Expression>
    | CaseExpression of Located<Expression> * Located<CaseBranch> list

and RecordField =
    { Name: Identifier
      Expression: Located<Expression> }

and CaseBranch =
    { Pattern: Located<Pattern>
      Body: Located<Expression> }

and BindingHead =
    | Named of Identifier * Located<Pattern> list
    | Destructuring of Located<Pattern>

and Declaration =
    | ValueDeclaration of BindingHead * Located<Expression>
    | ConditionedValue of BindingHead * Located<Condition> list * Located<Expression>
    | InvariantDeclaration of Identifier * Located<Pattern> * Located<Expression>
    | TypeAnnotation of Identifier * Located<TypeSyntax>
    | TypeAlias of Identifier * Identifier list * Located<TypeSyntax>
    /// In a foreign module it has no constructors.
    | CustomType of Identifier * Identifier list * Located<Constructor> list
    | PortDeclaration of Identifier * Located<TypeSyntax>
    | InfixDeclaration of Associativity * int * Identifier * Identifier

and Condition =
    { Kind: ConditionKind
      Body: Located<Expression> }

and Constructor =
    { Name: Identifier
      Arguments: Located<TypeSyntax> list }

and Associativity =
    | Left
    | Right
    | Non

type Exposed =
    | ExposedValue of Identifier
    | ExposedType of Identifier * openConstructors: bool
    | ExposedOperator of Identifier

type Exposing =
    | ExposeAll
    | Explicit of Located<Exposed> list

type ModuleKind =
    | Ordinary
    | Port
    | Foreign
    | Effect of Located<ManagerEntry> list

and ManagerEntry = { Name: Identifier; Type: Identifier }

type ModuleHeader =
    { Kind: ModuleKind
      Name: QualifiedName
      Exposing: Located<Exposing> }

type Import =
    { Name: QualifiedName
      Alias: Identifier option
      Exposing: Located<Exposing> option }

type Module =
    { Range: SourceRange
      Header: Located<ModuleHeader>
      Imports: Located<Import> list
      Declarations: Located<Declaration> list
      Comments: Located<Comment> list }

type Error =
    { Range: SourceRange
      Expected: string
      Found: string
      Hint: string }

    override this.ToString() =
        $"{this.Range.Start.Line}:{this.Range.Start.Column}: expected {this.Expected}; found {this.Found}. {this.Hint}"

/// What a syntax error hides from later stages. `ErrorIndex` refers to the report's `Errors`.
type ParseDamage =
    { Range: SourceRange
      ErrorIndex: int
      Values: Set<string>
      Types: Set<string>
      Operators: Set<string>
      UnknownBindings: bool
      Imports: bool }

type ParseReport =
    { Tree: Module option
      Errors: Error list
      Damage: ParseDamage list }
