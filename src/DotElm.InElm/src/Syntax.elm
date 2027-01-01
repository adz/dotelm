module Syntax exposing (..)

{-| What the parser makes of a source text.
-}


{-| Offset, line and column of the start, then of the end.
-}
type Range
    = Range Int Int Int Int Int Int


type Located a
    = At Range a


type alias Name =
    Located String


type alias QualifiedName =
    Located (List String)


type TypeSyntax
    = TypeVariable Name
    | TypeName QualifiedName
    | TypeApplication (Located TypeSyntax) (List (Located TypeSyntax))
    | FunctionType (Located TypeSyntax) (Located TypeSyntax)
    | UnitType
    | TupleType (List (Located TypeSyntax))
    | RecordType (Maybe Name) (List (Located TypeField))


type TypeField
    = TypeField Name (Located TypeSyntax)


{-| A number is kept as it was written, because an Int can be too small for it.
-}
type Pattern
    = VariablePattern Name
    | WildcardPattern
    | NumberPattern String
    | StringPattern String
    | CharacterPattern String
    | ConstructorPattern QualifiedName (List (Located Pattern))
    | UnitPattern
    | TuplePattern (List (Located Pattern))
    | ListPattern (List (Located Pattern))
    | RecordPattern (List Name)
    | ConsPattern (Located Pattern) (Located Pattern)
    | AliasPattern (Located Pattern) Name


type Expression
    = Reference QualifiedName
    | NumberLiteral String
    | StringLiteral String
    | TextWith (List (Located Expression))
    | CharacterLiteral String
    | UnitExpression
    | TupleExpression (List (Located Expression))
    | ListExpression (List (Located Expression))
    | RecordExpression (List (Located RecordField))
    | RecordUpdate Name (List (Located RecordField))
    | FieldAccess (Located Expression) Name
    | Accessor Name
    | OperatorFunction Name
    | Application (Located Expression) (List (Located Expression))
    | OperatorChain (Located Expression) (List Operation)
    | Negation (Located Expression)
    | IfExpression (Located Expression) (Located Expression) (Located Expression)
    | Lambda (List (Located Pattern)) (Located Expression)
    | LetExpression (List (Located Declaration)) (Located Expression)
    | CaseExpression (Located Expression) (List (Located CaseBranch))
    | DoExpression (List (Located DoStep)) (Located Expression)


type Operation
    = Operation Name (Located Expression)


type RecordField
    = RecordField Name (Located Expression)


{-| A step before the last one. The last gives the value of the whole.
-}
type DoStep
    = NamedStep (Located Pattern) (Located Expression)
    | PlainStep (Located Expression)
    | LetStep (List (Located Declaration))


type CaseBranch
    = CaseBranch (Located Pattern) (Located Expression)


type BindingHead
    = Named Name (List (Located Pattern))
    | Destructuring (Located Pattern)


type Declaration
    = ValueDeclaration BindingHead (Located Expression)
    | ConditionedValue BindingHead (List (Located Condition)) (Located Expression)
    | ForeignValue Name (List (Located ForeignLine))
    | InvariantDeclaration Name (Located Pattern) (Located Expression)
    | Deriving Name (List Name)
    | TypeAnnotation Name (Located TypeSyntax)
    | TypeAlias Name (List Name) (Located TypeSyntax)
    | CustomType Name (List Name) (List (Located Constructor))
    | PortDeclaration Name (Located TypeSyntax)
    | InfixDeclaration Associativity Int Name Name


type ForeignLine
    = PureClaim (Maybe String)
    | DotnetMember DotnetKind QualifiedName
    | NativeMember QualifiedName


{-| A method or a property, or an object that is made.
-}
type DotnetKind
    = Member
    | New


type ForeignImport
    = DotnetImport QualifiedName Name
    | NativeImport String Name


type ConditionKind
    = Requires
    | Ensures


{-| `Needs` has the names of the effects that a definition can have. `Returns` and `Naming` give names for the rules:
the first to the result or its parts, the second to anything, as a `let`.
-}
type Condition
    = Condition ConditionKind (Located Expression)
    | Needs (List Name)
    | Returns (Located Pattern)
    | Naming (List (Located Declaration))


type Constructor
    = Constructor Name (List (Located TypeSyntax))


type Associativity
    = LeftFirst
    | RightFirst
    | NoneFirst


type Exposed
    = ExposedValue Name
    | ExposedType Name Bool
    | ExposedOperator Name


type Exposing
    = ExposeAll
    | Explicit (List (Located Exposed))


type ModuleKind
    = Ordinary
    | Port
    | Foreign
    | Effect (List (Located ManagerEntry))


type ManagerEntry
    = ManagerEntry Name Name


type Header
    = Header ModuleKind QualifiedName (Located Exposing)


type Import
    = Import QualifiedName (Maybe Name) (Maybe (Located Exposing))
