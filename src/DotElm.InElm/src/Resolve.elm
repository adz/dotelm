module Resolve exposing (ResolvedModule, resolve)

{-| Gives every name in a module one meaning, groups operators, and orders definitions by what they depend on.
-}

import Checked exposing (..)
import Context exposing (Context)
import Definitions
import Dict exposing (Dict)
import Exports exposing (Exports)
import ForeignCases
import ForeignSyntax
import Imports exposing (Imported)
import Lookup
import Parsing
import Reports exposing (Diagnostic, Related, Reports, declares, report)
import ResolveTypes exposing (Declared)
import Resolved exposing (Group, Operator)
import RuleNames
import Scope
import Set exposing (Set)
import Syntax
    exposing
        ( Condition(..)
        , ConditionKind
        , Declaration(..)
        , Exposed(..)
        , Exposing(..)
        , Expression
        , Header(..)
        , Located(..)
        , ModuleKind(..)
        , Name
        , Pattern
        , Range(..)
        , TypeSyntax(..)
        )


{-| `statics` has the constructors of the module's types, what the library catalog adds, ports and foreign values.
`origins` says where the module declares something, each with its key. `handed` has the functions of .NET. Errors are in
the order of the source.
-}
type alias ResolvedModule =
    { surface : Surface
    , exports : Exports
    , types : Dict String TypeInfo
    , operators : Dict String Operator
    , statics : Dict String ValueInfo
    , origins : List ( OriginKey, Related )
    , groups : List (Group ())
    , needs : Dict String ( Range, List Name )
    , imported : Imported
    , isForeign : Bool
    , handed : Dict String ForeignCases.Handed
    , mentions : List Mention
    , hidden : Dict String (List String)
    , errors : List Diagnostic
    }


{-| Resolves what was parsed. A text without a header that can be read has nothing to resolve.
-}
resolve : Context -> Parsing.Report -> Maybe ResolvedModule
resolve context tree =
    tree.header |> Maybe.map (resolveModule context tree)


resolveModule : Context -> Parsing.Report -> Located Header -> ResolvedModule
resolveModule context tree header =
    let
        inline =
            ForeignSyntax.bindings tree.declarations

        declarations =
            if List.isEmpty inline then
                withInvariants tree.declarations

            else
                withInvariants (ForeignSyntax.replace tree.declarations)

        imported =
            Reports.from context.path context.problems
                |> ForeignSyntax.reportProblems context.allowForeign tree.foreignImports inline
                |> invariantsOfOpenTypes header tree.declarations
                |> Imports.read context tree.imports

        ( declared, afterTypes ) =
            imported.reports
                |> ResolveTypes.declare context.home declarations (Lookup.importedType context imported)
                |> invariantsOfFunctions tree.declarations

        ( handed, ( statics, afterHeader ) ) =
            ( declared.constructors
                |> Dict.map (\_ ( info, _ ) -> info)
                |> (\constructors -> Dict.union constructors context.added)
            , afterTypes |> declaredNames context header declarations
            )
                |> Exports.headerAndPorts context declared header declarations
                |> (\before -> List.foldl (Exports.addInline context declared) ( Dict.empty, before ) inline)

        env =
            { context = context
            , imported = imported
            , declared = declared
            , statics = statics
            , shown = Definitions.shownIn context
            , conditions = conditionsOf tree.declarations
            , declarations = declarations
            , isForeign = isForeign header
            , within = []
            }

        ( ( groups, scope ), state ) =
            Definitions.start afterHeader |> Definitions.resolve env (ForeignCases.handOver handed declarations)

        ( exports, last ) =
            Definitions.gathered state
                |> Exports.select context
                    declared
                    statics
                    scope
                    state.place.operators
                    header
    in
    { surface = surfaceOf context.home header declarations
    , exports = exports
    , types = declared.types
    , operators = state.place.operators
    , statics = statics
    , origins = originsOf context declared declarations
    , groups = groups
    , needs = needsOf tree.declarations
    , imported = imported
    , isForeign = env.isForeign
    , handed = handed
    , mentions = last.mentions |> List.reverse |> List.filter (isWritten inline)
    , hidden = declared.constructors |> Dict.keys |> List.filterMap (hiddenBy imported) |> Dict.fromList
    , errors = Reports.arranged last
    }


{-| The imported cases that can't be meant by their bare name, as a type here has a case with it. Each is written as
this module can write it.
-}
hiddenBy : Imported -> String -> Maybe ( String, List String )
hiddenBy imported name =
    let
        written candidate =
            imported.qualifiers
                |> Dict.filter (\_ home -> home == (Scope.nameOf candidate).home)
                |> Dict.keys
                |> List.head
                |> Maybe.map (\qualifier -> qualifier ++ "." ++ name)
    in
    case imported.values |> Scope.unqualified name |> List.filterMap written of
        [] ->
            Nothing

        others ->
            Just ( name, others )


{-| A line for .NET stands for a call with names that the source does not have there.
-}
isWritten : List ForeignSyntax.Binding -> Mention -> Bool
isWritten inline mention =
    inline
        |> List.concatMap .lines
        |> List.all (\(At range _) -> range /= mention.range)


isForeign : Located Header -> Bool
isForeign (At _ (Header kind _ _)) =
    kind == Foreign



-- CONDITIONS AND INVARIANTS


{-| The conditions of definitions by where their bodies start.
-}
conditionsOf : List (Located Declaration) -> Dict Int (List ( Range, ConditionKind, Located Expression ))
conditionsOf declarations =
    let
        one (At _ declaration) =
            case declaration of
                ConditionedValue _ conditions (At (Range offset _ _ _ _ _) _) ->
                    Just ( offset, RuleNames.around conditions )

                _ ->
                    Nothing
    in
    declarations |> List.filterMap one |> Dict.fromList


{-| What definitions say that they need, by their names. Several lines are read as one.
-}
needsOf : List (Located Declaration) -> Dict String ( Range, List Name )
needsOf declarations =
    let
        listed (At range condition) =
            case condition of
                Needs names ->
                    Just ( range, names )

                _ ->
                    Nothing

        one (At _ declaration) =
            case declaration of
                ConditionedValue (Syntax.Named (At _ name) _) conditions _ ->
                    case conditions |> List.filterMap listed of
                        (( range, _ ) :: _) as lines ->
                            Just ( name, ( range, lines |> List.concatMap Tuple.second ) )

                        [] ->
                            Nothing

                _ ->
                    Nothing
    in
    declarations |> List.filterMap one |> Dict.fromList


{-| An invariant becomes a function from its type to a Bool, with a name that no source can write.
-}
withInvariants : List (Located Declaration) -> List (Located Declaration)
withInvariants declarations =
    let
        step ((At range declaration) as whole) ( numbers, made ) =
            case declaration of
                ConditionedValue head _ body ->
                    ( numbers, At range (ValueDeclaration head body) :: made )

                InvariantDeclaration ((At _ text) as target) argument body ->
                    let
                        number =
                            1 + (numbers |> Dict.get text |> Maybe.withDefault 0)

                        name =
                            At range
                                (if isAlias text declarations then
                                    ResolveTypes.aliasRule text number

                                 else
                                    String.concat [ "$invariant/", text, ".invariant", String.fromInt number ]
                                )

                        kind =
                            invariantType range target (parametersOf text declarations)
                    in
                    ( Dict.insert text number numbers
                    , At range (ValueDeclaration (Syntax.Named name [ argument ]) body)
                        :: At range (TypeAnnotation name kind)
                        :: made
                    )

                _ ->
                    ( numbers, whole :: made )
    in
    declarations |> List.foldl step ( Dict.empty, [] ) |> Tuple.second |> List.reverse


invariantType : Range -> Name -> List Name -> Located TypeSyntax
invariantType range (At place text) parameters =
    let
        plain =
            At range (TypeName (At place [ text ]))

        target =
            if List.isEmpty parameters then
                plain

            else
                At range (TypeApplication plain (parameters |> List.map (\name -> At range (TypeVariable name))))
    in
    At range (FunctionType target (At range (TypeName (At place [ "Basics", "Bool" ]))))


isAlias : String -> List (Located Declaration) -> Bool
isAlias text declarations =
    let
        named (At _ declaration) =
            case declaration of
                TypeAlias (At _ name) _ _ ->
                    name == text

                _ ->
                    False
    in
    List.any named declarations


parametersOf : String -> List (Located Declaration) -> List Name
parametersOf text declarations =
    let
        one (At _ declaration) =
            case declaration of
                CustomType (At _ name) parameters _ ->
                    if name == text then
                        Just parameters

                    else
                        Nothing

                _ ->
                    Nothing
    in
    declarations |> List.filterMap one |> List.head |> Maybe.withDefault []


{-| Reports invariants on types whose constructors others can use.
-}
invariantsOfOpenTypes : Located Header -> List (Located Declaration) -> Reports -> Reports
invariantsOfOpenTypes ((At _ (Header _ _ (At _ exposing_))) as header) declarations reports =
    let
        isExposed text =
            case exposing_ of
                ExposeAll ->
                    True

                Explicit items ->
                    items |> List.any (\(At _ item) -> opens text item)

        step (At range declaration) now =
            case declaration of
                InvariantDeclaration (At _ text) _ _ ->
                    if (isExposed text && not (isAlias text declarations)) || isForeign header then
                        now
                            |> report "R018"
                                range
                                "invariant on an opaque custom type declared in this module"
                                "exported constructors or foreign type"
                                []
                            |> Tuple.second

                    else
                        now

                _ ->
                    now
    in
    declarations |> List.foldl step reports


{-| Reports invariants on names of functions. What a function does can't be looked at.
-}
invariantsOfFunctions : List (Located Declaration) -> ( Declared, Reports ) -> ( Declared, Reports )
invariantsOfFunctions declarations ( declared, reports ) =
    let
        step (At range declaration) now =
            case declaration of
                InvariantDeclaration (At _ text) _ _ ->
                    case declared.types |> Dict.get text |> Maybe.map .shape of
                        Just (Alias (Function _ _)) ->
                            now
                                |> report "R018" range "invariant on a type of values" "the type of a function" []
                                |> Tuple.second

                        _ ->
                            now

                _ ->
                    now
    in
    ( declared, declarations |> List.foldl step reports )


opens : String -> Exposed -> Bool
opens text item =
    case item of
        ExposedType (At _ name) constructors ->
            constructors && name == text

        _ ->
            False



-- NAMES THAT DEFINITIONS DO NOT COVER


declaredNames : Context -> Located Header -> List (Located Declaration) -> Reports -> Reports
declaredNames context ((At _ (Header _ (At range _) _)) as header) declarations reports =
    let
        global ((At _ text) as name) key =
            declares name (Global (key { home = context.home, name = text }))

        step (At _ declaration) now =
            case declaration of
                TypeAlias name _ _ ->
                    now |> global name TypeKey

                CustomType name _ cases ->
                    cases
                        |> List.foldl (\(At _ (Syntax.Constructor one _)) -> global one ValueKey)
                            (now |> global name TypeKey)

                PortDeclaration name _ ->
                    now |> global name ValueKey

                TypeAnnotation name _ ->
                    if isForeign header then
                        now |> global name ValueKey

                    else
                        now

                -- Any other definition has been told as a mistake.
                ValueDeclaration (Syntax.Named name []) _ ->
                    if isForeign header then
                        now |> global name ValueKey

                    else
                        now

                InfixDeclaration _ _ name _ ->
                    now |> global name OperatorKey

                _ ->
                    now
    in
    declarations |> List.foldl step (reports |> declares (At range "") (Home context.home))


originsOf : Context -> Declared -> List (Located Declaration) -> List ( OriginKey, Related )
originsOf context declared declarations =
    let
        place (At range text) message key =
            let
                origin =
                    key { home = context.home, name = text }
            in
            ( origin, { path = context.path, range = range, message = message, origin = Just origin } )

        value name =
            place name "Value declared here." ValueKey

        one (At _ declaration) =
            case declaration of
                ValueDeclaration (Syntax.Named name _) _ ->
                    [ value name ]

                PortDeclaration name _ ->
                    [ value name ]

                TypeAnnotation name _ ->
                    [ value name ]

                TypeAlias name _ _ ->
                    [ place name "Type declared here." TypeKey ]

                CustomType name _ cases ->
                    place name "Type declared here." TypeKey
                        :: List.map (\(At _ (Syntax.Constructor constructor _)) -> value constructor) cases

                InfixDeclaration _ _ name _ ->
                    [ place name "Operator declared here." OperatorKey ]

                _ ->
                    []

        records ( info, name ) =
            case info.kind of
                RecordConstructor _ ->
                    Just (value name)

                _ ->
                    Nothing

        found =
            List.concatMap one (List.reverse declarations)
                ++ List.filterMap records (Dict.values declared.constructors)
    in
    found
        |> List.foldl keepOrigin { values = Dict.empty, types = Dict.empty, operators = Dict.empty }
        |> (\all -> Dict.values all.values ++ Dict.values all.types ++ Dict.values all.operators)


type alias Origins =
    { values : Dict String ( OriginKey, Related )
    , types : Dict String ( OriginKey, Related )
    , operators : Dict String ( OriginKey, Related )
    }


{-| The last of several with one name counts.
-}
keepOrigin : ( OriginKey, Related ) -> Origins -> Origins
keepOrigin (( key, _ ) as origin) all =
    case key of
        ValueKey name ->
            { all | values = Dict.insert name.name origin all.values }

        TypeKey name ->
            { all | types = Dict.insert name.name origin all.types }

        OperatorKey name ->
            { all | operators = Dict.insert name.name origin all.operators }



-- WHAT IMPORTERS MAY SEE


{-| The names a module offers, found without resolving any of them, so that its importers can tell a name that is
missing from one that is only unusable because this module has errors.
-}
surfaceOf : ModuleId -> Located Header -> List (Located Declaration) -> Surface
surfaceOf home ((At _ (Header _ _ (At _ exposing_))) as header) declarations =
    let
        shown matches =
            case exposing_ of
                ExposeAll ->
                    True

                Explicit items ->
                    items |> List.any (\(At _ item) -> matches item)

        only (At _ text) item =
            if shown item then
                [ text ]

            else
                []

        values (At _ declaration) =
            case declaration of
                ValueDeclaration (Syntax.Named name _) _ ->
                    only name (isValue name)

                ConditionedValue (Syntax.Named name _) _ _ ->
                    only name (isValue name)

                PortDeclaration name _ ->
                    only name (isValue name)

                TypeAnnotation name _ ->
                    if isForeign header then
                        only name (isValue name)

                    else
                        []

                TypeAlias name _ (At _ (RecordType Nothing _)) ->
                    only name (isType name)

                CustomType (At _ text) _ cases ->
                    if shown (opens text) then
                        cases |> List.map (\(At _ (Syntax.Constructor (At _ constructor) _)) -> constructor)

                    else
                        []

                _ ->
                    []

        types (At _ declaration) =
            case declaration of
                TypeAlias name parameters _ ->
                    only name (isType name) |> List.map (\text -> ( text, List.length parameters ))

                CustomType name parameters _ ->
                    only name (isType name) |> List.map (\text -> ( text, List.length parameters ))

                _ ->
                    []

        operators (At _ declaration) =
            case declaration of
                InfixDeclaration _ _ name _ ->
                    only name (isOperator name)

                _ ->
                    []
    in
    { home = home
    , values = declarations |> List.concatMap values |> Set.fromList
    , types = declarations |> List.concatMap types |> Dict.fromList
    , operators = declarations |> List.concatMap operators |> Set.fromList
    }


isValue : Name -> Exposed -> Bool
isValue (At _ text) item =
    case item of
        ExposedValue (At _ name) ->
            name == text

        _ ->
            False


isType : Name -> Exposed -> Bool
isType (At _ text) item =
    case item of
        ExposedType (At _ name) _ ->
            name == text

        _ ->
            False


isOperator : Name -> Exposed -> Bool
isOperator (At _ text) item =
    case item of
        ExposedOperator (At _ name) ->
            name == text

        _ ->
            False
