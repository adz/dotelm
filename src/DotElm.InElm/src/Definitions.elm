module Definitions exposing (Env, State, gathered, resolve, shownIn, start)

{-| Gives every name inside definitions its meaning, groups operators, and orders definitions by what they depend on.
-}

import Array exposing (Array)
import Checked
    exposing
        ( Dependency(..)
        , Meaning
        , Mention
        , ModuleId
        , OriginKey(..)
        , Type
        , ValueInfo
        , ValueKind(..)
        , distinct
        , each
        )
import Context exposing (Context, damaged)
import Dict exposing (Dict)
import ForeignSyntax
import Graph
import Imports exposing (Imported)
import Lookup exposing (Answer(..))
import Reports exposing (Reports, report)
import ResolveTypes exposing (Declared)
import Resolved exposing (Binder, Binding(..), Expr(..), Group(..), Pattern(..), PatternForm, Reference(..))
import RuleNames
import RuleWords
import Scope
import Syntax
    exposing
        ( Associativity(..)
        , BindingHead(..)
        , CaseBranch(..)
        , Condition(..)
        , ConditionKind(..)
        , Declaration(..)
        , DoStep(..)
        , Expression(..)
        , Located(..)
        , Name
        , Operation(..)
        , QualifiedName
        , Range(..)
        , RecordField(..)
        , TypeSyntax
        )


{-| What stays the same for a whole module. `statics` has constructors, ports and what the library catalog adds.
`conditions` has those of a definition by where its body starts.
-}
type alias Env =
    { context : Context
    , imported : Imported
    , declared : Declared
    , statics : Dict String ValueInfo
    , shown : Resolved.Shown
    , conditions : Dict Int (List ( Range, ConditionKind, Located Expression ))
    , declarations : List (Located Declaration)
    , isForeign : Bool
    , within : List String
    }


{-| The functions that write a value in a text. They are those of elm/core, whatever this module calls `String`.
-}
shownIn : Context -> Resolved.Shown
shownIn context =
    let
        { home } =
            context.language.string

        values =
            case Dict.get ( home.package, home.name ) context.dependencies of
                Just (Ready interface) ->
                    interface.values

                _ ->
                    Dict.empty

        function name =
            values |> Dict.get name |> Maybe.map Global |> Maybe.withDefault (Broken [])
    in
    { int = function "fromInt", float = function "fromFloat", char = function "fromChar", join = function "append" }


{-| A reference made while reading a definition. A delayed one is only needed once some function is called.
-}
type alias Use =
    { target : Int, delayed : Bool }


{-| `node` and `binding` are the next numbers. The mentions are kept here and not in the reports, because nearly every
name adds one.
-}
type alias State =
    { node : Int, binding : Int, uses : List Use, mentions : List Mention, reports : Reports, place : Place }


{-| `depth` counts the functions around a place. `body` is where the body of the top-level definition starts. `mistake`
is a condition keyword found inside a body: the operator chain around it becomes this one error, instead of also
reporting the type mistakes that follow from the parse.
-}
type alias Place =
    { depth : Int
    , top : String
    , body : Int
    , inRequires : Bool
    , mistake : Maybe String
    , operators : Dict String Resolved.Operator
    }


type alias Local =
    Dict String Binder


start : Reports -> State
start reports =
    { node = 0
    , binding = 0
    , uses = []
    , mentions = reports.mentions
    , reports = reports
    , place = { depth = 0, top = "", body = -1, inRequires = False, mistake = Nothing, operators = Dict.empty }
    }


{-| Everything that was found, once all is read.
-}
gathered : State -> Reports
gathered state =
    let
        reports =
            state.reports
    in
    { reports | mentions = state.mentions }


{-| The definitions of a module in the order of their dependencies, and the names they make.
-}
resolve : Env -> List (Located Declaration) -> State -> ( ( List (Group ()), Local ), State )
resolve env declarations state =
    definitions env True Dict.empty declarations state


inReports : (Reports -> ( a, Reports )) -> State -> ( a, State )
inReports step state =
    let
        ( answer, reports ) =
            step (gathered state)
    in
    ( answer, { state | reports = reports, mentions = reports.mentions } )


inPlace : (Place -> Place) -> State -> State
inPlace change state =
    { state | place = change state.place }


noMistake : State -> State
noMistake state =
    if state.place.mistake == Nothing then
        state

    else
        state |> inPlace (\place -> { place | mistake = Nothing })


tell : String -> Range -> String -> String -> State -> State
tell code range expected found state =
    state |> inReports (report code range expected found []) |> Tuple.second


broken : String -> Range -> String -> String -> State -> ( List String, State )
broken code range expected found state =
    state |> inReports (report code range expected found []) |> Tuple.mapFirst List.singleton


advised : (Reports -> Reports) -> State -> State
advised advise state =
    state |> inReports (advise >> Tuple.pair ()) |> Tuple.second


newNode : State -> ( Int, State )
newNode state =
    ( state.node, { state | node = state.node + 1 } )


newBinding : State -> ( Int, State )
newBinding state =
    ( state.binding, { state | binding = state.binding + 1 } )


dotted : List String -> String
dotted parts =
    String.join "." parts


count : List a -> String -> String
count items words =
    String.fromInt (List.length items) ++ " " ++ words



-- NAMES THAT ARE BOUND


meaningOf : Binder -> Meaning
meaningOf binder =
    case binder.global of
        Just name ->
            Checked.Global (ValueKey name)

        Nothing ->
            Checked.Local binder.id


addMention : Range -> Binder -> Bool -> Bool -> State -> State
addMention range binder declares isField state =
    { state
        | mentions =
            { range = range, meaning = meaningOf binder, declares = declares, isField = isField } :: state.mentions
    }


binderOf : Env -> Bool -> Bool -> Name -> State -> ( Binder, State )
binderOf env isField isGlobal (At range name) state =
    let
        ( id, next ) =
            newBinding state

        global =
            if isGlobal then
                Just { home = env.context.home, name = name }

            else
                Nothing

        made =
            { id = id, name = name, range = range, global = global }
    in
    ( made, next |> addMention range made True isField )


identifierOf : Binder -> Name
identifierOf binder =
    At binder.range binder.name


{-| Elm lets nothing inside a module reuse a name the module itself already binds around it.
-}
bind : String -> Binder -> ( Local, State ) -> ( Local, State )
bind expected binder ( scope, state ) =
    ( Dict.insert binder.name binder scope
    , case Dict.get binder.name scope of
        Just first ->
            state
                |> inReports (Reports.duplicate expected (identifierOf binder) (identifierOf first))
                |> Tuple.second

        Nothing ->
            state
    )


bindAll : Local -> List Binder -> State -> ( Local, State )
bindAll scope binders state =
    binders |> List.foldl (bind "fresh local name") ( scope, state )



-- NAMES THAT ARE USED


use : Int -> State -> State
use target state =
    { state | uses = { target = target, delayed = state.place.depth > 0 } :: state.uses }


{-| Does work whose result is only needed once a function is called.
-}
delayed : (State -> ( a, State )) -> State -> ( a, State )
delayed work state =
    let
        ( result, next ) =
            work (state |> inPlace (\place -> { place | depth = place.depth + 1 }))
    in
    ( result, next |> inPlace (\place -> { place | depth = place.depth - 1 }) )


damagedValue : Env -> String -> List String
damagedValue env name =
    damaged (\damage -> List.member name damage.values) env.context


valueOf : Env -> Local -> QualifiedName -> State -> ( Reference, State )
valueOf env scope ((At range parts) as name) state =
    case parts of
        [ "_" ] ->
            ( Gap (nearby env scope), state )

        [ text ] ->
            case Dict.get text scope of
                Just binder ->
                    localValue env text binder (state |> addMention range binder False False)

                Nothing ->
                    plainValue env text name state

        "Elm" :: "Kernel" :: _ ->
            kernelValue env name state

        _ ->
            outsideValue env name state


{-| What could stand in a gap: the names of this module, those that are nearest first, and then those of the modules it
imports. A definition is no answer to a gap of its own.
-}
nearby : Env -> Local -> List ( String, Reference )
nearby env scope =
    let
        ( top, local ) =
            scope
                |> Dict.toList
                |> List.filter (\( name, _ ) -> not (List.member name env.within))
                |> List.partition (\( _, binder ) -> binder.global /= Nothing)

        isWhole ( name, _ ) =
            List.isEmpty (damagedValue env name)

        found =
            List.filter isWhole >> List.map (Tuple.mapSecond (.id >> Local))
    in
    [ found local
    , found top
    , globals "" env.statics
    , env.imported.qualifiers |> Dict.toList |> List.concatMap (exposedBy env)
    ]
        |> List.concat


globals : String -> Dict String ValueInfo -> List ( String, Reference )
globals before values =
    values |> Dict.toList |> List.map (\( name, info ) -> ( before ++ name, Global info ))


exposedBy : Env -> ( String, ModuleId ) -> List ( String, Reference )
exposedBy env ( qualifier, { package, name } ) =
    case Dict.get ( package, name ) env.context.dependencies of
        Just (Ready interface) ->
            interface.values |> globals (qualifier ++ ".")

        _ ->
            []


{-| When the signature of a definition, or another definition of it, could not be read, what it was meant to be is not
known.
-}
localValue : Env -> String -> Binder -> State -> ( Reference, State )
localValue env text binder state =
    let
        problems =
            if binder.global == Nothing then
                []

            else
                damagedValue env text
    in
    if List.isEmpty problems then
        ( Local binder.id, state |> use binder.id )

    else
        ( Broken problems, state )


plainValue : Env -> String -> QualifiedName -> State -> ( Reference, State )
plainValue env text name state =
    case ( damagedValue env text, Dict.get text env.statics ) of
        ( first :: rest, _ ) ->
            ( Broken (first :: rest), state )

        ( [], Just info ) ->
            ( case ResolveTypes.poisonOf info.scheme.body of
                [] ->
                    Global info

                ids ->
                    Broken (distinct ids)
            , state |> Reports.mention name (ValueKey { home = env.context.home, name = text })
            )

        ( [], Nothing ) ->
            outsideValue env name state


kernelValue : Env -> QualifiedName -> State -> ( Reference, State )
kernelValue env (At range parts) state =
    let
        view =
            env.context.kernelViews |> Dict.get state.place.top |> Maybe.andThen (Dict.get parts)
    in
    if not env.context.allowKernel then
        state |> broken "R010" range "public Elm value" "kernel value" |> Tuple.mapFirst Broken

    else
        case view of
            Just info ->
                ( Global info, state )

            Nothing ->
                state |> broken "K001" range "catalog signature" (dotted parts) |> Tuple.mapFirst Broken


outsideValue : Env -> QualifiedName -> State -> ( Reference, State )
outsideValue env ((At range parts) as name) state =
    let
        ( answer, next ) =
            state |> inReports (Lookup.outside env.context env.imported "value" ValueKey env.imported.values name)
    in
    case answer of
        Found info ->
            ( Global info, next )

        Doubtful ids ->
            ( Broken ids, next )

        Missing ->
            next |> missingValue env range (dotted parts) |> Tuple.mapFirst Broken


missingValue : Env -> Range -> String -> State -> ( List String, State )
missingValue env ((Range offset _ _ _ _ _) as range) text state =
    let
        unknown =
            "unknown value '" ++ text ++ "'"
    in
    if offset == state.place.body && RuleWords.meant text /= Nothing then
        let
            ( ids, next ) =
                if text == "needs" then
                    state |> broken "R017" range "body after the conditions, or an ordinary function in scope" unknown

                else
                    state |> broken "R001" range "a word that begins a rule, or a value in scope" unknown

            hint =
                RuleWords.meant text |> Maybe.withDefault ""
        in
        ( ids, next |> advised (Reports.advise hint) |> inPlace (\place -> { place | mistake = List.head ids }) )

    else if text == "requires" || text == "ensures" || text == "needs" then
        if offset == state.place.body then
            state |> broken "R017" range "body after the conditions, or an ordinary function in scope" unknown

        else
            let
                ( ids, next ) =
                    state
                        |> broken "R018"
                            range
                            "requires and ensures before the body"
                            ("'" ++ text ++ "' inside the body")
            in
            ( ids, next |> inPlace (\place -> { place | mistake = List.head ids }) )

    else if state.place.inRequires && text == "result" then
        state |> broken "R019" range "result only in ensures" "result in a requires condition"

    else if RuleNames.belongsToRules (Dict.get state.place.body env.conditions |> Maybe.withDefault []) text then
        state
            |> broken "R001"
                range
                "a name of the body itself"
                ("'" ++ text ++ "', which is only for the rules above the body")

    else if text == "invariant" then
        state |> broken "R018" range "invariant inside its type" unknown

    else
        state
            |> broken "R001" range "value in scope" unknown
            |> Tuple.mapSecond (advised (Lookup.valueAdvice env.context env.imported text))


operatorOf : Env -> Name -> State -> ( Result (List String) Resolved.Operator, State )
operatorOf env ((At range text) as written) state =
    let
        mention key =
            Reports.mention (At range [ text ]) (OperatorKey key)
    in
    case ( Dict.get text state.place.operators, Scope.unqualified text env.imported.operators ) of
        -- A module can declare an operator again for its own type with the imported one, as elm/parser does.
        ( Just own, [] ) ->
            ( Ok own
            , case own.function of
                Local id ->
                    state |> mention own.name |> use id

                _ ->
                    state |> mention own.name
            )

        _ ->
            case damaged (\damage -> List.member text damage.operators) env.context of
                [] ->
                    outsideOperator env written state

                ids ->
                    ( Err ids, state )


outsideOperator : Env -> Name -> State -> ( Result (List String) Resolved.Operator, State )
outsideOperator env (At range text) state =
    let
        ( answer, next ) =
            state
                |> inReports
                    (Lookup.outside env.context
                        env.imported
                        "operator"
                        OperatorKey
                        env.imported.operators
                        (At range [ text ])
                    )
    in
    case answer of
        Found info ->
            ( Ok
                { name = info.name
                , function = Global info.function
                , precedence = info.precedence
                , associativity = info.associativity
                }
            , next
            )

        Doubtful ids ->
            ( Err ids, next )

        Missing ->
            next |> broken "R001" range "operator in scope" ("unknown operator '" ++ text ++ "'") |> Tuple.mapFirst Err



-- PATTERNS


{-| The binders of a pattern so far, the last first.
-}
type alias Bound =
    { state : State, binders : List Binder }


{-| A pattern with its binders in the order of the source.
-}
pattern : Env -> Bool -> Located Syntax.Pattern -> State -> ( ( Pattern (), List Binder ), State )
pattern env isGlobal written state =
    let
        ( made, bound ) =
            patternPart env isGlobal written { state = state, binders = [] }
    in
    ( ( made, List.reverse bound.binders ), bound.state )


inState : (State -> ( a, State )) -> Bound -> ( a, Bound )
inState step bound =
    let
        ( answer, state ) =
            step bound.state
    in
    ( answer, { bound | state = state } )


nameAs : Env -> Bool -> Bool -> Name -> Bound -> ( Binder, Bound )
nameAs env isGlobal isField name bound =
    let
        ( made, next ) =
            bound |> inState (binderOf env isField isGlobal name)
    in
    ( made, { next | binders = made :: next.binders } )


patternPart : Env -> Bool -> Located Syntax.Pattern -> Bound -> ( Pattern (), Bound )
patternPart env isGlobal ((At range _) as written) before =
    let
        ( id, bound ) =
            before |> inState newNode
    in
    patternForm env isGlobal written bound |> Tuple.mapFirst (Pattern id range ())


patternForm : Env -> Bool -> Located Syntax.Pattern -> Bound -> ( PatternForm (), Bound )
patternForm env isGlobal (At range written) bound =
    let
        part =
            patternPart env isGlobal

        literal value =
            ( Resolved.LiteralPattern value, bound )
    in
    case written of
        Syntax.VariablePattern name ->
            bound |> nameAs env isGlobal False name |> Tuple.mapFirst Resolved.BindPattern

        Syntax.WildcardPattern ->
            ( Resolved.WildcardPattern, bound )

        Syntax.NumberPattern number ->
            literal (Resolved.Number number)

        Syntax.StringPattern text ->
            literal (Resolved.Text text)

        Syntax.CharacterPattern character ->
            literal (Resolved.Character character)

        Syntax.UnitPattern ->
            ( Resolved.UnitPattern, bound )

        Syntax.TuplePattern items ->
            let
                ( parts, next ) =
                    bound |> each part items
            in
            if List.length items > 3 then
                next
                    |> inState (broken "R014" range "2 or 3 tuple items" (count items "tuple items"))
                    |> Tuple.mapFirst Resolved.BrokenPattern

            else
                ( Resolved.TuplePattern parts, next )

        Syntax.ListPattern [] ->
            ( Resolved.NilPattern, bound )

        Syntax.ListPattern (first :: rest) ->
            listPattern env isGlobal range first rest bound

        Syntax.ConsPattern head tail ->
            let
                ( first, next ) =
                    part head bound

                ( rest, last ) =
                    part tail next
            in
            ( Resolved.ConsPattern first rest, last )

        Syntax.RecordPattern fields ->
            let
                field ((At _ text) as name) now =
                    now |> nameAs env isGlobal True name |> Tuple.mapFirst (Tuple.pair text)
            in
            bound |> each field fields |> Tuple.mapFirst Resolved.RecordPattern

        Syntax.AliasPattern inner name ->
            let
                ( made, next ) =
                    part inner bound
            in
            next |> nameAs env isGlobal False name |> Tuple.mapFirst (Resolved.AliasPattern made)

        Syntax.ConstructorPattern name arguments ->
            constructorPattern env isGlobal range name arguments bound


{-| `[ a, b ]` is `a :: b :: []`, and every made-up cell covers the whole list in the source.
-}
listPattern :
    Env
    -> Bool
    -> Range
    -> Located Syntax.Pattern
    -> List (Located Syntax.Pattern)
    -> Bound
    -> ( PatternForm (), Bound )
listPattern env isGlobal range first rest bound =
    let
        ( head, afterHead ) =
            patternPart env isGlobal first bound

        cell item now =
            let
                ( id, next ) =
                    now |> inState newNode
            in
            patternPart env isGlobal item next |> Tuple.mapFirst (Tuple.pair id)

        ( cells, afterCells ) =
            afterHead |> each cell rest

        ( lastId, last ) =
            afterCells |> inState newNode

        join ( id, item ) tail =
            Pattern id range () (Resolved.ConsPattern item tail)
    in
    ( Resolved.ConsPattern head (cells |> List.foldr join (Pattern lastId range () Resolved.NilPattern)), last )


constructorPattern :
    Env
    -> Bool
    -> Range
    -> QualifiedName
    -> List (Located Syntax.Pattern)
    -> Bound
    -> ( PatternForm (), Bound )
constructorPattern env isGlobal range name arguments bound =
    let
        ( resolved, next ) =
            bound |> inState (constructorNamed env name)

        ( parts, last ) =
            next |> each (patternPart env isGlobal) arguments
    in
    case resolved of
        Err ids ->
            ( Resolved.BrokenPattern ids, last )

        Ok info ->
            let
                expected =
                    argumentCount info.scheme.body

                given =
                    List.length parts

                place =
                    -- The first argument too many, or the whole pattern when some are missing.
                    case List.drop expected arguments of
                        (At first _) :: _ ->
                            first

                        [] ->
                            range
            in
            if expected == given then
                ( Resolved.ConstructorPattern info parts, last )

            else
                last
                    |> inState (broken "R008" place (constructorArguments expected) (constructorArguments given))
                    |> Tuple.mapFirst Resolved.BrokenPattern


constructorArguments : Int -> String
constructorArguments number =
    if number == 1 then
        "1 constructor argument"

    else
        String.fromInt number ++ " constructor arguments"


argumentCount : Type -> Int
argumentCount kind =
    case kind of
        Checked.Function _ rest ->
            1 + argumentCount rest

        _ ->
            0


constructorNamed : Env -> QualifiedName -> State -> ( Result (List String) ValueInfo, State )
constructorNamed env ((At range parts) as name) state =
    case valueOf env Dict.empty name state of
        ( Global info, next ) ->
            case info.kind of
                Constructor _ _ ->
                    ( Ok info, next )

                _ ->
                    next
                        |> broken "R012"
                            range
                            "union constructor pattern"
                            ("record alias constructor '" ++ dotted parts ++ "'")
                        |> Tuple.mapFirst Err

        ( Broken ids, next ) ->
            ( Err ids, next )

        ( Local _, next ) ->
            ( Err [], next )

        ( Gap _, next ) ->
            ( Err [], next )


parameters : Env -> Local -> List (Located Syntax.Pattern) -> State -> ( ( List (Pattern ()), Local ), State )
parameters env scope written state =
    let
        parameter item ( inner, now ) =
            let
                ( ( made, binders ), next ) =
                    pattern env False item now

                ( bound, last ) =
                    bindAll inner binders next
            in
            ( made, ( bound, last ) )

        ( patterns, ( all, after ) ) =
            ( scope, state ) |> each parameter written
    in
    ( ( patterns, all ), after )



-- OPERATORS


{-| An operator chain as a tree, with the operands as they were written.
-}
type Tree
    = Operand (Located Expression)
    | Joined Resolved.Operator Tree Tree


{-| The usual two stacks: the parts read so far, and the operators that still wait for a right side.
-}
type alias Grouping =
    { parts : List Tree, waiting : List ( String, Resolved.Operator ), conflicts : List String, state : State }


group : Env -> Located Expression -> List Operation -> State -> ( Result (List String) Tree, State )
group env first rest state =
    let
        ( resolved, next ) =
            state |> each (\(Operation name _) -> operatorOf env name) rest

        problems =
            resolved |> List.concatMap errorsOf

        errorsOf item =
            case item of
                Err ids ->
                    ids

                Ok _ ->
                    []
    in
    if List.isEmpty problems then
        let
            step ( Operation name operand, operator ) now =
                case operator of
                    Ok info ->
                        now |> link name info operand

                    Err _ ->
                        now

            done =
                List.map2 Tuple.pair rest resolved
                    |> List.foldl step { parts = [ Operand first ], waiting = [], conflicts = [], state = next }
                    |> joinAll
        in
        case ( done.conflicts, done.parts ) of
            ( [], root :: _ ) ->
                ( Ok root, done.state )

            _ ->
                ( Err (List.reverse done.conflicts), done.state )

    else
        ( Err (distinct problems), next )


joinLast : Grouping -> Grouping
joinLast now =
    case ( now.parts, now.waiting ) of
        ( right :: left :: parts, ( _, operator ) :: waiting ) ->
            { now | parts = Joined operator left right :: parts, waiting = waiting }

        _ ->
            { now | waiting = [] }


joinAll : Grouping -> Grouping
joinAll now =
    if List.isEmpty now.waiting then
        now

    else
        now |> joinLast |> joinAll


link : Name -> Resolved.Operator -> Located Expression -> Grouping -> Grouping
link ((At range text) as name) info operand now =
    let
        push =
            { now | parts = Operand operand :: now.parts, waiting = ( text, info ) :: now.waiting }
    in
    case now.waiting of
        [] ->
            push

        ( before, previous ) :: _ ->
            if previous.precedence > info.precedence then
                now |> joinLast |> link name info operand

            else if previous.precedence < info.precedence then
                push

            else
                case ( previous.associativity, info.associativity ) of
                    ( LeftFirst, LeftFirst ) ->
                        now |> joinLast |> link name info operand

                    ( RightFirst, RightFirst ) ->
                        push

                    ( one, other ) ->
                        now |> conflict range before one text other |> joinLast |> link name info operand


conflict : Range -> String -> Associativity -> String -> Associativity -> Grouping -> Grouping
conflict range before one after other now =
    let
        names =
            String.concat [ "'", before, "' and '", after, "'" ]

        found =
            if one == NoneFirst && other == NoneFirst then
                "non-associative operators " ++ names

            else
                "conflicting associativity for " ++ names

        ( id, state ) =
            now.state |> inReports (report "R009" range "parenthesised operator chain" found [])
    in
    { now | conflicts = id :: now.conflicts, state = state }


{-| What a visit from the top of a chain met. An operator has its node.
-}
type Visited
    = VisitedOperand (Expr ())
    | VisitedOperator Int Resolved.Operator


chain : Env -> Local -> Range -> Located Expression -> List Operation -> State -> ( Expr (), State )
chain env scope range first rest state =
    case rest of
        [ Operation name second ] ->
            pair env scope range first name second (noMistake state)

        _ ->
            longChain env scope range first rest state


{-| One operator, as in most chains, needs no grouping.
-}
pair :
    Env
    -> Local
    -> Range
    -> Located Expression
    -> Name
    -> Located Expression
    -> State
    -> ( Expr (), State )
pair env scope range left name right state =
    let
        ( resolved, next ) =
            operatorOf env name state

        ( id, numbered ) =
            newNode next

        ( before, afterLeft ) =
            expression env scope left numbered

        ( after, last ) =
            expression env scope right afterLeft
    in
    case resolved of
        Ok operator ->
            last |> unlessMistaken range (Expr id range () (Resolved.Infix operator before after))

        Err ids ->
            ( Expr id range () (Resolved.Value (Broken ids)), noMistake last )


{-| A condition keyword inside a chain takes the place of the whole chain.
-}
unlessMistaken : Range -> Expr () -> State -> ( Expr (), State )
unlessMistaken range made state =
    case state.place.mistake of
        Just mistake ->
            let
                ( id, numbered ) =
                    newNode (noMistake state)
            in
            ( Expr id range () (Resolved.Value (Broken [ mistake ])), numbered )

        Nothing ->
            ( made, state )


longChain : Env -> Local -> Range -> Located Expression -> List Operation -> State -> ( Expr (), State )
longChain env scope range first rest state =
    let
        ( grouped, next ) =
            group env first rest (noMistake state)
    in
    case grouped of
        Err ids ->
            let
                ( id, numbered ) =
                    newNode next

                -- The operands can still hold errors of their own.
                ( _, last ) =
                    numbered |> each (expression env scope) (first :: List.map (\(Operation _ operand) -> operand) rest)
            in
            ( Expr id range () (Resolved.Value (Broken ids)), noMistake last )

        Ok root ->
            let
                ( visited, last ) =
                    visit env scope [ root ] [] next
            in
            case build visited of
                Just (Expr id _ _ value) ->
                    -- Parentheses at either end belong to the chain even though no operand shows them.
                    last |> unlessMistaken range (Expr id range () value)

                Nothing ->
                    newNode last |> Tuple.mapFirst (\id -> Expr id range () Resolved.Unit)


{-| Visits a tree from the top, the left side first, without recursion on its depth. What was visited has the last
first.
-}
visit : Env -> Local -> List Tree -> List Visited -> State -> ( List Visited, State )
visit env scope pending visited state =
    case pending of
        [] ->
            ( visited, state )

        (Operand written) :: rest ->
            let
                ( made, next ) =
                    expression env scope written state
            in
            visit env scope rest (VisitedOperand made :: visited) next

        (Joined operator left right) :: rest ->
            let
                ( id, next ) =
                    newNode state
            in
            visit env scope (left :: right :: rest) (VisitedOperator id operator :: visited) next


build : List Visited -> Maybe (Expr ())
build visited =
    let
        step item made =
            case ( item, made ) of
                ( VisitedOperand operand, _ ) ->
                    operand :: made

                ( VisitedOperator id operator, before :: after :: rest ) ->
                    Expr id (around before after) () (Resolved.Infix operator before after) :: rest

                _ ->
                    made
    in
    visited |> List.foldl step [] |> List.head


around : Expr () -> Expr () -> Range
around (Expr _ (Range offset line column _ _ _) _ _) (Expr _ (Range _ _ _ stop lastLine lastColumn) _ _) =
    Range offset line column stop lastLine lastColumn



-- EXPRESSIONS


expression : Env -> Local -> Located Expression -> State -> ( Expr (), State )
expression env scope ((At range written) as whole) state =
    case written of
        OperatorChain first rest ->
            chain env scope range first rest state

        IfExpression _ _ _ ->
            conditional env scope whole [] state

        DoExpression [] last ->
            expression env scope last state

        _ ->
            let
                ( id, next ) =
                    newNode state
            in
            form env scope whole next |> Tuple.mapFirst (Expr id range ())


form : Env -> Local -> Located Expression -> State -> ( Resolved.Form (), State )
form env scope (At range written) state =
    let
        part =
            expression env scope
    in
    case written of
        Reference name ->
            valueOf env scope name state |> Tuple.mapFirst Resolved.Value

        NumberLiteral number ->
            ( Resolved.Literal (Resolved.Number number), state )

        StringLiteral text ->
            ( Resolved.Literal (Resolved.Text text), state )

        TextWith parts ->
            state |> each part parts |> Tuple.mapFirst (Resolved.TextWith env.shown)

        CharacterLiteral character ->
            ( Resolved.Literal (Resolved.Character character), state )

        UnitExpression ->
            ( Resolved.Unit, state )

        TupleExpression items ->
            let
                ( parts, next ) =
                    state |> each part items
            in
            if List.length items > 3 then
                next
                    |> broken "R014" range "2 or 3 tuple items" (count items "tuple items")
                    |> Tuple.mapFirst (Broken >> Resolved.Value)

            else
                ( Resolved.Tuple parts, next )

        ListExpression items ->
            state |> each part items |> Tuple.mapFirst Resolved.ListOf

        RecordExpression fields ->
            recordFields env scope fields state |> Tuple.mapFirst Resolved.Record

        RecordUpdate (At place name) fields ->
            let
                ( target, next ) =
                    valueOf env scope (At place [ name ]) state
            in
            recordFields env scope fields next |> Tuple.mapFirst (Resolved.Update target)

        FieldAccess target name ->
            part target state |> Tuple.mapFirst (\made -> Resolved.Access made name)

        Accessor name ->
            ( Resolved.Accessor name, state )

        OperatorFunction name ->
            operatorOf env name state |> Tuple.mapFirst functionOf

        Application head arguments ->
            let
                ( function, next ) =
                    part head state
            in
            next |> each part arguments |> Tuple.mapFirst (Resolved.Apply function)

        Negation inner ->
            part inner state |> Tuple.mapFirst Resolved.Negate

        Lambda arguments body ->
            let
                ( ( patterns, inner ), next ) =
                    parameters env scope arguments state
            in
            next |> delayed (expression env inner body) |> Tuple.mapFirst (Resolved.Lambda patterns)

        LetExpression declarations body ->
            let
                ( ( groups, inner ), next ) =
                    definitions env False scope declarations state
            in
            expression env inner body next |> Tuple.mapFirst (Resolved.Let groups)

        CaseExpression subject branches ->
            let
                ( value, next ) =
                    part subject state
            in
            next |> each (branchOf env scope) branches |> Tuple.mapFirst (Resolved.Case value)

        DoExpression steps last ->
            doForm env scope range steps last state

        -- These two are read by `expression`.
        OperatorChain _ _ ->
            ( Resolved.Unit, state )

        IfExpression _ _ _ ->
            ( Resolved.Unit, state )


{-| Each step takes the ones after it as a function of what it gives, as with `andThen` written out.
-}
doForm : Env -> Local -> Range -> List (Located DoStep) -> Located Expression -> State -> ( Resolved.Form (), State )
doForm env scope range steps last state =
    let
        rest later =
            At range (DoExpression later last)

        step isPlain name ((At stepRange _) as value) later =
            let
                ( made, afterStep ) =
                    expression env scope value state

                ( own, chosen ) =
                    case Dict.get "andThen" scope of
                        Just binder ->
                            localValue env "andThen" binder afterStep |> Tuple.mapFirst Just

                        Nothing ->
                            ( Nothing, afterStep )

                ( id, next ) =
                    newNode chosen
            in
            expression env scope (At range (Lambda [ name ] (rest later))) next
                |> Tuple.mapFirst
                    (Resolved.Then
                        { own = own, function = Expr id stepRange () Resolved.Unit, isPlain = isPlain }
                        made
                    )
    in
    case steps of
        [] ->
            form env scope last state

        (At _ (NamedStep name value)) :: later ->
            step False name value later

        (At _ (PlainStep ((At stepRange _) as value))) :: later ->
            step True (At stepRange Syntax.WildcardPattern) value later

        (At stepRange (LetStep declarations)) :: later ->
            form env scope (At stepRange (LetExpression declarations (rest later))) state


functionOf : Result (List String) Resolved.Operator -> Resolved.Form ()
functionOf found =
    case found of
        Ok info ->
            Resolved.Value info.function

        Err ids ->
            Resolved.Value (Broken ids)


branchOf : Env -> Local -> Located CaseBranch -> State -> ( ( Pattern (), Expr () ), State )
branchOf env scope (At _ (CaseBranch written body)) state =
    let
        ( ( made, binders ), next ) =
            pattern env False written state

        ( inner, bound ) =
            bindAll scope binders next
    in
    expression env inner body bound |> Tuple.mapFirst (Tuple.pair made)


recordFields : Env -> Local -> List (Located RecordField) -> State -> ( List ( Name, Expr () ), State )
recordFields env scope fields state =
    let
        step (At _ (RecordField ((At _ text) as name) written)) ( ( seen, made ), now ) =
            let
                ( value, next ) =
                    expression env scope written now
            in
            case Dict.get text seen of
                Just first ->
                    ( ( seen, made )
                    , next |> inReports (Reports.duplicate "unique field label" name first) |> Tuple.second
                    )

                Nothing ->
                    ( ( Dict.insert text name seen, ( name, value ) :: made ), next )

        ( ( _, all ), last ) =
            fields |> List.foldl step ( ( Dict.empty, [] ), state )
    in
    ( List.reverse all, last )


type alias Choice =
    { id : Int, range : Range, condition : Expr (), yes : Expr () }


{-| `else if` is written as one flat list however long it is, so it is read as one. The last choice is first.
-}
conditional : Env -> Local -> Located Expression -> List Choice -> State -> ( Expr (), State )
conditional env scope ((At range written) as whole) choices state =
    case written of
        IfExpression condition yes no ->
            let
                ( id, numbered ) =
                    newNode state

                ( test, next ) =
                    expression env scope condition numbered

                ( value, last ) =
                    expression env scope yes next
            in
            conditional env scope no ({ id = id, range = range, condition = test, yes = value } :: choices) last

        _ ->
            let
                join choice no =
                    Expr choice.id choice.range () (Resolved.If choice.condition choice.yes no)

                ( otherwise, last ) =
                    expression env scope whole state
            in
            ( choices |> List.foldl join otherwise, last )



-- DEFINITIONS


type HeadRead
    = FunctionHead Binder (List (Located Syntax.Pattern))
    | PatternHead (Pattern ())


{-| A definition whose names are known and whose body was not read yet.
-}
type alias Opened =
    { id : Int
    , range : Range
    , head : HeadRead
    , annotation : Maybe (Located TypeSyntax)
    , body : Located Expression
    , binders : List Binder
    }


{-| The definitions opened so far, the last first.
-}
type alias Opening =
    { scope : Local, opened : List Opened, ports : Dict String Name, state : State }


{-| Resolves definitions that can all see one another, and gives them in the order of their dependencies with the names
they make.
-}
definitions : Env -> Bool -> Local -> List (Located Declaration) -> State -> ( ( List (Group ()), Local ), State )
definitions env isGlobal scope declarations state =
    let
        opening =
            { scope = scope, opened = [], ports = Dict.empty, state = state } |> open env isGlobal declarations

        opened =
            List.reverse opening.opened

        before =
            if isGlobal then
                opening.state |> operatorDeclarations env opening.scope

            else
                opening.state

        ( read, after ) =
            before |> each (definition env isGlobal opening.scope) opened

        -- All the names here got their numbers one after the other.
        first =
            state.binding

        owners =
            opened |> List.indexedMap ownNumbers |> List.concat |> Array.fromList

        isOuter item =
            item.target < first || item.target >= first + Array.length owners

        isDelayed =
            before.place.depth > 0

        keep item uses =
            if not (isOuter item) then
                uses

            else if isDelayed && not item.delayed then
                { item | delayed = True } :: uses

            else
                item :: uses

        outer =
            if isGlobal then
                []

            else
                read |> List.foldl (\( _, uses ) all -> List.foldl keep all uses) before.uses

        settled =
            { after | uses = outer }
                |> inPlace (\place -> { place | depth = before.place.depth })
    in
    settled
        |> ordered isGlobal opened (List.map Tuple.first read) (List.map (Tuple.second >> edges first owners) read)
        |> Tuple.mapFirst (\groups -> ( groups, opening.scope ))


{-| What a definition needs of those beside it: all, and only what it needs at once.
-}
type alias Needs =
    { all : List Int, eager : List Int }


edges : Int -> Array Int -> List Use -> Needs
edges first owners uses =
    let
        targets items =
            items
                |> List.filterMap (\item -> Array.get (item.target - first) owners)
                |> List.sort
                |> withoutRepeats
    in
    { all = targets uses, eager = targets (List.filter (\item -> not item.delayed) uses) }


{-| A definition's index, once for each number that was given out for it.
-}
ownNumbers : Int -> Opened -> List Int
ownNumbers index item =
    case item.head of
        FunctionHead _ _ ->
            [ index ]

        PatternHead _ ->
            index :: List.map (\_ -> index) item.binders


withoutRepeats : List Int -> List Int
withoutRepeats sorted =
    let
        step item made =
            if List.head made == Just item then
                made

            else
                item :: made
    in
    sorted |> List.foldr step []


ordered : Bool -> List Opened -> List (Binding ()) -> List Needs -> State -> ( List (Group ()), State )
ordered isGlobal opened bindings needs state =
    let
        all =
            List.map .all needs

        eager =
            List.map .eager needs

        items =
            List.map2 Tuple.pair opened bindings |> Array.fromList

        allNeeds =
            Array.fromList all

        eagerNeeds =
            Array.fromList eager

        groups =
            Graph.components all

        -- At the top a value may use itself from inside a function. Elm does not allow that for a local one.
        ( dependencies, cycles ) =
            if not isGlobal then
                ( all, groups |> List.filter (List.all (isFunction items) >> not) )

            else if groups |> List.any (needsItself eagerNeeds) then
                ( eager, Graph.components eager )

            else
                ( eager, [] )

        checked =
            cycles
                |> List.filter (isRecursive (Array.fromList dependencies))
                |> List.foldl (reportCycle isGlobal items dependencies) state

        made members =
            Group
                { recursive = isRecursive allNeeds members
                , bindings = members |> List.filterMap (\index -> Array.get index items |> Maybe.map Tuple.second)
                }
    in
    ( List.map made groups, checked )


{-| Whether one of these definitions needs one of them, so that there can be a cycle.
-}
needsItself : Array (List Int) -> List Int -> Bool
needsItself needs members =
    members |> List.any (\index -> needsOf index needs |> List.any (\target -> List.member target members))


needsOf : Int -> Array (List Int) -> List Int
needsOf index needs =
    needs |> Array.get index |> Maybe.withDefault []


isRecursive : Array (List Int) -> List Int -> Bool
isRecursive needs members =
    case members of
        [ only ] ->
            needs |> needsOf only |> List.member only

        _ ->
            True


isFunction : Array ( Opened, Binding () ) -> Int -> Bool
isFunction items index =
    case Array.get index items |> Maybe.map (Tuple.first >> .head) of
        Just (FunctionHead _ (_ :: _)) ->
            True

        _ ->
            False


reportCycle : Bool -> Array ( Opened, Binding () ) -> List (List Int) -> List Int -> State -> State
reportCycle isGlobal items dependencies cycle state =
    let
        candidates =
            if isGlobal then
                cycle

            else
                cycle |> List.filter (isFunction items >> not)

        nameOf index =
            case Array.get index items |> Maybe.map Tuple.first of
                Just item ->
                    case item.binders of
                        first :: _ ->
                            ( first.name, first.range )

                        [] ->
                            ( "_", item.range )

                Nothing ->
                    ( "_", Range 0 0 0 0 0 0 )
    in
    case candidates of
        first :: _ ->
            let
                steps =
                    dependencies |> Graph.shortestCycle first |> Maybe.withDefault []
            in
            state
                |> tell "G002"
                    (Tuple.second (nameOf first))
                    "acyclic eager bindings"
                    (steps |> List.map (nameOf >> Tuple.first) |> String.join " -> ")

        [] ->
            state


open : Env -> Bool -> List (Located Declaration) -> Opening -> Opening
open env isGlobal declarations opening =
    case declarations of
        [] ->
            opening

        (At range (ValueDeclaration head body)) :: rest ->
            if isGlobal && env.isForeign then
                { opening
                    | state =
                        opening.state |> tell "R016" range "type or signature without a definition" "definition"
                }
                    |> open env isGlobal rest

            else
                opening |> openValue env isGlobal Nothing range head body |> open env isGlobal rest

        (At _ (TypeAnnotation name kind)) :: rest ->
            if isGlobal && env.isForeign then
                opening |> open env isGlobal (ForeignSyntax.afterClaim name rest)

            else
                openAnnotated env isGlobal name kind rest opening

        (At _ (Syntax.PortDeclaration ((At _ text) as name) _)) :: rest ->
            if Dict.member text opening.ports then
                opening |> open env isGlobal rest

            else
                { opening
                    | ports = Dict.insert text name opening.ports
                    , state =
                        case Dict.get text opening.scope of
                            Just first ->
                                opening.state
                                    |> inReports (Reports.duplicate "unique top-level name" name (identifierOf first))
                                    |> Tuple.second

                            Nothing ->
                                opening.state
                }
                    |> open env isGlobal rest

        _ :: rest ->
            opening |> open env isGlobal rest


openAnnotated : Env -> Bool -> Name -> Located TypeSyntax -> List (Located Declaration) -> Opening -> Opening
openAnnotated env isGlobal ((At place text) as name) kind rest opening =
    let
        lonely range found =
            if List.isEmpty (damagedValue env text) then
                { opening
                    | state =
                        opening.state
                            |> tell "R007" range ("definition of '" ++ text ++ "'") found
                            |> inReports (ResolveTypes.annotation env.declared kind)
                            |> Tuple.second
                }
                    |> open env isGlobal rest

            else
                opening |> open env isGlobal rest
    in
    case rest of
        (At range (ValueDeclaration ((Named (At defined other) _) as head) body)) :: after ->
            if other == text then
                opening |> openValue env isGlobal (Just ( name, kind )) range head body |> open env isGlobal after

            else
                lonely defined ("definition of '" ++ other ++ "'")

        _ ->
            lonely place "no definition"


openValue :
    Env
    -> Bool
    -> Maybe ( Name, Located TypeSyntax )
    -> Range
    -> BindingHead
    -> Located Expression
    -> Opening
    -> Opening
openValue env isGlobal annotation range head body opening =
    let
        expected =
            if isGlobal then
                "unique top-level name"

            else
                "fresh local name"

        opened id made binders =
            { id = id
            , range = range
            , head = made
            , annotation = Maybe.map Tuple.second annotation
            , body = body
            , binders = binders
            }
    in
    case head of
        Named ((At _ text) as name) arguments ->
            let
                ( created, next ) =
                    binderOf env False isGlobal name opening.state

                declared =
                    next
                        |> declareAnnotation created annotation
                        |> reportAdded env isGlobal expected name

                ( scope, last ) =
                    ( opening.scope, declared ) |> bind expected created

                checked =
                    case Dict.get text opening.ports of
                        Just first ->
                            if Dict.member text opening.scope then
                                last

                            else
                                last |> inReports (Reports.duplicate expected name first) |> Tuple.second

                        Nothing ->
                            last
            in
            { opening
                | scope =
                    -- The first of two definitions keeps the name.
                    if isGlobal && Dict.member text opening.scope then
                        opening.scope

                    else
                        scope
                , opened = opened created.id (FunctionHead created arguments) [ created ] :: opening.opened
                , state = checked
            }

        Destructuring written ->
            let
                ( id, next ) =
                    newBinding opening.state

                ( ( made, binders ), last ) =
                    pattern env isGlobal written next

                ( scope, state ) =
                    binders |> List.foldl (bind expected) ( opening.scope, last )
            in
            { opening | scope = scope, opened = opened id (PatternHead made) binders :: opening.opened, state = state }


declareAnnotation : Binder -> Maybe ( Name, Located TypeSyntax ) -> State -> State
declareAnnotation created annotation state =
    case annotation of
        Just ( name, _ ) ->
            state |> Reports.declares name (meaningOf created)

        Nothing ->
            state


reportAdded : Env -> Bool -> String -> Name -> State -> State
reportAdded env isGlobal expected (At range text) state =
    if isGlobal && Dict.member text env.statics && Dict.member text env.context.added then
        state |> tell "R004" range expected ("duplicate '" ++ text ++ "'")

    else
        state


{-| Reads a definition, and gives also what it uses.
-}
definition : Env -> Bool -> Local -> Opened -> State -> ( ( Binding (), List Use ), State )
definition env isGlobal scope opened before =
    let
        ( usable, state ) =
            usableAnnotation env opened.annotation ({ before | uses = [] } |> inPlace (\place -> { place | depth = 0 }))

        (At (Range offset _ _ _ _ _) _) =
            opened.body

        within =
            { env | within = List.map .name opened.binders ++ env.within }

        read inner now =
            let
                ( made, next ) =
                    bodyOf within inner opened.body (now |> atTop isGlobal (\at -> { at | body = offset }))
            in
            ( made, next |> inPlace (\place -> { place | body = now.place.body }) )

        binding head body conditions =
            Binding
                { id = opened.id
                , range = opened.range
                , head = head
                , body = body
                , annotation = usable.scheme
                , names = usable.names
                , problems = usable.problems
                , written = opened.annotation
                , rules = usable.rules
                , conditions = conditions
                }
    in
    case opened.head of
        FunctionHead created arguments ->
            let
                ( ( patterns, inner ), next ) =
                    state |> atTop isGlobal (\at -> { at | top = created.name }) |> parameters env scope arguments

                ( body, afterBody ) =
                    if List.isEmpty arguments then
                        read inner next

                    else
                        next |> delayed (read inner)

                ( conditions, afterRules ) =
                    afterBody
                        |> each (conditionOf env inner) (env.conditions |> Dict.get offset |> Maybe.withDefault [])

                last =
                    if List.length conditions < 2 then
                        afterRules

                    else
                        afterRules
                            |> inReports (RuleNames.once (List.length afterBody.mentions) >> Tuple.pair ())
                            |> Tuple.second
            in
            ( ( binding (Resolved.Function created patterns) body conditions, last.uses ), last )

        PatternHead made ->
            let
                ( body, last ) =
                    read scope state
            in
            ( ( binding (Resolved.Destructure made) body [], last.uses ), last )


atTop : Bool -> (Place -> Place) -> State -> State
atTop isGlobal change state =
    if isGlobal then
        inPlace change state

    else
        state


{-| A body that begins with a word that is nearly one of a rule gets only the error of that word: what follows from
taking the lines below for its arguments helps nobody.
-}
bodyOf : Env -> Local -> Located Expression -> State -> ( Expr (), State )
bodyOf env scope written state =
    case nearlyRule written of
        Just word ->
            let
                ( made, after ) =
                    expression env scope word state
            in
            if after.place.mistake == Nothing then
                expression env scope written state

            else
                ( made, noMistake after )

        Nothing ->
            expression env scope written state


nearlyRule : Located Expression -> Maybe (Located Expression)
nearlyRule ((At _ written) as whole) =
    case written of
        Reference (At _ [ word ]) ->
            RuleWords.meant word |> Maybe.map (\_ -> whole)

        Application function _ ->
            nearlyRule function

        OperatorChain first _ ->
            nearlyRule first

        _ ->
            Nothing


conditionOf : Env -> Local -> ( Range, ConditionKind, Located Expression ) -> State -> ( Resolved.Condition (), State )
conditionOf env scope ( range, kind, written ) state =
    let
        ( ( result, inner ), next ) =
            if kind == Ensures then
                namedResult env range scope state

            else
                ( ( Nothing, scope ), state )

        read now =
            let
                ( made, after ) =
                    expression env inner written (now |> inPlace (\place -> { place | inRequires = kind == Requires }))
            in
            ( made, after |> inPlace (\place -> { place | inRequires = False }) )
    in
    next
        |> delayed read
        |> Tuple.mapFirst (\body -> Resolved.Condition { kind = kind, range = range, body = body, result = result })


namedResult : Env -> Range -> Local -> State -> ( ( Maybe Binder, Local ), State )
namedResult env range scope state =
    let
        checked =
            if Dict.member "result" scope then
                state |> tell "R004" range "unambiguous result in ensures" "argument or module name 'result'"

            else
                state

        ( result, next ) =
            -- On the word alone: an editor that looks for another name in the condition must not find this one.
            binderOf env False False (At (RuleNames.wordAt "ensures" range) "result") checked
    in
    ( ( Just result, Dict.insert "result" result scope ), next )


{-| An annotation's type with what its variables are called, or only its errors.
-}
type alias Usable =
    { scheme : Maybe Checked.Scheme, names : Dict Int String, problems : List String, rules : Checked.Signature }


usableAnnotation : Env -> Maybe (Located TypeSyntax) -> State -> ( Usable, State )
usableAnnotation env annotation state =
    case annotation of
        Nothing ->
            ( { scheme = Nothing, names = Dict.empty, problems = [], rules = { takes = [], gives = [] } }, state )

        Just written ->
            let
                ( made, next ) =
                    state |> inReports (ResolveTypes.annotation env.declared written)
            in
            if List.isEmpty made.problems then
                ( { scheme = Just made.scheme, names = made.names, problems = [], rules = made.rules }, next )

            else
                ( { scheme = Nothing, names = Dict.empty, problems = made.problems, rules = made.rules }, next )


operatorDeclarations : Env -> Local -> State -> State
operatorDeclarations env scope state =
    let
        step (At range declaration) ( seen, now ) =
            case declaration of
                InfixDeclaration associativity precedence ((At _ text) as name) target ->
                    let
                        allowed =
                            if env.context.allowOperators then
                                now

                            else
                                now |> tell "R010" range "ordinary application declaration" "operator declaration"
                    in
                    case Dict.get text seen of
                        Just first ->
                            ( seen
                            , allowed |> inReports (Reports.duplicate "unique operator" name first) |> Tuple.second
                            )

                        Nothing ->
                            let
                                ( function, next ) =
                                    operatorTarget env scope target allowed

                                operator =
                                    { name = { home = env.context.home, name = text }
                                    , function = function
                                    , precedence = precedence
                                    , associativity = associativity
                                    }
                            in
                            ( Dict.insert text name seen
                            , next |> inPlace (addOperator text operator)
                            )

                _ ->
                    ( seen, now )
    in
    env.declarations |> List.foldl step ( Dict.empty, state ) |> Tuple.second


addOperator : String -> Resolved.Operator -> Place -> Place
addOperator text operator place =
    { place | operators = Dict.insert text operator place.operators }


operatorTarget : Env -> Local -> Name -> State -> ( Reference, State )
operatorTarget env scope (At range text) state =
    case ( Dict.get text scope, damagedValue env text ) of
        ( Just binder, _ ) ->
            ( Local binder.id, state |> addMention range binder False False )

        ( Nothing, [] ) ->
            state
                |> broken "R001" range "top-level function" ("unknown value '" ++ text ++ "'")
                |> Tuple.mapFirst Broken

        ( Nothing, ids ) ->
            ( Broken ids, state )
