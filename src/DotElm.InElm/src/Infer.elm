module Infer exposing (Typed, infer)

{-| Gives every expression, pattern and definition of a resolved module its type.
-}

import Checked exposing (..)
import Context exposing (Context, Language)
import Dict exposing (Dict)
import Numbers exposing (isWhole)
import Reports exposing (Diagnostic, Related, Reports)
import Resolve exposing (ResolvedModule)
import Resolved exposing (Binder, Binding(..), Expr(..), Group(..), Head, Pattern(..), PatternForm, Reference)
import Set exposing (Set)
import Solve exposing (Arena, Failure(..), Rest(..))
import Suggestions
import Syntax exposing (Import(..), Located(..), Name, Range)
import TypeText


{-| A module with its types. The lists go by the number of a binding or, for `instantiations`, of the place where a
general value is used, which has what its variables stand for there. `unknowns` has every error that leaves something
without a type, also those in other modules.
-}
type alias Typed =
    { groups : List (Group Type)
    , variables : List VariableInfo
    , schemes : List ( Int, Scheme )
    , quantifiers : List ( Int, List Int )
    , instantiations : List ( Int, List Type )
    , unknowns : Set String
    , errors : List Diagnostic
    }


{-| What is known of a definition or parameter. `Single` is one type that every use shares. `Declared` is from a
signature at the top, whose variables have numbers of their own that say nothing in an arena.
-}
type Entry
    = Single Type
    | General Scheme
    | Declared Scheme


{-| `level` counts the definitions around a place, and `names` has what the signatures around it call their variables.
-}
type alias Scope =
    { level : Int, names : Dict String Type }


{-| `entries` has what belongs to the group being worked out, and `given` what the variables of general values stand
for, the last first. `taint` has the errors that make the definition being worked out unreliable, whether found in it
or inherited, the last first. `written` has the values inside texts whose type is still to be looked at, and `gaps`
the places where the program has `_`, with the names that could stand there.
-}
type alias State =
    { arena : Arena
    , entries : Dict Int Entry
    , written : List ( Range, Type )
    , gaps : List ( Range, Type, List ( String, Reference ) )
    , given : List ( Int, List Type )
    , taint : List String
    , module_ : Module
    }


{-| What is done of the whole module. `signatures` has what those at the top say, also of definitions still to be done.
-}
type alias Module =
    { context : Context
    , signatures : Dict Int Scheme
    , top : Dict Int Entry
    , quantifiers : List ( Int, List Int )
    , unknowns : Set String
    , reports : Reports
    }


infer : Context -> ResolvedModule -> Typed
infer context resolved =
    let
        nothing =
            { groups = []
            , variables = []
            , schemes = []
            , instantiations = []
            , first = 0
            , module_ =
                { context = context
                , signatures = signaturesOf resolved
                , top = Dict.empty
                , quantifiers = []
                , unknowns = Set.empty
                , reports = Reports.empty context.path
                }
            }

        done =
            resolved.groups |> List.foldl topGroup nothing |> operatorTargets resolved

        byNumber items =
            items |> List.sortBy Tuple.first
    in
    { groups = List.reverse done.groups
    , variables = done.variables
    , schemes = byNumber done.schemes
    , quantifiers = byNumber done.module_.quantifiers
    , instantiations = byNumber done.instantiations
    , unknowns = done.module_.unknowns
    , errors = done.module_.reports |> Reports.arranged |> List.map (advised context resolved)
    }


signaturesOf : ResolvedModule -> Dict Int Scheme
signaturesOf resolved =
    let
        signature (Binding { head, annotation }) =
            case ( boundBy head, annotation ) of
                ( [ binder ], Just scheme ) ->
                    Just ( binder.id, scheme )

                _ ->
                    Nothing
    in
    resolved.groups
        |> List.concatMap (\(Group { bindings }) -> List.filterMap signature bindings)
        |> Dict.fromList


{-| Where a case of this module doesn't fit and hides an imported one, that one was often meant.
-}
advised : Context -> ResolvedModule -> Diagnostic -> Diagnostic
advised context resolved error =
    let
        hides { range, meaning } =
            case meaning of
                Global (ValueKey { home, name }) ->
                    if home == context.home && Reports.offsetOf range == Reports.offsetOf error.range then
                        Dict.get name resolved.hidden |> Maybe.map (Suggestions.forHidden name)

                    else
                        Nothing

                _ ->
                    Nothing
    in
    if error.code /= "T001" || Dict.isEmpty resolved.hidden then
        error

    else
        case List.filterMap hides resolved.mentions of
            hint :: _ ->
                { error | hint = hint }

            [] ->
                error



-- GAPS


{-| How many of the values that fit are told.
-}
mostTold : Int
mostTold =
    8


{-| Says what belongs in a gap, once everything around it is known.
-}
reportGap : ( Range, Type, List ( String, Reference ) ) -> State -> State
reportGap ( range, kind, names ) state =
    let
        reported expected =
            state |> report "T006" range expected "a gap" |> Tuple.second
    in
    case ( Solve.root kind state.arena, text kind state ) of
        ( Poison _, _ ) ->
            state

        ( Variable _, "a" ) ->
            reported "a value of any type"

        ( wanted, expected ) ->
            let
                next =
                    reported expected

                module_ =
                    next.module_

                candidates =
                    names |> List.filter (isWorthTelling wanted state)

                fits candidate =
                    case generalOne wanted state candidate of
                        Just found ->
                            [ found ]

                        Nothing ->
                            valuesOf state candidate
                                |> List.filter (canStandFor wanted state)
                                |> List.map (Tuple.mapSecond (\one -> text one state))

                advice =
                    [ told "These fit: " (List.concatMap fits candidates)
                    , told "These functions give one: " (List.filterMap (giving wanted state) candidates)
                    ]
                        |> List.filterMap identity
            in
            if List.isEmpty advice then
                next

            else
                { next | module_ = { module_ | reports = module_.reports |> Reports.advise (String.join " " advice) } }


told : String -> List ( String, String ) -> Maybe String
told start found =
    let
        more =
            if List.length found > mostTold then
                " and others"

            else
                ""
    in
    if List.isEmpty found then
        Nothing

    else
        found
            |> List.take mostTold
            |> List.map (\( name, kind ) -> name ++ " : " ++ kind)
            |> String.join ", "
            |> (\names -> Just (start ++ names ++ more ++ "."))


{-| Dozens of library functions give an Int or a Maybe. So for a type of a module that every module imports, only the
project's own count.
-}
isWorthTelling : Type -> State -> ( String, Reference ) -> Bool
isWorthTelling wanted state ( _, target ) =
    let
        context =
            state.module_.context

        isEverywhere home =
            context.defaults |> List.any (\(Import (At _ parts) _ _) -> parts == home.name)
    in
    case ( target, wanted ) of
        ( Resolved.Global { name }, Named { home } _ ) ->
            name.home.package == context.home.package || not (isEverywhere home)

        ( Resolved.Global { name }, _ ) ->
            name.home.package == context.home.package

        _ ->
            True


{-| A value such as an empty list, with the type it has when it stands where this one is wanted.
-}
generalOne : Type -> State -> ( String, Reference ) -> Maybe ( String, String )
generalOne wanted state ( name, target ) =
    let
        opened scheme =
            case ( scheme.variables, scheme.body ) of
                ( _ :: _, Named _ _ ) ->
                    let
                        ( ( kind, _ ), next ) =
                            state |> openScheme 0 scheme
                    in
                    Solve.unify wanted kind next.arena
                        |> Result.toMaybe
                        |> Maybe.map (\arena -> ( name, text kind { next | arena = arena } ))

                _ ->
                    Nothing
    in
    case entryOfName target state of
        Just (General scheme) ->
            opened scheme

        Just (Declared scheme) ->
            opened scheme

        _ ->
            Nothing


{-| The name of a function whose result is wanted, with the type it has when it gives that.
-}
giving : Type -> State -> ( String, Reference ) -> Maybe ( String, String )
giving wanted state ( name, target ) =
    let
        with ( kind, next ) =
            case ( Solve.root kind next.arena, wanted ) of
                ( _, Function _ _ ) ->
                    Nothing

                ( (Function _ _) as function, _ ) ->
                    whenIt function (resultOf function next) next

                _ ->
                    Nothing

        whenIt function result next =
            case result of
                -- One that gives anything says nothing.
                Variable _ ->
                    Nothing

                Poison _ ->
                    Nothing

                _ ->
                    if isOutside && takesLike result function next then
                        Nothing

                    else
                        Solve.unify wanted result next.arena
                            |> Result.toMaybe
                            |> Maybe.map (\arena -> ( name, text function { next | arena = arena } ))

        -- `Dict.insert` is no help to whoever has no Dict. The project's own functions are few, so all are told.
        isOutside =
            case target of
                Resolved.Global info ->
                    info.name.home.package /= state.module_.context.home.package

                _ ->
                    False

        opened scheme =
            state |> openScheme 0 scheme |> Tuple.mapFirst Tuple.first |> with
    in
    case entryOfName target state of
        Just (Single kind) ->
            with ( kind, state )

        Just (General scheme) ->
            opened scheme

        Just (Declared scheme) ->
            opened scheme

        Nothing ->
            Nothing


{-| Whether the function takes a value of the type that it gives, whatever the parts of that are.
-}
takesLike : Type -> Type -> State -> Bool
takesLike result kind state =
    case ( Solve.root kind state.arena, result ) of
        ( Function argument rest, Named name _ ) ->
            case Solve.root argument state.arena of
                Named found _ ->
                    found == name || takesLike result rest state

                _ ->
                    takesLike result rest state

        _ ->
            False


resultOf : Type -> State -> Type
resultOf kind state =
    case Solve.root kind state.arena of
        Function _ result ->
            resultOf result state

        found ->
            found


entryOfName : Reference -> State -> Maybe Entry
entryOfName target state =
    case target of
        Resolved.Local id ->
            case entryOf id state of
                Nothing ->
                    state.module_.signatures |> Dict.get id |> Maybe.map Declared

                found ->
                    found

        Resolved.Global info ->
            Just (Declared info.scheme)

        _ ->
            Nothing


{-| What this name gives: its value, and the fields of a record.
-}
valuesOf : State -> ( String, Reference ) -> List ( String, Type )
valuesOf state ( name, target ) =
    let
        with kind =
            case Solve.root kind state.arena of
                Record fields tail ->
                    ( name, kind )
                        :: (Solve.record fields tail state.arena
                                |> Tuple.first
                                |> Dict.toList
                                |> List.map (Tuple.mapFirst (\field_ -> name ++ "." ++ field_))
                           )

                _ ->
                    [ ( name, kind ) ]

        -- One that is general fits nearly everywhere, which says nothing.
        withOwn scheme =
            if List.isEmpty scheme.variables then
                with scheme.body

            else
                []
    in
    case entryOfName target state of
        Just (Single kind) ->
            with kind

        Just (General scheme) ->
            withOwn scheme

        Just (Declared scheme) ->
            withOwn scheme

        Nothing ->
            []


{-| Whether a value of this type can stand where that one is wanted. One whose own type is not known says nothing.
-}
canStandFor : Type -> State -> ( String, Type ) -> Bool
canStandFor wanted state ( _, kind ) =
    case Solve.root kind state.arena of
        Variable _ ->
            False

        Poison _ ->
            False

        found ->
            case Solve.unify wanted found state.arena of
                Ok _ ->
                    True

                Err _ ->
                    False



-- GROUPS AT THE TOP


{-| The groups that are done, the last first. `first` is the number of the next variable.
-}
type alias Done =
    { groups : List (Group Type)
    , variables : List VariableInfo
    , schemes : List ( Int, Scheme )
    , instantiations : List ( Int, List Type )
    , first : Int
    , module_ : Module
    }


{-| Nothing learned later changes a group, so its types are final at once.
-}
topGroup : Group () -> Done -> Done
topGroup item done =
    let
        ( typed, state ) =
            { arena = Solve.create done.first
            , entries = Dict.empty
            , written = []
            , gaps = []
            , given = []
            , taint = []
            , module_ = done.module_
            }
                |> group { level = 0, names = Dict.empty } item

        final =
            Solve.final (Solve.settled state.arena)

        module_ =
            List.foldr reportGap state state.gaps |> .module_
    in
    { groups = finishGroup final typed :: done.groups
    , variables = done.variables ++ Solve.free state.arena
    , schemes = state.entries |> Dict.foldl (\id entry all -> ( id, schemeOf final entry ) :: all) done.schemes
    , instantiations =
        state.given |> List.foldl (\( id, kinds ) all -> ( id, List.map final kinds ) :: all) done.instantiations
    , first = Solve.next state.arena
    , module_ = { module_ | top = keepTop item state.entries module_.top }
    }


keepTop : Group () -> Dict Int Entry -> Dict Int Entry -> Dict Int Entry
keepTop (Group { bindings }) entries top =
    let
        keep binder all =
            case Dict.get binder.id entries of
                Just entry ->
                    Dict.insert binder.id entry all

                Nothing ->
                    all
    in
    bindings |> List.concatMap (\(Binding { head }) -> boundBy head) |> List.foldl keep top


schemeOf : (Type -> Type) -> Entry -> Scheme
schemeOf final entry =
    case entry of
        Single kind ->
            { variables = [], body = final kind }

        General scheme ->
            { scheme | body = final scheme.body }

        Declared scheme ->
            scheme


{-| An operator is always given both sides, so what it stands for must take two arguments.
-}
operatorTargets : ResolvedModule -> Done -> Done
operatorTargets resolved done =
    let
        state =
            { arena = Solve.create done.first
            , entries = Dict.empty
            , written = []
            , gaps = []
            , given = []
            , taint = []
            , module_ = done.module_
            }

        last =
            resolved.operators |> Dict.foldl (\_ operator -> operatorTarget resolved operator) state
    in
    { done | variables = done.variables ++ Solve.free last.arena, module_ = last.module_ }


operatorTarget : ResolvedModule -> Resolved.Operator -> State -> State
operatorTarget resolved operator state =
    case operator.function of
        Resolved.Local id ->
            let
                ( kind, next ) =
                    case entryOf id state of
                        Just (Single single) ->
                            ( single, state )

                        Just (General scheme) ->
                            state |> openScheme 1 scheme |> Tuple.mapFirst Tuple.first

                        Just (Declared scheme) ->
                            state |> openScheme 1 scheme |> Tuple.mapFirst Tuple.first

                        Nothing ->
                            ( Poison [], state )
            in
            if takesTwo (Solve.root kind next.arena) next.arena then
                next

            else
                next |> reportOperator resolved operator (Solve.root kind next.arena)

        _ ->
            state


takesTwo : Type -> Arena -> Bool
takesTwo kind arena =
    case kind of
        Poison _ ->
            True

        Function _ rest ->
            case Solve.root rest arena of
                Function _ _ ->
                    True

                Poison _ ->
                    True

                _ ->
                    False

        _ ->
            False


reportOperator : ResolvedModule -> Resolved.Operator -> Type -> State -> State
reportOperator resolved operator kind state =
    let
        places =
            resolved.origins |> List.filter (\( key, _ ) -> key == OperatorKey operator.name)
    in
    case places of
        ( _, place ) :: _ ->
            state |> report "T001" place.range "function taking 2 arguments" (text kind state) |> Tuple.second

        [] ->
            state



-- VARIABLES


learned : Arena -> State -> State
learned arena state =
    { state | arena = arena }


newVariable : Constraint -> Bool -> Scope -> State -> ( Int, State )
newVariable constraint recordOnly scope state =
    let
        ( id, arena ) =
            state.arena |> Solve.fresh scope.level constraint recordOnly False
    in
    ( id, { state | arena = arena } )


fresh : Scope -> State -> ( Type, State )
fresh scope state =
    newVariable Unconstrained False scope state |> Tuple.mapFirst Variable


number : Scope -> State -> ( Type, State )
number scope state =
    newVariable Number False scope state |> Tuple.mapFirst Variable


{-| A record that has this field, and can have others.
-}
openRecord : Scope -> String -> Type -> State -> ( Type, State )
openRecord scope name kind state =
    newVariable Unconstrained True scope state
        |> Tuple.mapFirst (\rest -> Record (Dict.singleton name kind) (Just rest))


openScheme : Int -> Scheme -> State -> ( ( Type, List Type ), State )
openScheme level scheme state =
    let
        ( opened, arena ) =
            Solve.instantiate level scheme state.arena
    in
    ( opened, { state | arena = arena } )



-- ERRORS


inModule : (Module -> Module) -> State -> State
inModule change state =
    { state | module_ = change state.module_ }


addTaint : String -> List String -> List String
addTaint id taint =
    if List.member id taint then
        taint

    else
        id :: taint


report : String -> Range -> String -> String -> State -> ( String, State )
report code range expected found state =
    let
        module_ =
            state.module_

        ( id, reports ) =
            module_.reports |> Reports.report code range expected found []
    in
    ( id, { state | taint = addTaint id state.taint, module_ = { module_ | reports = reports } } )


text : Type -> State -> String
text kind state =
    let
        ( frozen, variables ) =
            Solve.frozen kind state.arena
    in
    TypeText.mono variables frozen


{-| All the errors that make this definition unreliable, as a type.
-}
tainted : State -> Type
tainted state =
    Poison (List.reverse state.taint)


{-| Requires two types to be equal, or reports it once and gives up on whatever the failure leaves unknown.
-}
require : Range -> Type -> Type -> State -> ( Bool, State )
require range expected actual state =
    case Solve.unify expected actual state.arena of
        Ok arena ->
            ( True, { state | arena = arena } )

        Err failure ->
            ( False, state |> mismatch range expected failure )


demand : Range -> Type -> Type -> State -> State
demand range expected actual state =
    case Solve.unify expected actual state.arena of
        Ok arena ->
            { state | arena = arena }

        Err failure ->
            state |> mismatch range expected failure


mismatch : Range -> Type -> Failure -> State -> State
mismatch range expected failure state =
    let
        ( id, next ) =
            case failure of
                Mismatch before after variables ->
                    case TypeText.monoAll variables (before :: after :: stillWanted before after) of
                        one :: other :: arguments ->
                            state
                                |> report "T001" range one other
                                |> Tuple.mapSecond (wants arguments)

                        _ ->
                            ( "", state )

                Infinite variable kind variables ->
                    state
                        |> report "T002"
                            range
                            "finite type"
                            (TypeText.monoAll variables [ Variable variable, kind ] |> String.join " = ")
    in
    next |> learned (Solve.poison [ id ] expected next.arena)


{-| What a function still has to be given before it can be of the kind that is expected, or nothing when that never
happens. Where a function is expected, one with more arguments may as well take too many.
-}
stillWanted : Type -> Type -> List Type
stillWanted expected found =
    let
        fits kind =
            case ( expected, kind ) of
                ( Named one _, Named other _ ) ->
                    one == other

                ( Tuple items, Tuple others ) ->
                    List.length items == List.length others

                ( Function _ _, _ ) ->
                    False

                ( _, Variable _ ) ->
                    True

                _ ->
                    expected == kind

        look given kind =
            case kind of
                Function argument result ->
                    if fits result then
                        List.reverse (argument :: given)

                    else
                        look (argument :: given) result

                _ ->
                    []
    in
    look [] found


wants : List String -> State -> State
wants arguments state =
    let
        module_ =
            state.module_
    in
    -- One of an unknown type is another mistake, which is told already.
    if List.isEmpty arguments || List.member "?" arguments then
        state

    else
        { state | module_ = { module_ | reports = Reports.advise (Suggestions.forMissing arguments) module_.reports } }


inherit : List String -> State -> State
inherit ids state =
    case ids of
        [] ->
            state

        _ ->
            { state | taint = ids |> List.foldl addTaint state.taint }
                |> inModule (\module_ -> { module_ | unknowns = ids |> List.foldl Set.insert module_.unknowns })


{-| A type that errors leave unknown, which makes whatever uses it unreliable as well.
-}
unlessBroken : Type -> Type -> State -> ( Type, State )
unlessBroken outermost kind state =
    case outermost of
        Poison ids ->
            ( outermost, state |> inherit ids )

        _ ->
            ( kind, state )


describeFields : Dict String Type -> String
describeFields fields =
    if Dict.isEmpty fields then
        "no fields"

    else
        "fields " ++ (Dict.keys fields |> List.map (\name -> "'" ++ name ++ "'") |> String.join ", ")


{-| The type of one field, learning that the record has it where that is still open. `target` is where the record is.
-}
field : Scope -> Range -> String -> Range -> Type -> State -> ( Type, State )
field scope target name range kind state =
    case Solve.root kind state.arena of
        Poison ids ->
            ( Poison ids, state |> inherit ids )

        Record fields tail ->
            let
                ( known, rest ) =
                    Solve.record fields tail state.arena
            in
            case ( Dict.get name known, rest ) of
                ( Just item, _ ) ->
                    ( item, state )

                ( Nothing, Extendable ) ->
                    state |> extend scope target name kind

                ( Nothing, Unknown ) ->
                    ( tainted state, state )

                _ ->
                    state
                        |> report "T003" range ("field '" ++ name ++ "'") (describeFields known)
                        |> Tuple.mapFirst (\id -> Poison [ id ])

        _ ->
            state |> extend scope target name kind


extend : Scope -> Range -> String -> Type -> State -> ( Type, State )
extend scope target name kind state =
    let
        ( item, next ) =
            fresh scope state

        ( wanted, after ) =
            openRecord scope name item next

        ( isFine, last ) =
            after |> require target wanted kind
    in
    if isFine then
        ( item, last )

    else
        ( tainted last, last )



-- USES


entryOf : Int -> State -> Maybe Entry
entryOf id state =
    case Dict.get id state.entries of
        Nothing ->
            Dict.get id state.module_.top

        found ->
            found


enter : Int -> Entry -> State -> State
enter id entry state =
    { state | entries = Dict.insert id entry state.entries }


{-| `place` is the number of the expression or pattern that uses a general value.
-}
instantiate : Scope -> Int -> Scheme -> State -> ( Type, State )
instantiate scope place scheme state =
    case scheme.variables of
        [] ->
            state |> unlessBroken scheme.body scheme.body

        _ ->
            let
                ( ( kind, arguments ), next ) =
                    openScheme scope.level scheme state
            in
            { next | given = ( place, arguments ) :: next.given } |> unlessBroken kind kind


reference : Scope -> Int -> Reference -> State -> ( Type, State )
reference scope place target state =
    case target of
        Resolved.Broken ids ->
            ( Poison ids, state |> inherit ids )

        -- Only a value can be a gap, and `checkOne` reads those.
        Resolved.Gap _ ->
            fresh scope state

        Resolved.Global info ->
            state |> instantiate scope place info.scheme

        Resolved.Local id ->
            case entryOf id state of
                Just (Single kind) ->
                    state |> unlessBroken (Solve.root kind state.arena) kind

                Just (General scheme) ->
                    state |> instantiate scope place scheme

                Just (Declared scheme) ->
                    state |> instantiate scope place scheme

                -- Its pattern was already reported, and so was not read.
                Nothing ->
                    ( Poison [], state )


{-| Where an imported value was declared, for errors that come from its type.
-}
declaredAt : Reference -> State -> List Related
declaredAt target state =
    case target of
        Resolved.Global info ->
            state.module_.context.origins
                |> Dict.get ( info.name.home.package, info.name.home.name )
                |> Maybe.andThen (Dict.get info.name.name)
                |> Maybe.map List.singleton
                |> Maybe.withDefault []

        _ ->
            []


language : State -> Language
language state =
    state.module_.context.language


plain : GlobalName -> Type
plain name =
    Named name []


literal : Scope -> Resolved.Literal -> State -> ( Type, State )
literal scope value state =
    case value of
        Resolved.Number digits ->
            if isWhole digits then
                number scope state

            else
                ( plain (language state).float, state )

        Resolved.Text _ ->
            ( plain (language state).string, state )

        Resolved.Character _ ->
            ( plain (language state).char, state )



-- PATTERNS


{-| The numbers of what a pattern or definition names.
-}
boundBy : Head t -> List Binder
boundBy head =
    case head of
        Resolved.Function binder _ ->
            [ binder ]

        Resolved.Destructure shape ->
            binders shape


binders : Pattern t -> List Binder
binders (Pattern _ _ _ form) =
    case form of
        Resolved.BindPattern binder ->
            [ binder ]

        Resolved.AliasPattern inner binder ->
            binders inner ++ [ binder ]

        Resolved.TuplePattern items ->
            items |> List.concatMap binders

        Resolved.ConstructorPattern _ items ->
            items |> List.concatMap binders

        Resolved.ConsPattern head tail ->
            binders head ++ binders tail

        Resolved.RecordPattern fields ->
            fields |> List.map Tuple.second

        _ ->
            []


patterns : Scope -> List (Pattern ()) -> List Type -> State -> ( List (Pattern Type), State )
patterns scope shapes kinds state =
    state |> each (\( shape, kind ) -> pattern scope shape kind) (List.map2 Tuple.pair shapes kinds)


pattern : Scope -> Pattern () -> Type -> State -> ( Pattern Type, State )
pattern scope (Pattern id range _ form) expected state =
    let
        made shape =
            Pattern id range expected shape

        -- What does not fit is unknown from here on.
        fits kind now =
            let
                ( isFine, next ) =
                    now |> require range expected kind
            in
            if isFine then
                ( expected, next )

            else
                ( tainted next, next )

        list item =
            Named (language state).list [ item ]
    in
    case form of
        Resolved.BindPattern binder ->
            ( made (Resolved.BindPattern binder), state |> enter binder.id (Single expected) )

        Resolved.WildcardPattern ->
            ( made Resolved.WildcardPattern, state )

        Resolved.LiteralPattern value ->
            let
                ( kind, next ) =
                    state |> literalPattern scope value

                ( own, last ) =
                    next |> fits kind
            in
            ( Pattern id range own (Resolved.LiteralPattern value), last )

        Resolved.UnitPattern ->
            state |> fits Unit |> Tuple.mapFirst (\own -> Pattern id range own Resolved.UnitPattern)

        Resolved.TuplePattern items ->
            let
                ( kinds, next ) =
                    state |> each (\_ now -> fresh scope now) items

                ( own, after ) =
                    next |> fits (Tuple kinds)
            in
            after
                |> patterns scope items kinds
                |> Tuple.mapFirst (Resolved.TuplePattern >> Pattern id range own)

        Resolved.NilPattern ->
            let
                ( kind, next ) =
                    fresh scope state
            in
            next |> fits (list kind) |> Tuple.mapFirst (\own -> Pattern id range own Resolved.NilPattern)

        Resolved.ConsPattern head tail ->
            let
                ( kind, next ) =
                    fresh scope state

                ( own, afterFits ) =
                    next |> fits (list kind)

                ( first, afterHead ) =
                    afterFits |> pattern scope head kind

                ( rest, last ) =
                    afterHead |> pattern scope tail (list kind)
            in
            ( Pattern id range own (Resolved.ConsPattern first rest), last )

        Resolved.RecordPattern [] ->
            let
                ( rest, next ) =
                    newVariable Unconstrained True scope state

                ( own, last ) =
                    next |> fits (Record Dict.empty (Just rest))
            in
            ( Pattern id range own (Resolved.RecordPattern []), last )

        Resolved.RecordPattern fields ->
            let
                bind ( name, binder ) now =
                    let
                        ( kind, next ) =
                            now |> field scope range name binder.range expected
                    in
                    next |> enter binder.id (Single kind)
            in
            ( made (Resolved.RecordPattern fields), fields |> List.foldl bind state )

        Resolved.AliasPattern inner binder ->
            state
                |> enter binder.id (Single expected)
                |> pattern scope inner expected
                |> Tuple.mapFirst (\part -> made (Resolved.AliasPattern part binder))

        Resolved.ConstructorPattern info arguments ->
            let
                ( kind, next ) =
                    state |> instantiate scope id info.scheme

                ( kinds, result ) =
                    argumentsOf (List.length arguments) kind

                ( own, after ) =
                    next |> fits result
            in
            after
                |> patterns scope arguments kinds
                |> Tuple.mapFirst (Resolved.ConstructorPattern info >> Pattern id range own)

        Resolved.BrokenPattern ids ->
            let
                next =
                    state |> inherit ids
            in
            ( made (Resolved.BrokenPattern ids), next |> learned (Solve.poison ids expected next.arena) )


{-| A whole number in a pattern is an Int, though in an expression it could be a Float.
-}
literalPattern : Scope -> Resolved.Literal -> State -> ( Type, State )
literalPattern scope value state =
    case value of
        Resolved.Number digits ->
            if isWhole digits then
                ( plain (language state).int, state )

            else
                literal scope value state

        _ ->
            literal scope value state


argumentsOf : Int -> Type -> ( List Type, Type )
argumentsOf count kind =
    case kind of
        Function argument rest ->
            if count > 0 then
                argumentsOf (count - 1) rest |> Tuple.mapFirst ((::) argument)

            else
                ( [], kind )

        _ ->
            ( [], kind )



-- EXPRESSIONS


typeOf : Expr Type -> Type
typeOf (Expr _ _ kind _) =
    kind


check : Scope -> Expr () -> Type -> State -> ( Expr Type, State )
check scope ((Expr _ _ _ form) as whole) expected state =
    case form of
        Resolved.Infix _ _ _ ->
            state |> chain scope [ Check whole expected ] []

        Resolved.If _ _ _ ->
            state |> chain scope [ Check whole expected ] []

        _ ->
            state |> checkOne scope whole expected


checkAll : Scope -> List (Expr ()) -> List Type -> State -> ( List (Expr Type), State )
checkAll scope items kinds state =
    state |> each (\( item, kind ) -> check scope item kind) (List.map2 Tuple.pair items kinds)


inferOne : Scope -> Expr () -> State -> ( Expr Type, State )
inferOne scope expr state =
    let
        ( kind, next ) =
            fresh scope state
    in
    next |> check scope expr kind


{-| `inferOne`, with the type that the expression had to have: its own can say less.
-}
inferred : Scope -> Expr () -> State -> ( ( Expr Type, Type ), State )
inferred scope expr state =
    let
        ( kind, next ) =
            fresh scope state
    in
    next |> check scope expr kind |> Tuple.mapFirst (\made -> ( made, kind ))


{-| `JoinInfix` and `JoinIf` put an expression together once its parts are done.
-}
type Work
    = Check (Expr ()) Type
    | JoinInfix Int Range Resolved.Operator Type Type
    | JoinIf Int Range Type


{-| Long chains of operators and of `else if` nest deeply on one side, so they wait in a list and not on the stack.
`made` has the parts that are done, the last first.
-}
chain : Scope -> List Work -> List (Expr Type) -> State -> ( Expr Type, State )
chain scope waiting made state =
    case ( waiting, made ) of
        ( (Check ((Expr id range _ form) as whole) expected) :: rest, _ ) ->
            case form of
                Resolved.Infix operator left right ->
                    let
                        ( kind, next ) =
                            state |> reference scope id operator.function

                        ( ( first, second, result ), after ) =
                            next |> splitTwo scope range kind
                    in
                    after
                        |> chain scope
                            (Check left first
                                :: Check right second
                                :: JoinInfix id range operator expected result
                                :: rest
                            )
                            made

                Resolved.If condition yes no ->
                    state
                        |> chain scope
                            (Check condition (plain (language state).bool)
                                :: Check yes expected
                                :: Check no expected
                                :: JoinIf id range expected
                                :: rest
                            )
                            made

                _ ->
                    let
                        ( one, next ) =
                            state |> checkOne scope whole expected
                    in
                    next |> chain scope rest (one :: made)

        ( (JoinInfix id range operator expected actual) :: rest, right :: left :: before ) ->
            state
                |> demand range expected actual
                |> chain scope rest (Expr id range actual (Resolved.Infix operator left right) :: before)

        ( (JoinIf id range expected) :: rest, no :: yes :: condition :: before ) ->
            state |> chain scope rest (Expr id range expected (Resolved.If condition yes no) :: before)

        ( _, one :: _ ) ->
            ( one, state )

        ( _, [] ) ->
            -- Every piece of work leaves something.
            ( Expr -1 (Syntax.Range 0 0 0 0 0 0) (Poison []) Resolved.Unit, state )


splitTwo : Scope -> Range -> Type -> State -> ( ( Type, Type, Type ), State )
splitTwo scope range kind state =
    case kind of
        Function first (Function second result) ->
            ( ( first, second, result ), state )

        _ ->
            case state |> split scope range 2 kind of
                ( ( [ first, second ], result ), next ) ->
                    ( ( first, second, result ), next )

                ( _, next ) ->
                    ( ( Poison [], Poison [], Poison [] ), next )


{-| The parameters and result of something called with `count` arguments.
-}
split : Scope -> Range -> Int -> Type -> State -> ( ( List Type, Type ), State )
split scope range count kind state =
    let
        notFunction now =
            let
                ( id, reported ) =
                    now |> report "T001" range ("function taking " ++ argumentText count) (text kind now)

                ( parameter, next ) =
                    fresh scope reported
            in
            ( parameter, Poison [ id ], next )

        step current now =
            case Solve.root current now.arena of
                Function argument rest ->
                    ( argument, rest, now )

                (Poison _) as unknown ->
                    -- The arguments are still checked, only not against anything.
                    let
                        ( parameter, next ) =
                            fresh scope now
                    in
                    ( parameter, unknown, next )

                (Variable _) as variable ->
                    let
                        ( isFine, ( argument, rest ), next ) =
                            now |> becomeFunction scope variable
                    in
                    if isFine then
                        ( argument, rest, next )

                    else
                        notFunction next

                _ ->
                    notFunction now

        go left current parameters now =
            if left == 0 then
                ( ( List.reverse parameters, current ), now )

            else
                let
                    ( parameter, rest, next ) =
                        step current now
                in
                go (left - 1) rest (parameter :: parameters) next
    in
    go count kind [] state


argumentText : Int -> String
argumentText count =
    if count == 1 then
        "1 argument"

    else
        String.fromInt count ++ " arguments"


writtenPart : Scope -> Expr () -> State -> ( Expr Type, State )
writtenPart scope ((Expr _ range _ _) as part) state =
    let
        ( kind, next ) =
            fresh scope state

        ( typed, last ) =
            next |> check scope part kind
    in
    ( typed, { last | written = ( range, kind ) :: last.written } )


{-| Looks at the values inside texts once nothing else can say more about their types. One that can be anything is a
text, and a number an Int.
-}
writtenValues : Int -> State -> State
writtenValues level state =
    let
        { int, float, char, string } =
            language state

        look ( range, kind ) now =
            case Solve.root kind now.arena of
                Named name [] ->
                    if List.member name [ string, int, float, char ] then
                        now

                    else
                        now |> unwritable range kind

                Variable _ ->
                    case now.arena |> Solve.isOpenAt level kind of
                        Just Number ->
                            now |> demand range (plain int) kind

                        Just _ ->
                            now |> demand range (plain string) kind

                        Nothing ->
                            if level == 0 then
                                now |> unwritable range kind

                            else
                                { now | written = ( range, kind ) :: now.written }

                Poison _ ->
                    now

                _ ->
                    now |> unwritable range kind
    in
    List.foldr look { state | written = [] } state.written


unwritable : Range -> Type -> State -> State
unwritable range kind state =
    let
        ( id, next ) =
            state |> report "T005" range "String, Int, Float or Char in a text" (text kind state)
    in
    next |> learned (Solve.poison [ id ] kind next.arena)


becomeFunction : Scope -> Type -> State -> ( Bool, ( Type, Type ), State )
becomeFunction scope variable state =
    let
        ( argument, next ) =
            fresh scope state

        ( result, after ) =
            fresh scope next
    in
    case Solve.unify variable (Function argument result) after.arena of
        Ok arena ->
            ( True, ( argument, result ), { after | arena = arena } )

        Err _ ->
            ( False, ( argument, result ), after )


checkOne : Scope -> Expr () -> Type -> State -> ( Expr Type, State )
checkOne scope (Expr id range _ form) expected state =
    let
        settle shape actual now =
            ( Expr id range actual shape, now |> demand range expected actual )

        made shape =
            Expr id range expected shape
    in
    case form of
        Resolved.Value ((Resolved.Gap names) as target) ->
            let
                ( kind, next ) =
                    fresh scope state
            in
            { next | gaps = ( range, kind, names ) :: next.gaps } |> settle (Resolved.Value target) kind

        Resolved.Value target ->
            let
                ( kind, next ) =
                    state |> reference scope id target
            in
            next |> settle (Resolved.Value target) kind

        Resolved.Literal value ->
            let
                ( kind, next ) =
                    state |> literal scope value
            in
            next |> settle (Resolved.Literal value) kind

        Resolved.TextWith shown parts ->
            let
                ( typed, last ) =
                    state |> each (writtenPart scope) parts
            in
            last |> settle (Resolved.TextWith shown typed) (plain (language state).string)

        Resolved.Unit ->
            state |> settle Resolved.Unit Unit

        Resolved.Tuple items ->
            state |> tuple scope id range items expected

        Resolved.ListOf items ->
            let
                list =
                    (language state).list

                checkItems kind now =
                    now |> each (\item -> check scope item kind) items
            in
            case Solve.root expected state.arena of
                Named name [ item ] ->
                    if name == list then
                        state |> checkItems item |> Tuple.mapFirst (Resolved.ListOf >> made)

                    else
                        state |> listOf scope id range items expected

                _ ->
                    state |> listOf scope id range items expected

        Resolved.Record fields ->
            state |> recordOf scope id range fields expected

        Resolved.Update target fields ->
            -- The target is written right after the opening brace, and its own range is not kept.
            let
                ( kind, next ) =
                    state |> reference scope id target

                one ( (At place name) as label, value ) now =
                    let
                        ( wanted, after ) =
                            now |> field scope range name place kind
                    in
                    after |> check scope value wanted |> Tuple.mapFirst (Tuple.pair label)

                ( parts, last ) =
                    next |> each one fields
            in
            last |> settle (Resolved.Update target parts) kind

        Resolved.Access target ((At place name) as label) ->
            let
                ( ( part, kind ), next ) =
                    state |> inferred scope target

                (Expr _ targetRange _ _) =
                    target

                ( actual, last ) =
                    next |> field scope targetRange name place kind
            in
            last |> settle (Resolved.Access part label) actual

        Resolved.Accessor ((At _ name) as label) ->
            let
                ( item, next ) =
                    fresh scope state

                ( whole, last ) =
                    next |> openRecord scope name item
            in
            last |> settle (Resolved.Accessor label) (Function whole item)

        Resolved.Negate inner ->
            let
                ( kind, next ) =
                    number scope state

                ( part, last ) =
                    next |> check scope inner kind
            in
            last |> settle (Resolved.Negate part) kind

        Resolved.Apply head arguments ->
            let
                ( shape, result, next ) =
                    state |> apply scope head arguments
            in
            next |> settle shape result

        Resolved.Lambda arguments body ->
            state |> lambda scope id range arguments body expected

        Resolved.Let groups body ->
            let
                ( typed, next ) =
                    state |> each (group scope) groups
            in
            next |> check scope body expected |> Tuple.mapFirst (Resolved.Let typed >> made)

        Resolved.Case subject branches ->
            let
                ( ( value, kind ), next ) =
                    state |> inferred scope subject

                branch ( shape, body ) now =
                    let
                        ( part, after ) =
                            now |> pattern scope shape kind
                    in
                    after |> check scope body expected |> Tuple.mapFirst (Tuple.pair part)
            in
            next |> each branch branches |> Tuple.mapFirst (Resolved.Case value >> made)

        Resolved.Then chosen step rest ->
            state |> thenStep scope ( id, range ) chosen ( step, rest ) expected

        -- These two are for `chain`.
        Resolved.Infix _ _ _ ->
            ( made Resolved.Unit, state )

        Resolved.If _ _ _ ->
            ( made Resolved.Unit, state )


{-| One step of a `do` and the rest of it, put together by the `andThen` of the module where the step's type is from.
What is wanted of the whole tells which type that is, else the step, else the rest.
-}
thenStep :
    Scope
    -> ( Int, Range )
    -> Resolved.Chosen ()
    -> ( Expr (), Expr () )
    -> Type
    -> State
    -> ( Expr Type, State )
thenStep scope ( id, range ) chosen ( (Expr _ stepRange _ _) as step, rest ) expected state =
    let
        whole ( function, made, after ) now =
            ( Resolved.Then { own = chosen.own, function = function, isPlain = chosen.isPlain } made after
                |> Expr id range expected
            , now
            )

        readRest wanted now =
            now |> check scope rest (Function wanted.value wanted.next)
    in
    case state |> chooseThen scope chosen expected of
        Fits wanted now ->
            let
                ( made, next ) =
                    now |> demand range expected wanted.whole |> check scope step wanted.step

                ( after, last ) =
                    next |> nameless chosen now (typeOf made) |> readRest wanted
            in
            last |> whole ( wanted.function, made, after )

        _ ->
            let
                ( ( made, kind ), next ) =
                    state |> inferred scope step

                joinedBy wanted now =
                    now |> demand stepRange wanted.step kind |> demand range expected wanted.whole
            in
            case next |> chooseThen scope chosen kind of
                Fits wanted now ->
                    let
                        ( after, last ) =
                            now |> joinedBy wanted |> readRest wanted
                    in
                    last |> whole ( wanted.function, made, after )

                other ->
                    let
                        ( value, start ) =
                            next |> fresh scope

                        ( result, ready ) =
                            start |> fresh scope

                        ( after, afterRest ) =
                            ready |> check scope rest (Function value result)

                        given problem now =
                            now
                                |> learned (now.arena |> Solve.poison [ problem ] expected)
                                |> whole ( Expr -1 stepRange (Poison [ problem ]) Resolved.Unit, made, after )
                    in
                    case ( other, afterRest |> chooseThen scope chosen result ) of
                        ( NotYet, Fits wanted now ) ->
                            now
                                |> demand range (Function value result) (Function wanted.value wanted.next)
                                |> joinedBy wanted
                                |> whole ( wanted.function, made, after )

                        ( Hurt problem, _ ) ->
                            afterRest |> given problem

                        ( _, Hurt problem ) ->
                            afterRest |> given problem

                        _ ->
                            let
                                ( problem, reported ) =
                                    afterRest |> noThen stepRange kind
                            in
                            reported |> given problem


{-| A step without a name that gives a value is a mistake of its own, so its error says how to name it.
-}
nameless : Resolved.Chosen () -> State -> Type -> State -> State
nameless chosen before kind state =
    let
        reports now =
            now.module_.reports

        isNew =
            List.length (reports state).errors > List.length (reports before).errors

        givesNothing =
            case Solve.root kind state.arena of
                Named _ arguments ->
                    case List.reverse arguments |> List.map (\given -> Solve.unify Unit given state.arena) of
                        (Err _) :: _ ->
                            False

                        _ ->
                            True

                _ ->
                    True
    in
    if not chosen.isPlain || not isNew || givesNothing then
        state

    else
        state
            |> inModule
                (\module_ ->
                    { module_
                        | reports =
                            module_.reports
                                |> Reports.advise nameIt
                    }
                )


nameIt : String
nameIt =
    "This step gives a value. Write NAME <- before it, or _ <- to leave the value."


{-| What the `andThen` of a type wants when it is used for one step: a function from `value` to `next`, and the step.
-}
type alias Wanted =
    { function : Expr Type, value : Type, next : Type, step : Type, whole : Type }


type Choice
    = Fits Wanted State
    | NotYet
    | Without
    | Hurt String


chooseThen : Scope -> Resolved.Chosen () -> Type -> State -> Choice
chooseThen scope chosen kind state =
    case Solve.root kind state.arena of
        Named name _ ->
            case thenOf chosen name state of
                Just target ->
                    state |> useThen scope chosen name target

                Nothing ->
                    Without

        Variable _ ->
            NotYet

        Poison (problem :: _) ->
            Hurt problem

        _ ->
            Without


{-| The function `andThen` of the module that has this type, or else of one that this module can use: `Task` has the one
for a type from `Platform`.
-}
thenOf : Resolved.Chosen () -> GlobalName -> State -> Maybe Reference
thenOf chosen name state =
    let
        { context } =
            state.module_

        at place =
            case Dict.get place context.dependencies of
                Just (Ready interface) ->
                    Dict.get "andThen" interface.values

                _ ->
                    Nothing

        isFor info =
            case info.scheme.body of
                Function _ (Function (Named found _) _) ->
                    found == name

                _ ->
                    False

        elsewhere () =
            context.dependencies |> Dict.keys |> List.filterMap at |> List.filter isFor |> List.head
    in
    if name.home == context.home then
        chosen.own

    else
        (case at ( name.home.package, name.home.name ) |> Maybe.map (\info -> ( isFor info, info )) of
            Just ( True, info ) ->
                Just info

            _ ->
                elsewhere ()
        )
            |> Maybe.map Resolved.Global


{-| A function of that name with another shape is no answer.
-}
useThen : Scope -> Resolved.Chosen () -> GlobalName -> Reference -> State -> Choice
useThen scope chosen name target state =
    let
        (Expr id range _ _) =
            chosen.function

        ( kind, next ) =
            state |> reference scope id target

        ( value, start ) =
            if chosen.isPlain then
                ( Unit, next )

            else
                next |> fresh scope

        ( result, ready ) =
            start |> fresh scope
    in
    case Solve.root kind next.arena of
        Function rest others ->
            case ( Solve.root others next.arena, ready.arena |> Solve.unify rest (Function value result) ) of
                ( Function step whole, Ok arena ) ->
                    case ( Solve.root step arena, Solve.root whole arena ) of
                        ( Named first _, Named second _ ) ->
                            if first == name && second == name then
                                { ready | arena = arena }
                                    |> Fits
                                        { function = Expr id range kind (Resolved.Value target)
                                        , value = value
                                        , next = result
                                        , step = step
                                        , whole = whole
                                        }

                            else
                                Without

                        _ ->
                            Without

                _ ->
                    Without

        _ ->
            Without


noThen : Range -> Type -> State -> ( String, State )
noThen range kind state =
    let
        { context } =
            state.module_

        advice =
            case Solve.root kind state.arena of
                Named { home, name } _ ->
                    if ( home.name, name ) == ( [ "Platform" ], "Task" ) then
                        importing [ "Task" ]

                    else if home == context.home then
                        "Give this module a function andThen for " ++ name ++ ", as Maybe has one."

                    else if Dict.member ( home.package, home.name ) context.dependencies then
                        String.join "." home.name ++ " has no andThen for this type, so it cannot be a step."

                    else
                        importing home.name

                Variable _ ->
                    "Nothing here says which type this is. Give the definition a signature."

                _ ->
                    "This cannot be a step."

        importing name =
            "Add this line to the imports: import " ++ String.join "." name
    in
    state
        |> report "T007" range "a step whose type has andThen, such as Task, Maybe or Result" (text kind state)
        |> Tuple.mapSecond
            (inModule (\module_ -> { module_ | reports = Reports.advise advice module_.reports }))


tuple : Scope -> Int -> Range -> List (Expr ()) -> Type -> State -> ( Expr Type, State )
tuple scope id range items expected state =
    let
        unread () =
            let
                ( parts, next ) =
                    state |> each (inferred scope) items

                actual =
                    Tuple (List.map Tuple.second parts)
            in
            ( Expr id range actual (Resolved.Tuple (List.map Tuple.first parts))
            , next |> demand range expected actual
            )
    in
    case Solve.root expected state.arena of
        Tuple kinds ->
            if List.length kinds == List.length items then
                state |> checkAll scope items kinds |> Tuple.mapFirst (Resolved.Tuple >> Expr id range expected)

            else
                unread ()

        _ ->
            unread ()


listOf : Scope -> Int -> Range -> List (Expr ()) -> Type -> State -> ( Expr Type, State )
listOf scope id range items expected state =
    let
        ( kind, next ) =
            fresh scope state

        ( parts, last ) =
            next |> each (\item -> check scope item kind) items

        actual =
            Named (language state).list [ kind ]
    in
    ( Expr id range actual (Resolved.ListOf parts), last |> demand range expected actual )


recordOf : Scope -> Int -> Range -> List ( Name, Expr () ) -> Type -> State -> ( Expr Type, State )
recordOf scope id range fields expected state =
    case knownFields fields expected state.arena of
        Just known ->
            let
                one ( (At _ name) as label, value ) now =
                    now
                        |> check scope value (known |> Dict.get name |> Maybe.withDefault (Poison []))
                        |> Tuple.mapFirst (Tuple.pair label)
            in
            state |> each one fields |> Tuple.mapFirst (Resolved.Record >> Expr id range expected)

        Nothing ->
            let
                one ( (At _ name) as label, value ) now =
                    now
                        |> inferred scope value
                        |> Tuple.mapFirst (\( part, kind ) -> ( ( label, part ), ( name, kind ) ))

                ( parts, next ) =
                    state |> each one fields

                actual =
                    Record (parts |> List.map Tuple.second |> Dict.fromList) Nothing
            in
            ( Expr id range actual (Resolved.Record (List.map Tuple.first parts))
            , next |> demand range expected actual
            )


{-| The fields that a record must have, when it has all of them and no others.
-}
knownFields : List ( Name, Expr () ) -> Type -> Arena -> Maybe (Dict String Type)
knownFields fields expected arena =
    case Solve.root expected arena of
        Record wanted tail ->
            let
                ( known, rest ) =
                    Solve.record wanted tail arena
            in
            if
                (rest == None)
                    && (Dict.size known == List.length fields)
                    && List.all (\( At _ name, _ ) -> Dict.member name known) fields
            then
                Just known

            else
                Nothing

        _ ->
            Nothing


apply :
    Scope
    -> Expr ()
    -> List (Expr ())
    -> State
    -> ( Resolved.Form Type, Type, State )
apply scope ((Expr _ headRange _ headForm) as head) arguments state =
    let
        ( ( function, kind ), next ) =
            state |> inferred scope head

        ( ( parameters, result ), after ) =
            next |> split scope headRange (List.length arguments) kind

        related =
            case headForm of
                Resolved.Value target ->
                    declaredAt target state

                _ ->
                    []

        one ( item, parameter ) now =
            now |> checkArgument scope related item parameter

        ( parts, last ) =
            after |> each one (List.map2 Tuple.pair arguments parameters)
    in
    ( Resolved.Apply function parts, result, last )


{-| Checks an argument, adding where the function came from to an error about the argument as a whole.
-}
checkArgument : Scope -> List Related -> Expr () -> Type -> State -> ( Expr Type, State )
checkArgument scope related ((Expr _ range _ _) as item) expected state =
    let
        ( part, next ) =
            state |> check scope item expected

        before =
            List.length state.module_.reports.errors

        after =
            List.length next.module_.reports.errors
    in
    if List.isEmpty related || before == after then
        ( part, next )

    else
        ( part
        , next
            |> inModule
                (\module_ -> { module_ | reports = module_.reports |> Reports.relate (after - before) range related })
        )


{-| As many parameters as the expected type has are read from it, so that their uses are checked against it.
-}
lambda :
    Scope
    -> Int
    -> Range
    -> List (Pattern ())
    -> Expr ()
    -> Type
    -> State
    -> ( Expr Type, State )
lambda scope id range arguments body expected state =
    let
        take remaining kind taken now =
            case remaining of
                [] ->
                    ( Just ( List.reverse taken, kind ), now )

                _ :: rest ->
                    case Solve.root kind now.arena of
                        Function parameter result ->
                            take rest result (parameter :: taken) now

                        Variable _ ->
                            let
                                ( isFine, ( parameter, result ), next ) =
                                    now |> becomeFunction scope kind
                            in
                            if isFine then
                                take rest result (parameter :: taken) next

                            else
                                ( Nothing, next )

                        _ ->
                            ( Nothing, now )
    in
    case take arguments expected [] state of
        ( Just ( kinds, result ), next ) ->
            let
                ( shapes, after ) =
                    next |> patterns scope arguments kinds
            in
            after |> check scope body result |> Tuple.mapFirst (Resolved.Lambda shapes >> Expr id range expected)

        ( Nothing, next ) ->
            let
                ( kinds, after ) =
                    next |> each (\_ now -> fresh scope now) arguments

                ( shapes, afterShapes ) =
                    after |> patterns scope arguments kinds

                ( ( part, result ), last ) =
                    afterShapes |> inferred scope body

                actual =
                    arrows kinds result
            in
            ( Expr id range actual (Resolved.Lambda shapes part), last |> demand range expected actual )



-- DEFINITIONS


{-| What is known of a definition before its body is read: the type and scope from its signature, a type that is still
to be found, or its pattern with such a type.
-}
type Prepared
    = Signed Defined Type Scope
    | SignedAtTop Defined Scheme
    | Unsigned Defined Type
    | Shaped (Pattern Type) Type


{-| The name of a definition and its parameters.
-}
type alias Defined =
    ( Binder, List (Pattern ()) )


group : Scope -> Group () -> State -> ( Group Type, State )
group outer (Group item) state =
    let
        inner =
            { outer | level = outer.level + 1 }

        ( prepared, ready ) =
            { state | taint = [] } |> each (prepare outer inner) item.bindings

        all =
            List.map2 Tuple.pair item.bindings prepared

        ( others, read ) =
            ready |> each (binding inner) (all |> List.filter (Tuple.second >> isSigned >> not))

        certain =
            read |> writtenValues outer.level

        settled =
            item.bindings
                |> List.concatMap (\(Binding { head }) -> boundBy head)
                |> List.foldl (settleBinder outer (List.reverse certain.taint)) certain

        ( signed, last ) =
            settled
                |> each (binding inner) (all |> List.filter (Tuple.second >> isSigned))
                |> Tuple.mapSecond (writtenValues outer.level)
    in
    ( Group { recursive = item.recursive, bindings = inOrder (List.map isSigned prepared) signed others }
    , { last | taint = state.taint }
    )


isSigned : Prepared -> Bool
isSigned prepared =
    case prepared of
        Signed _ _ _ ->
            True

        SignedAtTop _ _ ->
            True

        _ ->
            False


{-| The definitions as they were written, from those with a signature and the others. Those with one are read last: by
then the others are general, and can be used at the types that it names.
-}
inOrder : List Bool -> List item -> List item -> List item
inOrder signs signed others =
    case ( signs, signed, others ) of
        ( True :: rest, first :: more, _ ) ->
            first :: inOrder rest more others

        ( False :: rest, _, first :: more ) ->
            first :: inOrder rest signed more

        _ ->
            []


prepare : Scope -> Scope -> Binding () -> State -> ( Prepared, State )
prepare outer inner (Binding item) before =
    let
        state =
            before |> inherit item.problems

        usable =
            if List.isEmpty item.problems then
                item.annotation

            else
                Nothing
    in
    case ( item.head, usable ) of
        ( Resolved.Function binder arguments, Just scheme ) ->
            if outer.level == 0 then
                ( SignedAtTop ( binder, arguments ) scheme, state |> enter binder.id (Declared scheme) )

            else
                state |> prepareSigned outer { inner | level = inner.level + 1 } item.names ( binder, arguments ) scheme

        ( Resolved.Function binder arguments, Nothing ) ->
            let
                ( kind, next ) =
                    fresh inner state
            in
            ( Unsigned ( binder, arguments ) kind, next |> enter binder.id (Single kind) )

        ( Resolved.Destructure shape, _ ) ->
            let
                ( kind, next ) =
                    fresh inner state
            in
            next |> pattern inner shape kind |> Tuple.mapFirst (\part -> Shaped part kind)


{-| A signature inside another definition can use the variables that the signatures around it name.
-}
prepareSigned : Scope -> Scope -> Dict Int String -> Defined -> Scheme -> State -> ( Prepared, State )
prepareSigned outer scope names (( binder, _ ) as defined) scheme state =
    let
        named variable =
            Dict.get variable.id names
                |> Maybe.andThen (\name -> Dict.get name scope.names)
                |> Maybe.map (Tuple.pair variable.id)

        ( ( expected, replacements ), arena ) =
            Solve.skolemiseUsing scope.level (List.filterMap named scheme.variables) scheme state.arena

        add ( id, kind ) found =
            case Dict.get id names of
                Just name ->
                    Dict.insert name kind found

                Nothing ->
                    found

        general =
            Solve.generalise outer.level expected arena
    in
    ( Signed defined expected { scope | names = replacements |> List.foldl add scope.names }
    , state |> learned arena |> enter binder.id (General general) |> quantify binder.id general
    )


quantify : Int -> Scheme -> State -> State
quantify id scheme state =
    let
        variables =
            scheme.variables |> List.map .id
    in
    state |> inModule (\module_ -> { module_ | quantifiers = ( id, variables ) :: module_.quantifiers })


binding : Scope -> ( Binding (), Prepared ) -> State -> ( Binding Type, State )
binding inner ( Binding item, prepared ) state =
    let
        done head body scope now =
            now
                |> each (checkCondition scope (typeOf body)) item.conditions
                |> Tuple.mapFirst
                    (\conditions ->
                        Binding
                            { id = item.id
                            , range = item.range
                            , head = head
                            , body = body
                            , annotation = item.annotation
                            , names = item.names
                            , problems = item.problems
                            , written = item.written
                            , rules = item.rules
                            , conditions = conditions
                            }
                    )

        function ( binder, arguments ) scope kind now =
            let
                ( ( shapes, body ), next ) =
                    now |> define scope arguments item.body kind
            in
            next |> done (Resolved.Function binder shapes) body scope
    in
    case prepared of
        Signed defined kind scope ->
            state |> function defined scope kind

        SignedAtTop defined scheme ->
            let
                ( ( kind, scope ), next ) =
                    state
                        |> openTopSignature { inner | level = inner.level + 1 }
                            item.names
                            (Tuple.first defined)
                            scheme
            in
            next |> function defined scope kind

        Unsigned defined kind ->
            state |> function defined inner kind

        Shaped shape kind ->
            let
                ( body, next ) =
                    state |> check inner item.body kind
            in
            next |> done (Resolved.Destructure shape) body inner


openTopSignature : Scope -> Dict Int String -> Binder -> Scheme -> State -> ( ( Type, Scope ), State )
openTopSignature scope names binder scheme state =
    let
        ( ( kind, variables ), arena ) =
            Solve.skolemise scope.level scheme state.arena

        named variable opened =
            Dict.get variable.id names |> Maybe.map (\name -> ( name, opened ))

        idOf opened =
            case opened of
                Variable id ->
                    Just id

                _ ->
                    Nothing

        next =
            state
                |> learned arena
                |> inModule
                    (\module_ ->
                        { module_
                            | quantifiers = ( binder.id, List.filterMap idOf variables ) :: module_.quantifiers
                        }
                    )
    in
    ( ( kind
      , { scope
            | names = List.map2 named scheme.variables variables |> List.filterMap identity |> Dict.fromList
        }
      )
    , next
    )


checkCondition : Scope -> Type -> Resolved.Condition () -> State -> ( Resolved.Condition Type, State )
checkCondition scope result (Resolved.Condition item) state =
    let
        ready =
            case item.result of
                Just binder ->
                    state |> enter binder.id (Single result)

                Nothing ->
                    state
    in
    ready
        |> check scope item.body (plain (language state).bool)
        |> Tuple.mapFirst
            (\body -> Resolved.Condition { kind = item.kind, range = item.range, body = body, result = item.result })


define :
    Scope
    -> List (Pattern ())
    -> Expr ()
    -> Type
    -> State
    -> ( ( List (Pattern Type), Expr Type ), State )
define scope arguments body expected state =
    let
        walk remaining kind shapes now =
            case remaining of
                [] ->
                    now |> check scope body kind |> Tuple.mapFirst (\part -> ( List.reverse shapes, part ))

                shape :: rest ->
                    let
                        ( ( parameter, result ), next ) =
                            now |> parameterOf scope shape kind

                        ( part, last ) =
                            next |> pattern scope shape parameter
                    in
                    walk rest result (part :: shapes) last
    in
    walk arguments expected [] state


parameterOf : Scope -> Pattern () -> Type -> State -> ( ( Type, Type ), State )
parameterOf scope (Pattern _ range _ _) kind state =
    case Solve.root kind state.arena of
        Function parameter result ->
            ( ( parameter, result ), state )

        (Poison _) as unknown ->
            fresh scope state |> Tuple.mapFirst (\parameter -> ( parameter, unknown ))

        _ ->
            let
                ( parameter, next ) =
                    fresh scope state

                ( result, after ) =
                    fresh scope next

                ( isFine, last ) =
                    after |> require range kind (Function parameter result)
            in
            if isFine then
                ( ( parameter, result ), last )

            else
                fresh scope last |> Tuple.mapFirst (\other -> ( other, tainted last ))


settleBinder : Scope -> List String -> Binder -> State -> State
settleBinder outer problems binder state =
    case Dict.get binder.id state.entries of
        Just (Single kind) ->
            if List.isEmpty problems then
                let
                    general =
                        Solve.generalise outer.level kind state.arena
                in
                state |> enter binder.id (General general) |> quantify binder.id general

            else
                state |> enter binder.id (Single (Poison problems))

        _ ->
            state



-- WRITING THE FINAL TYPES INTO THE TREE


finishGroup : (Type -> Type) -> Group Type -> Group Type
finishGroup final (Group item) =
    Group { item | bindings = item.bindings |> List.map (finishBinding final) }


{-| A value in a text as a text, by the function for its type.
-}
asText : Resolved.Shown -> Expr Type -> Expr Type
asText shown ((Expr id range kind _) as part) =
    let
        by function =
            case function of
                Resolved.Global info ->
                    case info.scheme.body of
                        Function _ result ->
                            Resolved.Apply (Expr id range info.scheme.body (Resolved.Value function)) [ part ]
                                |> Expr id range result

                        _ ->
                            part

                _ ->
                    part
    in
    case kind of
        Named { name } [] ->
            case name of
                "Int" ->
                    by shown.int

                "Float" ->
                    by shown.float

                "Char" ->
                    by shown.char

                _ ->
                    part

        _ ->
            part


{-| The texts as one, joined from the last on.
-}
joined : Resolved.Shown -> Expr Type -> Type -> List (Expr Type) -> Expr Type
joined shown (Expr id range _ _) kind parts =
    let
        function =
            Expr id range (Function kind (Function kind kind)) (Resolved.Value shown.join)

        join part rest =
            Expr id range kind (Resolved.Apply function [ part, rest ])
    in
    case List.reverse parts of
        [] ->
            Expr id range kind (Resolved.Literal (Resolved.Text ""))

        last :: before ->
            List.foldl join last before


finishBinding : (Type -> Type) -> Binding Type -> Binding Type
finishBinding final (Binding item) =
    let
        one (Resolved.Condition part) =
            Resolved.Condition { part | body = finish final part.body }
    in
    Binding
        { item
            | head =
                case item.head of
                    Resolved.Function binder shapes ->
                        Resolved.Function binder (shapes |> List.map (finishPattern final))

                    Resolved.Destructure shape ->
                        Resolved.Destructure (finishPattern final shape)
            , body = finish final item.body
            , conditions = item.conditions |> List.map one
        }


finishPattern : (Type -> Type) -> Pattern Type -> Pattern Type
finishPattern final (Pattern id range kind form) =
    let
        part =
            finishPattern final
    in
    Pattern id
        range
        (final kind)
        (case form of
            Resolved.ConstructorPattern info items ->
                Resolved.ConstructorPattern info (List.map part items)

            Resolved.TuplePattern items ->
                Resolved.TuplePattern (List.map part items)

            Resolved.ConsPattern head tail ->
                Resolved.ConsPattern (part head) (part tail)

            Resolved.AliasPattern inner binder ->
                Resolved.AliasPattern (part inner) binder

            _ ->
                form
        )


finish : (Type -> Type) -> Expr Type -> Expr Type
finish final ((Expr id range kind form) as whole) =
    let
        part =
            finish final

        named ( label, value ) =
            ( label, part value )

        made =
            Expr id range (final kind)
    in
    case form of
        Resolved.Infix _ _ _ ->
            finishChain final [ Visit whole ] []

        Resolved.If _ _ _ ->
            finishChain final [ Visit whole ] []

        Resolved.Tuple items ->
            made (Resolved.Tuple (List.map part items))

        Resolved.ListOf items ->
            made (Resolved.ListOf (List.map part items))

        Resolved.TextWith shown parts ->
            parts |> List.map (part >> asText shown) |> joined shown whole (final kind)

        -- The rest is a function already, and so this is what one would write without `do`.
        Resolved.Then chosen step rest ->
            made (Resolved.Apply (part chosen.function) [ part rest, part step ])

        Resolved.Record fields ->
            made (Resolved.Record (List.map named fields))

        Resolved.Update target fields ->
            made (Resolved.Update target (List.map named fields))

        Resolved.Access target label ->
            made (Resolved.Access (part target) label)

        Resolved.Apply head arguments ->
            made (Resolved.Apply (part head) (List.map part arguments))

        Resolved.Negate inner ->
            made (Resolved.Negate (part inner))

        Resolved.Lambda arguments body ->
            made (Resolved.Lambda (List.map (finishPattern final) arguments) (part body))

        Resolved.Let groups body ->
            made (Resolved.Let (List.map (finishGroup final) groups) (part body))

        Resolved.Case subject branches ->
            made
                (Resolved.Case (part subject)
                    (branches |> List.map (\( shape, body ) -> ( finishPattern final shape, part body )))
                )

        _ ->
            made form


{-| `Put` goes back to an expression whose parts are finished.
-}
type Step
    = Visit (Expr Type)
    | Put (Expr Type)


finishChain : (Type -> Type) -> List Step -> List (Expr Type) -> Expr Type
finishChain final steps made =
    case ( steps, made ) of
        ( (Visit ((Expr _ _ _ form) as whole)) :: rest, _ ) ->
            case form of
                Resolved.Infix _ left right ->
                    finishChain final (Visit left :: Visit right :: Put whole :: rest) made

                Resolved.If condition yes no ->
                    finishChain final (Visit condition :: Visit yes :: Visit no :: Put whole :: rest) made

                _ ->
                    finishChain final rest (finish final whole :: made)

        ( (Put (Expr id range kind (Resolved.Infix operator _ _))) :: rest, right :: left :: before ) ->
            finishChain final rest (Expr id range (final kind) (Resolved.Infix operator left right) :: before)

        ( (Put (Expr id range kind _)) :: rest, no :: yes :: condition :: before ) ->
            finishChain final rest (Expr id range (final kind) (Resolved.If condition yes no) :: before)

        ( _, one :: _ ) ->
            one

        ( _, [] ) ->
            Expr -1 (Syntax.Range 0 0 0 0 0 0) (Poison []) Resolved.Unit
