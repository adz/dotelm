module Lower exposing (Source, lower)

{-| Turns a checked module into core. It trusts the checker and never infers anything again. Where the checker turns
out to be wrong it leaves a mark that says so, and then there is no module.

Sites, locals and type variables are numbered in the order they are made, so each step hands on a state.

-}

import Checked
    exposing
        ( GlobalName
        , Interface
        , ModuleId
        , Scheme
        , Type(..)
        , TypeInfo
        , ValueInfo
        , VariableInfo
        , distinct
        , each
        , typeName
        )
import Context exposing (Language)
import Core
import Dict exposing (Dict)
import Infer exposing (Typed)
import Meanings exposing (Gift, Meanings)
import Numbers
import RecordRules
import Resolved exposing (Binder, Reference)
import Set exposing (Set)
import Syntax exposing (ConditionKind(..), Name, Range(..))
import Types exposing (mentioned, split, substitute, unknown)


{-| A module without errors. `interfaces` has what other modules offer, and `types` the module's own.
-}
type alias Source =
    { home : ModuleId
    , text : String
    , language : Language
    , meanings : Meanings
    , interfaces : Dict ( String, List String ) Interface
    , types : Dict String TypeInfo
    , typed : Typed
    , contract : Interface
    }


{-| The source with its lists as dictionaries.
-}
type alias Tables =
    { source : Source
    , variables : Dict Int VariableInfo
    , schemes : Dict Int Scheme
    , quantifiers : Dict Int (List Int)
    , instantiations : Dict Int (List Type)
    }


{-| What a name in the checked tree has become. `General` is a function, compiled once for every type it is used at.
Uses without types are its own, inside its group. `Value` has type variables: its uses ask for the types they
need, and each gets a binding of its own, evaluated once. It has the number of its `Wanted`.
-}
type Entry
    = Plain Int
    | General Int (List Int)
    | Value Int (Set Int) (List Int)
    | Top GlobalName (List Int)


{-| `copies` has the newest first. `shared` is for uses at types that only exist further in. It is evaluated again for
each of them.
-}
type alias Wanted =
    { copies : List ( List Type, Int ), shared : Maybe Int }


{-| `visible` has the type variables that mean something here.
-}
type alias Scope =
    { entries : Dict Int Entry, types : Dict Int Type, visible : Set Int }


type alias State =
    { sites : List Range
    , siteCount : Int
    , locals : Int
    , variables : Int
    , externals : Dict String Scheme
    , wanted : Dict Int Wanted
    }


type alias Expr =
    Resolved.Expr Type


type alias Pattern =
    Resolved.Pattern Type


type alias Binding =
    Resolved.Binding Type


{-| One line of a match that has not been decided yet: the tests still to pass, what is bound so far, and its branch.
-}
type alias Row =
    { tests : List ( Core.Place, Pattern ), bound : Dict Int Core.Place, branch : Int }


site : Range -> State -> ( Int, State )
site range state =
    ( state.siteCount, { state | sites = range :: state.sites, siteCount = state.siteCount + 1 } )


newLocal : State -> ( Int, State )
newLocal state =
    ( state.locals, { state | locals = state.locals + 1 } )


make : Type -> Range -> Core.Form -> State -> ( Core.Expr, State )
make kind range form state =
    let
        ( place, after ) =
            site range state
    in
    ( Core.Expr kind place form, after )


{-| A new expression at the site of another.
-}
like : Core.Expr -> Type -> Core.Form -> Core.Expr
like (Core.Expr _ place _) kind form =
    Core.Expr kind place form


typeOf : Core.Expr -> Type
typeOf (Core.Expr kind _ _) =
    kind



-- TYPES


{-| Nothing depends on a variable that no definition quantifies, so any type that satisfies it will do.
-}
settled : Tables -> Int -> Type
settled tables id =
    case Dict.get id tables.variables of
        Just info ->
            if info.recordOnly then
                Record Dict.empty Nothing

            else
                case info.constraint of
                    Checked.Unconstrained ->
                        Unit

                    Checked.Number ->
                        Named tables.source.language.int []

                    Checked.Comparable ->
                        Named tables.source.language.int []

                    Checked.Appendable ->
                        Named tables.source.language.string []

                    Checked.CompAppend ->
                        Named tables.source.language.string []

        Nothing ->
            Unit


typeIn : Tables -> Scope -> Type -> Type
typeIn tables scope kind =
    kind
        |> substitute
            (\id ->
                case Dict.get id scope.types of
                    Just known ->
                        known

                    Nothing ->
                        settled tables id
            )


{-| Gives a definition's variables names of their own in core.
-}
quantify : Tables -> Scope -> List Int -> State -> ( ( List VariableInfo, Scope ), State )
quantify tables scope ids state =
    let
        ( quantified, after ) =
            state |> each (variable tables) ids

        numbers =
            quantified |> List.map .id
    in
    ( ( quantified
      , { scope
            | types = List.map2 (named tables) ids numbers |> List.foldl insertPair scope.types
            , visible = numbers |> List.foldl Set.insert scope.visible
        }
      )
    , after
    )


named : Tables -> Int -> Int -> ( Int, Type )
named tables id number =
    if Dict.member id tables.variables then
        ( id, Variable number )

    else
        ( id, unknown "nothing is known of a type variable" )


variable : Tables -> Int -> State -> ( VariableInfo, State )
variable tables id state =
    let
        info =
            Dict.get id tables.variables
                |> Maybe.withDefault { id = id, constraint = Checked.Unconstrained, recordOnly = False }
    in
    ( { info | id = state.variables }, { state | variables = state.variables + 1 } )


insertPair : ( comparable, item ) -> Dict comparable item -> Dict comparable item
insertPair ( key, item ) all =
    Dict.insert key item all


quantifiersOf : Tables -> Int -> List Int
quantifiersOf tables binding =
    Dict.get binding tables.quantifiers |> Maybe.withDefault []



-- NAMES


interfaceOf : Tables -> ModuleId -> Maybe Interface
interfaceOf tables home =
    Dict.get ( home.package, home.name ) tables.source.interfaces


casesOf : Tables -> GlobalName -> List Checked.ConstructorInfo
casesOf tables owner =
    let
        info =
            if owner.home == tables.source.home then
                Dict.get owner.name tables.source.types

            else
                interfaceOf tables owner.home |> Maybe.andThen (\offered -> Dict.get owner.name offered.types)
    in
    case info |> Maybe.map .shape of
        Just (Checked.Union cases) ->
            cases

        _ ->
            []


isBool : Tables -> GlobalName -> Bool
isBool tables name =
    name == tables.source.language.bool


constructor : ValueInfo -> GlobalName -> Int -> Core.Case
constructor info owner index =
    { owner = owner
    , index = index
    , name = info.name.name
    , arity = split info.scheme.body |> Tuple.first |> List.length
    }


enter : Int -> Entry -> Scope -> Scope
enter id entry scope =
    { scope | entries = Dict.insert id entry scope.entries }


{-| `id` is that of the expression, by which the types of its use are known.
-}
reference : Tables -> Scope -> Int -> Type -> Range -> Reference -> State -> ( Core.Expr, State )
reference tables scope id kind range target state =
    let
        given =
            Dict.get id tables.instantiations |> Maybe.withDefault [] |> List.map (typeIn tables scope)
    in
    case target of
        Resolved.Local binding ->
            case Dict.get binding scope.entries of
                Just entry ->
                    let
                        ( form, after ) =
                            entryForm tables scope given entry state
                    in
                    make kind range form after

                Nothing ->
                    make kind range (Core.Impossible "a name is used where it means nothing") state

        Resolved.Global info ->
            globalReference tables given info kind range state

        Resolved.Broken _ ->
            make kind range (Core.Impossible "a name is broken") state

        Resolved.Gap _ ->
            make kind range (Core.Impossible "a gap has no value") state


{-| Inside its own group a definition is used at its own types.
-}
entryForm : Tables -> Scope -> List Type -> Entry -> State -> ( Core.Form, State )
entryForm tables scope given entry state =
    let
        types quantified =
            if List.isEmpty given then
                quantified |> List.map (\id -> typeIn tables scope (Variable id))

            else
                given
    in
    case entry of
        Plain local ->
            ( Core.Local local [], state )

        General local quantified ->
            ( Core.Local local (types quantified), state )

        Top name quantified ->
            ( Core.Global name (types quantified), state )

        Value number visible quantified ->
            want number visible (types quantified) state


{-| Asks for a value at these types.
-}
want : Int -> Set Int -> List Type -> State -> ( Core.Form, State )
want number visible types state =
    case Dict.get number state.wanted of
        Just wanted ->
            wantFrom wanted number visible types state

        Nothing ->
            ( Core.Impossible "a value is asked for where it is not bound", state )


wantFrom : Wanted -> Int -> Set Int -> List Type -> State -> ( Core.Form, State )
wantFrom wanted number visible types state =
    let
        keep changed after =
            { after | wanted = Dict.insert number changed after.wanted }

        ( fresh, next ) =
            newLocal state

        isVisible =
            types |> List.foldl mentioned Set.empty |> Set.foldl (\id all -> all && Set.member id visible) True
    in
    if isVisible then
        case copyAt types wanted.copies of
            Just local ->
                ( Core.Local local [], state )

            Nothing ->
                ( Core.Local fresh [], next |> keep { wanted | copies = ( types, fresh ) :: wanted.copies } )

    else
        case wanted.shared of
            Just local ->
                ( Core.Local local types, state )

            Nothing ->
                ( Core.Local fresh types, next |> keep { wanted | shared = Just fresh } )


copyAt : List Type -> List ( List Type, Int ) -> Maybe Int
copyAt types copies =
    copies |> List.filter (\( known, _ ) -> known == types) |> List.head |> Maybe.map Tuple.second


globalReference : Tables -> List Type -> ValueInfo -> Type -> Range -> State -> ( Core.Expr, State )
globalReference tables given info kind range state =
    case info.kind of
        Checked.Definition ->
            make kind range (Core.Global info.name given) state

        Checked.External view ->
            case Dict.get view tables.source.meanings.gifts of
                Just gift ->
                    { state | externals = Dict.insert view gift.scheme state.externals }
                        |> givenExternal tables gift view kind range

                Nothing ->
                    { state | externals = Dict.insert view info.scheme state.externals }
                        |> make kind range (Core.External view given)

        Checked.Constructor owner index ->
            if isBool tables owner then
                make kind range (Core.Constant (Core.Bool (index == 0))) state

            else
                make kind range (constructed (constructor info owner index) kind) state

        Checked.RecordConstructor fields ->
            let
                ( form, after ) =
                    recordConstructor kind fields state
            in
            make kind range form after


{-| A constructor with the types of what it makes. Its scheme names variables in the order they appear, which need not
be the order of the type's parameters.
-}
constructed : Core.Case -> Type -> Core.Form
constructed item kind =
    case split kind of
        ( _, Named _ types ) ->
            Core.Constructor item types

        _ ->
            Core.Impossible ("the constructor " ++ item.name ++ " makes something else than a custom type")


{-| Its parts have the site that is made for the whole.
-}
recordConstructor : Type -> List String -> State -> ( Core.Form, State )
recordConstructor kind fields state =
    let
        count =
            List.length fields

        arguments =
            split kind |> Tuple.first |> List.take count

        ( parameters, after ) =
            state
                |> each
                    (\( name, argument ) before ->
                        newLocal before |> Tuple.mapFirst (\local -> { local = local, name = name, kind = argument })
                    )
                    (List.map2 Tuple.pair fields arguments)

        field parameter =
            ( parameter.name, Core.Expr parameter.kind state.siteCount (Core.Local parameter.local []) )

        whole =
            Core.Record (parameters |> List.map field)
    in
    if List.isEmpty fields then
        ( whole, after )

    else
        ( Core.Lambda parameters (Core.Expr (resultAfter count kind) state.siteCount whole), after )


resultAfter : Int -> Type -> Type
resultAfter count kind =
    case kind of
        Function _ rest ->
            if count > 0 then
                resultAfter (count - 1) rest

            else
                kind

        _ ->
            kind



-- GIFTS


{-| What temporary variables have turned out to be, and the number of the next one. They are apart from the variables
of the source.
-}
type alias Solution =
    { known : Dict Int Type, next : Int }


firstTemporary : Int
firstTemporary =
    1073741824


{-| A function that an external is given. A constructor gets a record's fields as arguments of their own. The name of a
record type makes one of its fields, and its type is a function from the record to itself.
-}
type alias Supplied =
    { given : Given, variables : List Type, kind : Type }


type Given
    = GivenDefinition (List Type -> Core.Form)
    | GivenConstructor (List Type -> Core.Form)
    | GivenRecord


{-| A scheme's variables as temporary ones, and its type with those.
-}
opened : Scheme -> Solution -> ( ( List Type, Type ), Solution )
opened scheme solution =
    let
        ids =
            scheme.variables |> List.map .id

        fresh =
            ids |> List.indexedMap (\index _ -> Variable (solution.next + index))

        replacing =
            List.map2 Tuple.pair ids fresh |> Dict.fromList
    in
    ( ( fresh
      , scheme.body |> substitute (\id -> Dict.get id replacing |> Maybe.withDefault (Variable id))
      )
    , { solution | next = solution.next + List.length ids }
    )


settle : Solution -> Type -> Type
settle solution kind =
    kind
        |> substitute
            (\id ->
                case Dict.get id solution.known of
                    Just found ->
                        settle solution found

                    Nothing ->
                        Variable id
            )


{-| Makes two types equal. The checker has already seen that they agree, so only temporary variables are solved.
-}
equate : Type -> Type -> Solution -> Solution
equate one other solution =
    let
        both items others =
            List.map2 Tuple.pair items others |> List.foldl (\( left, right ) -> equate left right) solution
    in
    case ( settle solution one, settle solution other ) of
        ( Variable id, right ) ->
            if id >= firstTemporary then
                solve id right solution

            else
                case right of
                    Variable another ->
                        if another >= firstTemporary then
                            solve another (Variable id) solution

                        else
                            solution

                    _ ->
                        solution

        ( left, Variable id ) ->
            if id >= firstTemporary then
                solve id left solution

            else
                solution

        ( Named _ items, Named _ others ) ->
            both items others

        ( Tuple items, Tuple others ) ->
            both items others

        ( Function argument result, Function otherArgument otherResult ) ->
            solution |> equate argument otherArgument |> equate result otherResult

        ( Record fields Nothing, Record others Nothing ) ->
            both (Dict.values fields) (Dict.values others)

        _ ->
            solution


solve : Int -> Type -> Solution -> Solution
solve id kind solution =
    if kind == Variable id then
        solution

    else
        { solution | known = Dict.insert id kind solution.known }


{-| Nothing depends on a temporary variable that is still open here.
-}
decided : Solution -> Type -> Type
decided solution kind =
    settle solution kind
        |> substitute
            (\id ->
                if id >= firstTemporary then
                    Unit

                else
                    Variable id
            )


{-| A function type in which each argument that is a record has become the record's fields.
-}
flattened : Type -> Type
flattened kind =
    case kind of
        Function (Record fields Nothing) result ->
            fields |> Dict.foldr (\_ field rest -> Function field rest) (flattened result)

        Function argument result ->
            Function argument (flattened result)

        _ ->
            kind


suppliedType : Supplied -> Type
suppliedType supplied =
    case supplied.given of
        GivenDefinition _ ->
            supplied.kind

        _ ->
            flattened supplied.kind


givenExternal : Tables -> Gift -> String -> Type -> Range -> State -> ( Core.Expr, State )
givenExternal tables gift view kind range state =
    let
        ( ( own, body ), opening ) =
            opened gift.scheme { known = Dict.empty, next = firstTemporary }

        ( functions, supplying ) =
            opening |> each (supply tables) gift.functions

        text =
            Named tables.source.language.string []

        whole =
            functions
                |> List.foldr (\supplied result -> Function (suppliedType supplied) result) kind
                |> (\inner ->
                        if gift.named then
                            Function text inner

                        else
                            inner
                   )

        solution =
            equate body whole supplying

        ( arguments, afterArguments ) =
            state |> each (givenArgument solution range) functions

        ( name, afterName ) =
            afterArguments |> make text range (Core.Constant (Core.Text (String.join "." tables.source.home.name)))

        ( head, afterHead ) =
            afterName |> make (decided solution whole) range (Core.External view (own |> List.map (decided solution)))
    in
    afterHead
        |> make kind
            range
            (Core.Apply head
                (if gift.named then
                    name :: arguments

                 else
                    arguments
                )
            )


supply : Tables -> ( Maybe ModuleId, String ) -> Solution -> ( Supplied, Solution )
supply tables ( other, name ) solution =
    let
        away =
            other
                |> Maybe.andThen
                    (\home ->
                        if home == tables.source.home then
                            Nothing

                        else
                            interfaceOf tables home
                    )
                |> Maybe.andThen (\offered -> Dict.get name offered.values)

        ( given, scheme ) =
            case away of
                Just info ->
                    ( GivenDefinition (Core.Global info.name), info.scheme )

                Nothing ->
                    localGiven tables name

        ( ( variables, kind ), after ) =
            opened scheme solution
    in
    ( { given = given, variables = variables, kind = kind }, after )


{-| A constructor, record type or function of the module itself.
-}
localGiven : Tables -> String -> ( Given, Scheme )
localGiven tables name =
    let
        casesIn info =
            case info.shape of
                Checked.Union cases ->
                    cases
                        |> List.filter (\item -> item.name.name == name)
                        |> List.map (\item -> ( info.name, item ))

                _ ->
                    []
    in
    case tables.source.types |> Dict.values |> List.concatMap casesIn |> List.head of
        Just ( owner, item ) ->
            ( GivenConstructor
                (Core.Constructor
                    { owner = owner, index = item.index, name = name, arity = List.length item.arguments }
                )
            , item.scheme
            )

        Nothing ->
            case ( recordNamed tables name, functionNamed tables name ) of
                ( Just scheme, _ ) ->
                    ( GivenRecord, scheme )

                ( Nothing, Just scheme ) ->
                    ( GivenDefinition (Core.Global { home = tables.source.home, name = name }), scheme )

                ( Nothing, Nothing ) ->
                    ( GivenDefinition (\_ -> Core.Impossible ("the module has no " ++ name ++ " to give"))
                    , { variables = [], body = Unit }
                    )


recordNamed : Tables -> String -> Maybe Scheme
recordNamed tables name =
    let
        found info =
            case info.shape of
                Checked.Alias (Record fields rest) ->
                    if info.name.name == name then
                        Just { variables = info.parameters, body = Function (Record fields rest) (Record fields rest) }

                    else
                        Nothing

                _ ->
                    Nothing
    in
    tables.source.types |> Dict.values |> List.filterMap found |> List.head


functionNamed : Tables -> String -> Maybe Scheme
functionNamed tables name =
    moduleHeads tables
        |> List.concatMap Tuple.second
        |> List.filter (\head -> head.binder.name == name)
        |> List.head
        |> Maybe.andThen (\head -> Dict.get head.binder.id tables.schemes)


givenArgument : Solution -> Range -> Supplied -> State -> ( Core.Expr, State )
givenArgument solution range supplied state =
    let
        kind =
            decided solution supplied.kind

        ( arguments, result ) =
            split kind

        plainly form =
            state |> make kind range (form (supplied.variables |> List.map (decided solution)))

        inParts bodyOf before =
            let
                ( parts, afterParts ) =
                    before |> each (givenPart range) (arguments |> List.indexedMap Tuple.pair)

                ( body, afterBody ) =
                    bodyOf (List.map Tuple.second parts) afterParts
            in
            afterBody |> make (flattened kind) range (Core.Lambda (parts |> List.concatMap Tuple.first) body)
    in
    case supplied.given of
        GivenDefinition form ->
            plainly form

        GivenConstructor form ->
            if suppliedType supplied == supplied.kind then
                plainly form

            else
                let
                    ( plain, afterPlain ) =
                        plainly form
                in
                afterPlain |> inParts (\items -> make result range (Core.Apply plain items))

        GivenRecord ->
            state
                |> inParts
                    (\items after ->
                        case items of
                            whole :: _ ->
                                ( whole, after )

                            [] ->
                                make result range (Core.Impossible "a record is made of fields") after
                    )


{-| The parameters for one argument, and the argument made of them.
-}
givenPart : Range -> ( Int, Type ) -> State -> ( ( List Core.Parameter, Core.Expr ), State )
givenPart range ( index, argument ) state =
    let
        parameter ( name, kind ) before =
            newLocal before |> Tuple.mapFirst (\local -> { local = local, name = name, kind = kind })

        use item before =
            before |> make item.kind range (Core.Local item.local [])
    in
    case argument of
        Record fields Nothing ->
            let
                ( parameters, afterParameters ) =
                    state |> each parameter (Dict.toList fields)

                ( uses, afterUses ) =
                    afterParameters |> each use parameters

                ( whole, after ) =
                    afterUses
                        |> make argument range (Core.Record (List.map2 Tuple.pair (List.map .name parameters) uses))
            in
            ( ( parameters, whole ), after )

        _ ->
            let
                ( item, afterItem ) =
                    state |> parameter ( "given" ++ String.fromInt index, argument )

                ( used, after ) =
                    afterItem |> use item
            in
            ( ( [ item ], used ), after )



-- APPLICATION


apply : Type -> Range -> Core.Expr -> List Core.Expr -> State -> ( Core.Expr, State )
apply kind range head arguments state =
    let
        (Core.Expr _ _ form) =
            head
    in
    case ( form, arguments ) of
        ( _, [] ) ->
            ( head, state )

        ( Core.Apply inner first, _ ) ->
            state |> make kind range (Core.Apply inner (first ++ arguments))

        ( Core.Lambda parameters (Core.Expr _ _ (Core.Record fields)), _ ) ->
            -- A record's constructor with all its arguments.
            if List.length fields == List.length arguments && areFields parameters fields then
                state |> make kind range (Core.Record (List.map2 Tuple.pair (List.map Tuple.first fields) arguments))

            else
                state |> make kind range (Core.Apply head arguments)

        _ ->
            state |> make kind range (Core.Apply head arguments)


areFields : List Core.Parameter -> List ( String, Core.Expr ) -> Bool
areFields parameters fields =
    case ( parameters, fields ) of
        ( [], [] ) ->
            True

        ( parameter :: otherParameters, ( _, Core.Expr _ _ (Core.Local local []) ) :: otherFields ) ->
            local == parameter.local && areFields otherParameters otherFields

        _ ->
            False



-- PATTERNS


constant : Resolved.Literal -> Core.Constant
constant value =
    case value of
        Resolved.Number digits ->
            Core.Number (Numbers.decimal digits)

        Resolved.Text text ->
            Core.Text text

        Resolved.Character character ->
            Core.Char character


{-| Moves everything that needs no test from the pending patterns to the bindings.
-}
simplify : Tables -> Scope -> Row -> Row
simplify tables scope row =
    let
        found =
            row.tests |> List.foldl (look tables scope) { row | tests = [] }
    in
    { found | tests = List.reverse found.tests }


look : Tables -> Scope -> ( Core.Place, Pattern ) -> Row -> Row
look tables scope ( place, pattern ) row =
    let
        (Resolved.Pattern _ _ patternType form) =
            pattern

        bind binder at found =
            { found | bound = Dict.insert binder.id at found.bound }

        inner stepOf items =
            items
                |> List.indexedMap (\index item -> partOf tables scope place (stepOf index) item)
                |> List.foldl (look tables scope) row

        tested =
            { row | tests = ( place, pattern ) :: row.tests }
    in
    case form of
        Resolved.BindPattern binder ->
            bind binder place row

        Resolved.WildcardPattern ->
            row

        Resolved.UnitPattern ->
            row

        Resolved.AliasPattern whole binder ->
            bind binder place row |> look tables scope ( place, whole )

        Resolved.TuplePattern items ->
            inner Core.Item items

        Resolved.RecordPattern fields ->
            fields
                |> List.foldl
                    (\( name, binder ) ->
                        bind binder
                            (Core.PartPlace place (Core.Label name) (typeIn tables scope (fieldType patternType name)))
                    )
                    row

        Resolved.ConstructorPattern info items ->
            case info.kind of
                Checked.Constructor owner index ->
                    if not (isBool tables owner) && List.length (casesOf tables owner) == 1 then
                        inner (Core.Argument (constructor info owner index)) items

                    else
                        tested

                _ ->
                    tested

        Resolved.LiteralPattern _ ->
            tested

        Resolved.NilPattern ->
            tested

        Resolved.ConsPattern _ _ ->
            tested

        Resolved.BrokenPattern _ ->
            tested


fieldType : Type -> String -> Type
fieldType kind name =
    case kind of
        Record fields _ ->
            Dict.get name fields |> Maybe.withDefault (unknown ("a record has no field " ++ name))

        _ ->
            unknown "a record pattern takes something else apart"


partOf : Tables -> Scope -> Core.Place -> Core.Step -> Pattern -> ( Core.Place, Pattern )
partOf tables scope place step item =
    let
        (Resolved.Pattern _ _ kind _) =
            item
    in
    ( Core.PartPlace place step (typeIn tables scope kind), item )


{-| Nothing for a pattern that needs no test, or is broken.
-}
testOf : Tables -> Pattern -> Maybe Core.Test
testOf tables (Resolved.Pattern _ _ _ form) =
    case form of
        Resolved.ConstructorPattern info _ ->
            case info.kind of
                Checked.Constructor owner index ->
                    if isBool tables owner then
                        Just (Core.ConstantTest (Core.Bool (index == 0)))

                    else
                        Just (Core.CaseTest (constructor info owner index))

                _ ->
                    Nothing

        Resolved.NilPattern ->
            Just Core.NilTest

        Resolved.ConsPattern _ _ ->
            Just Core.ConsTest

        Resolved.LiteralPattern value ->
            Just (Core.ConstantTest (constant value))

        _ ->
            Nothing


partsOf : Tables -> Scope -> Core.Place -> Pattern -> List ( Core.Place, Pattern )
partsOf tables scope place (Resolved.Pattern _ _ _ form) =
    case form of
        Resolved.ConstructorPattern info items ->
            case info.kind of
                Checked.Constructor owner index ->
                    items
                        |> List.indexedMap
                            (\number ->
                                partOf tables scope place (Core.Argument (constructor info owner index) number)
                            )

                _ ->
                    []

        Resolved.ConsPattern head tail ->
            [ partOf tables scope place Core.Head head, partOf tables scope place Core.Tail tail ]

        _ ->
            []


isComplete : Tables -> List Core.Test -> Bool
isComplete tables tests =
    case tests of
        (Core.CaseTest first) :: _ ->
            List.length tests == List.length (casesOf tables first.owner)

        (Core.ConstantTest (Core.Bool _)) :: _ ->
            List.length tests == 2

        (Core.ConstantTest _) :: _ ->
            False

        [] ->
            False

        _ ->
            List.length tests == 2


{-| Decides by the first test of the first row, which is the order the branches are written in. `bound` has the names
that each branch binds.
-}
decide : Tables -> Scope -> Dict Int (List Int) -> List Row -> Core.Tree
decide tables scope bound rows =
    case rows of
        [] ->
            Core.Stuck "no branch applies"

        first :: _ ->
            case first.tests of
                [] ->
                    leaf (Dict.get first.branch bound |> Maybe.withDefault []) first

                ( place, _ ) :: _ ->
                    decideAt tables scope bound place rows


leaf : List Int -> Row -> Core.Tree
leaf ids row =
    let
        found =
            ids |> List.filterMap (\id -> Dict.get id row.bound)
    in
    if List.length found == List.length ids then
        Core.Leaf row.branch found

    else
        Core.Stuck "a pattern does not say where one of its names is"


decideAt : Tables -> Scope -> Dict Int (List Int) -> Core.Place -> List Row -> Core.Tree
decideAt tables scope bound place rows =
    let
        here =
            rows |> List.map (\row -> ( row, patternAt place row.tests ))

        patterns =
            here |> List.filterMap Tuple.second

        found =
            patterns |> List.filterMap (testOf tables)

        tests =
            distinctTests found

        branch test =
            ( test, here |> List.filterMap (below tables scope place test) |> decide tables scope bound )

        others =
            here |> List.filter (\( _, pattern ) -> pattern == Nothing) |> List.map Tuple.first
    in
    if List.length found /= List.length patterns then
        Core.Stuck "a pattern is broken"

    else
        Core.Switch place
            (tests |> List.map branch)
            (if isComplete tables tests then
                Nothing

             else
                Just (decide tables scope bound others)
            )


{-| What is left of a row, with its pattern at a place, when a test succeeds there.
-}
below : Tables -> Scope -> Core.Place -> Core.Test -> ( Row, Maybe Pattern ) -> Maybe Row
below tables scope place test ( row, pattern ) =
    case pattern of
        Nothing ->
            Just row

        Just found ->
            if testOf tables found == Just test then
                { row
                    | tests =
                        partsOf tables scope place found
                            ++ (row.tests |> List.filter (\( at, _ ) -> at /= place))
                }
                    |> simplify tables scope
                    |> Just

            else
                Nothing


patternAt : Core.Place -> List ( Core.Place, Pattern ) -> Maybe Pattern
patternAt place tests =
    case tests of
        [] ->
            Nothing

        ( at, pattern ) :: rest ->
            if at == place then
                Just pattern

            else
                patternAt place rest


{-| The tests without repeats, each where it was first.
-}
distinctTests : List Core.Test -> List Core.Test
distinctTests tests =
    case tests of
        [] ->
            []

        test :: rest ->
            test :: distinctTests (rest |> List.filter (\other -> other /= test))


bindersOf : Pattern -> List ( Binder, Type )
bindersOf (Resolved.Pattern _ _ kind form) =
    case form of
        Resolved.BindPattern binder ->
            [ ( binder, kind ) ]

        Resolved.AliasPattern whole binder ->
            ( binder, kind ) :: bindersOf whole

        Resolved.TuplePattern items ->
            items |> List.concatMap bindersOf

        Resolved.ConstructorPattern _ items ->
            items |> List.concatMap bindersOf

        Resolved.ConsPattern head tail ->
            bindersOf head ++ bindersOf tail

        Resolved.RecordPattern fields ->
            fields |> List.map (\( name, binder ) -> ( binder, fieldType kind name ))

        _ ->
            []


{-| What a whole pattern is called, for whoever reads the program.
-}
nameOf : Pattern -> String
nameOf (Resolved.Pattern _ _ _ form) =
    case form of
        Resolved.BindPattern binder ->
            binder.name

        Resolved.AliasPattern _ binder ->
            binder.name

        _ ->
            "_"


{-| Where each name of a pattern is found in its subject, if the pattern always fits.
-}
places : Tables -> Scope -> Pattern -> Maybe (Dict Int Core.Place)
places tables scope pattern =
    let
        row =
            { tests = [ ( Core.SubjectPlace, pattern ) ], bound = Dict.empty, branch = 0 } |> simplify tables scope
    in
    if List.isEmpty row.tests then
        Just row.bound

    else
        Nothing


{-| A place read as an expression. It costs a few reads, so nothing is kept for names that are never used.
-}
read : Core.Expr -> Core.Place -> Core.Expr
read subject place =
    case place of
        Core.SubjectPlace ->
            subject

        Core.PartPlace inner step kind ->
            like subject kind (Core.Part (read subject inner) step)


plainLet : Int -> String -> Core.Expr -> Core.Expr -> Core.Expr
plainLet local name body rest =
    like rest (typeOf rest) (Core.Let (Core.Group False [ Core.Binding local name [] body ]) rest)


{-| Binds one value. With type variables, it is bound once for each set of types that `rest` uses it at.
-}
bindValue :
    Tables
    -> Scope
    -> String
    -> List Int
    -> (Scope -> State -> ( Core.Expr, State ))
    -> (Entry -> State -> ( Core.Expr, State ))
    -> State
    -> ( Core.Expr, State )
bindValue tables scope name quantified build rest state =
    if List.isEmpty quantified then
        let
            ( body, afterBody ) =
                build scope state

            ( target, afterTarget ) =
                newLocal afterBody

            ( result, after ) =
                rest (Plain target) afterTarget
        in
        ( plainLet target name body result, after )

    else
        let
            number =
                Dict.size state.wanted

            ( result, afterResult ) =
                { state | wanted = Dict.insert number { copies = [], shared = Nothing } state.wanted }
                    |> rest (Value number scope.visible quantified)

            asked =
                Dict.get number afterResult.wanted |> Maybe.withDefault { copies = [], shared = Nothing }

            -- Uses at types bound further in cannot supply the eager evaluation at this binding.
            ( wanted, ready ) =
                if List.isEmpty asked.copies then
                    newLocal afterResult
                        |> Tuple.mapFirst
                            (\local -> { asked | copies = [ ( quantified |> List.map (settled tables), local ) ] })

                else
                    ( asked, afterResult )
        in
        ( result, ready )
            |> bindShared tables scope name quantified build wanted.shared
            |> (\bound -> wanted.copies |> List.foldl (bindCopy scope name quantified build) bound)


bindShared :
    Tables
    -> Scope
    -> String
    -> List Int
    -> (Scope -> State -> ( Core.Expr, State ))
    -> Maybe Int
    -> ( Core.Expr, State )
    -> ( Core.Expr, State )
bindShared tables scope name quantified build shared ( result, state ) =
    case shared of
        Just target ->
            let
                ( ( variables, inner ), afterVariables ) =
                    quantify tables scope quantified state

                ( body, after ) =
                    build inner afterVariables
            in
            ( [ Core.Binding target name variables body ]
                |> (\bindings -> like result (typeOf result) (Core.Let (Core.Group False bindings) result))
            , after
            )

        Nothing ->
            ( result, state )


bindCopy :
    Scope
    -> String
    -> List Int
    -> (Scope -> State -> ( Core.Expr, State ))
    -> ( List Type, Int )
    -> ( Core.Expr, State )
    -> ( Core.Expr, State )
bindCopy scope name quantified build ( types, local ) ( result, state ) =
    let
        ( body, after ) =
            build { scope | types = List.map2 Tuple.pair quantified types |> List.foldl insertPair scope.types } state
    in
    ( plainLet local name body result, after )



-- EXPRESSIONS


expression : Tables -> Scope -> Expr -> State -> ( Core.Expr, State )
expression tables scope syntax state =
    let
        (Resolved.Expr id range written form) =
            syntax

        kind =
            typeIn tables scope written

        all items before =
            before |> each (expression tables scope) items

        made ( content, before ) =
            make kind range content before
    in
    case form of
        Resolved.Value target ->
            reference tables scope id kind range target state

        Resolved.Literal value ->
            made ( Core.Constant (constant value), state )

        Resolved.Unit ->
            made ( Core.Constant Core.Unit, state )

        Resolved.Then _ _ _ ->
            make kind range (Core.Impossible "the steps of a do were not put together") state

        Resolved.TextWith _ _ ->
            make kind range (Core.Impossible "a text with values was not taken apart") state

        Resolved.Tuple items ->
            all items state |> Tuple.mapFirst Core.Tuple |> made

        Resolved.ListOf items ->
            all items state |> Tuple.mapFirst Core.ListOf |> made

        Resolved.Record items ->
            fieldsOf tables scope items state |> Tuple.mapFirst Core.Record |> made

        Resolved.Update target items ->
            let
                ( subject, after ) =
                    reference tables scope id kind range target state
            in
            fieldsOf tables scope items after |> Tuple.mapFirst (Core.Update subject) |> made

        Resolved.Access target (Syntax.At _ name) ->
            expression tables scope target state
                |> Tuple.mapFirst (\subject -> Core.Part subject (Core.Label name))
                |> made

        Resolved.Accessor (Syntax.At _ name) ->
            accessor kind range name state

        Resolved.Negate inner ->
            negated tables scope kind range inner state

        Resolved.Apply head arguments ->
            let
                ( function, afterHead ) =
                    expression tables scope head state

                ( given, after ) =
                    all arguments afterHead
            in
            apply kind range function given after

        Resolved.If condition yes no ->
            let
                ( test, afterTest ) =
                    expression tables scope condition state

                ( whenTrue, afterTrue ) =
                    expression tables scope yes afterTest

                ( whenFalse, after ) =
                    expression tables scope no afterTrue
            in
            made ( Core.If test whenTrue whenFalse, after )

        Resolved.Infix operator left right ->
            operation tables scope id kind range operator left right state

        Resolved.Lambda parameters body ->
            lambda tables scope range kind parameters body state

        Resolved.Let groups body ->
            definitions tables scope groups body state

        Resolved.Case subject items ->
            caseOf tables scope kind range subject items state


fieldsOf : Tables -> Scope -> List ( Name, Expr ) -> State -> ( List ( String, Core.Expr ), State )
fieldsOf tables scope items state =
    state
        |> each
            (\( Syntax.At _ name, item ) before ->
                expression tables scope item before |> Tuple.mapFirst (Tuple.pair name)
            )
            items


accessor : Type -> Range -> String -> State -> ( Core.Expr, State )
accessor kind range name state =
    case kind of
        Function argument result ->
            let
                ( local, afterLocal ) =
                    newLocal state

                ( body, after ) =
                    afterLocal |> make argument range (Core.Local local [])
            in
            after
                |> make kind
                    range
                    (Core.Lambda [ { local = local, name = "record", kind = argument } ]
                        (like body result (Core.Part body (Core.Label name)))
                    )

        _ ->
            make kind range (Core.Impossible "a field is read from something else than a record") state


negated : Tables -> Scope -> Type -> Range -> Expr -> State -> ( Core.Expr, State )
negated tables scope kind range inner state =
    let
        (Resolved.Expr _ _ _ form) =
            inner
    in
    case form of
        Resolved.Literal (Resolved.Number digits) ->
            if Numbers.isFloatZero digits then
                -- Minus zero is a Float of its own, which a number with a sign does not say.
                let
                    ( zero, after ) =
                        make kind range (Core.Constant (Core.Number digits)) state
                in
                make kind range (Core.Negate zero) after

            else
                make kind range (Core.Constant (Core.Number ("-" ++ Numbers.decimal digits))) state

        _ ->
            let
                ( value, after ) =
                    expression tables scope inner state
            in
            make kind range (Core.Negate value) after


caseOf : Tables -> Scope -> Type -> Range -> Expr -> List ( Pattern, Expr ) -> State -> ( Core.Expr, State )
caseOf tables scope kind range subject items state =
    let
        ( value, afterSubject ) =
            expression tables scope subject state

        bound =
            items |> List.map (Tuple.first >> bindersOf)

        ids =
            bound
                |> List.indexedMap (\index binders -> ( index, binders |> List.map (Tuple.first >> .id) ))
                |> Dict.fromList

        tree =
            items
                |> List.indexedMap
                    (\index ( pattern, _ ) ->
                        { tests = [ ( Core.SubjectPlace, pattern ) ], bound = Dict.empty, branch = index }
                            |> simplify tables scope
                    )
                |> decide tables scope ids

        ( branches, after ) =
            afterSubject |> each (branchOf tables scope) (List.map2 Tuple.pair bound (List.map Tuple.second items))
    in
    make kind range (Core.Match value tree branches) after


branchOf : Tables -> Scope -> ( List ( Binder, Type ), Expr ) -> State -> ( Core.Branch, State )
branchOf tables scope ( binders, body ) state =
    let
        ( parameters, afterParameters ) =
            state
                |> each
                    (\( binder, kind ) before ->
                        newLocal before
                            |> Tuple.mapFirst
                                (\local ->
                                    ( binder.id
                                    , { local = local, name = binder.name, kind = typeIn tables scope kind }
                                    )
                                )
                    )
                    binders

        inner =
            parameters |> List.foldl (\( id, parameter ) -> enter id (Plain parameter.local)) scope
    in
    expression tables inner body afterParameters
        |> Tuple.mapFirst (Core.Branch (parameters |> List.map Tuple.second))


operation :
    Tables
    -> Scope
    -> Int
    -> Type
    -> Range
    -> Resolved.Operator
    -> Expr
    -> Expr
    -> State
    -> ( Core.Expr, State )
operation tables scope id kind range operator left right state =
    let
        ( first, afterFirst ) =
            expression tables scope left state

        ( second, afterSecond ) =
            expression tables scope right afterFirst
    in
    case operatorMeaning tables scope operator of
        Just (Meanings.StopsAt answer) ->
            let
                ( stopped, after ) =
                    make kind range (Core.Constant (Core.Bool answer)) afterSecond
            in
            if answer then
                make kind range (Core.If first stopped second) after

            else
                make kind range (Core.If first second stopped) after

        Just Meanings.AppliesLeft ->
            apply kind range first [ second ] afterSecond

        Just Meanings.AppliesRight ->
            apply kind range second [ first ] afterSecond

        Nothing ->
            let
                -- The checker keeps the operator's types with the whole expression.
                functionType =
                    Function (typeOf first) (Function (typeOf second) kind)

                ( function, after ) =
                    reference tables scope id functionType range operator.function afterSecond
            in
            apply kind range function [ first, second ] after


operatorMeaning : Tables -> Scope -> Resolved.Operator -> Maybe Meanings.Operator
operatorMeaning tables scope operator =
    let
        meaningOf name =
            Dict.get (typeName name) tables.source.meanings.operators
    in
    case operator.function of
        Resolved.Global info ->
            meaningOf info.name

        Resolved.Local binding ->
            case Dict.get binding scope.entries of
                Just (Top name _) ->
                    meaningOf name

                _ ->
                    Nothing

        Resolved.Broken _ ->
            Nothing

        Resolved.Gap _ ->
            Nothing


{-| A name that a parameter's pattern takes out: its own local, the parameter, where in it, and the pattern.
-}
type alias Taken =
    { part : Int, name : String, target : Int, place : Core.Place, pattern : Pattern }


{-| A function of these patterns. What they take apart is read at the start of the body.
-}
lambda : Tables -> Scope -> Range -> Type -> List Pattern -> Expr -> State -> ( Core.Expr, State )
lambda tables scope range kind patterns body state =
    let
        ( parameters, ( ( inner, taken ), afterParameters ) ) =
            ( ( scope, [] ), state ) |> each (parameterOf tables scope) patterns

        readTaken item ( rest, before ) =
            let
                (Resolved.Pattern _ patternRange patternType _) =
                    item.pattern

                ( subject, after ) =
                    make (typeIn tables scope patternType) patternRange (Core.Local item.target []) before
            in
            ( plainLet item.part item.name (read subject item.place) rest, after )

        ( whole, afterWhole ) =
            taken |> List.foldl readTaken (expression tables inner body afterParameters)
    in
    make kind range (Core.Lambda parameters whole) afterWhole


{-| `taken` has the last one first.
-}
parameterOf :
    Tables
    -> Scope
    -> Pattern
    -> ( ( Scope, List Taken ), State )
    -> ( Core.Parameter, ( ( Scope, List Taken ), State ) )
parameterOf tables scope pattern ( found, state ) =
    let
        (Resolved.Pattern _ _ patternType _) =
            pattern

        ( target, afterTarget ) =
            newLocal state

        placed =
            places tables scope pattern

        kind =
            if placed == Nothing then
                unknown "a parameter's pattern does not always fit"

            else
                typeIn tables scope patternType

        takeOut ( binder, _ ) ( ( inner, taken ), before ) =
            case placed |> Maybe.andThen (Dict.get binder.id) of
                Nothing ->
                    -- A use of the name will say so.
                    ( ( inner, taken ), before )

                Just Core.SubjectPlace ->
                    ( ( enter binder.id (Plain target) inner, taken ), before )

                Just place ->
                    let
                        ( part, after ) =
                            newLocal before
                    in
                    ( ( enter binder.id (Plain part) inner
                      , { part = part, name = binder.name, target = target, place = place, pattern = pattern } :: taken
                      )
                    , after
                    )
    in
    ( { local = target, name = nameOf pattern, kind = kind }
    , bindersOf pattern |> List.foldl takeOut ( found, afterTarget )
    )


{-| `range` is that of the whole definition.
-}
functionBody : Tables -> Scope -> Range -> List Pattern -> Expr -> State -> ( Core.Expr, State )
functionBody tables scope range parameters body state =
    if List.isEmpty parameters then
        expression tables scope body state

    else
        let
            (Resolved.Expr _ _ result _) =
                body

            kind =
                parameters |> List.foldr (\(Resolved.Pattern _ _ argument _) rest -> Function argument rest) result
        in
        lambda tables scope range (typeIn tables scope kind) parameters body state


definitions : Tables -> Scope -> List (Resolved.Group Type) -> Expr -> State -> ( Core.Expr, State )
definitions tables scope groups body state =
    case groups of
        [] ->
            expression tables scope body state

        (Resolved.Group group) :: rest ->
            case singleOf group of
                Just ( Resolved.Function binder _, value ) ->
                    state
                        |> bindValue tables
                            scope
                            binder.name
                            (quantifiersOf tables binder.id)
                            (\inner -> expression tables inner value)
                            (\entry -> definitions tables (enter binder.id entry scope) rest body)

                Just ( Resolved.Destructure pattern, value ) ->
                    destructure tables scope pattern value rest body state

                Nothing ->
                    functionGroup tables scope group.recursive group.bindings rest body state


{-| The only binding of a group that is no function.
-}
singleOf : { recursive : Bool, bindings : List Binding } -> Maybe ( Resolved.Head Type, Expr )
singleOf group =
    case ( group.recursive, group.bindings ) of
        ( False, [ Resolved.Binding binding ] ) ->
            case ( binding.head, binding.body ) of
                ( Resolved.Destructure _, _ ) ->
                    Just ( binding.head, binding.body )

                ( Resolved.Function _ [], Resolved.Expr _ _ _ (Resolved.Lambda _ _) ) ->
                    Nothing

                ( Resolved.Function _ [], _ ) ->
                    Just ( binding.head, binding.body )

                _ ->
                    Nothing

        _ ->
            Nothing


functionGroup :
    Tables
    -> Scope
    -> Bool
    -> List Binding
    -> List (Resolved.Group Type)
    -> Expr
    -> State
    -> ( Core.Expr, State )
functionGroup tables scope isRecursive bindings rest body state =
    let
        ( targets, afterTargets ) =
            state
                |> each (\head before -> newLocal before |> Tuple.mapFirst (Tuple.pair head))
                    (bindings |> List.filterMap headOf)

        inner =
            targets
                |> List.foldl
                    (\( head, target ) ->
                        enter head.binder.id (General target (quantifiersOf tables head.binder.id))
                    )
                    scope

        one ( head, target ) before =
            let
                ( ( quantified, own ), afterVariables ) =
                    quantify tables inner (quantifiersOf tables head.binder.id) before
            in
            functionBody tables own head.range head.parameters head.body afterVariables
                |> Tuple.mapFirst (Core.Binding target head.binder.name quantified)

        ( made, afterMade ) =
            afterTargets |> each one targets

        ( result, after ) =
            definitions tables inner rest body afterMade
    in
    if List.length targets == List.length bindings then
        ( like result (typeOf result) (Core.Let (Core.Group isRecursive made) result), after )

    else
        ( like result (typeOf result) (Core.Impossible "a pattern refers to itself"), after )


destructure : Tables -> Scope -> Pattern -> Expr -> List (Resolved.Group Type) -> Expr -> State -> ( Core.Expr, State )
destructure tables scope pattern value rest body state =
    let
        bound =
            bindersOf pattern |> List.map Tuple.first

        quantified =
            bound |> List.concatMap (\binder -> quantifiersOf tables binder.id) |> distinct
    in
    state
        |> bindValue tables
            scope
            (nameOf pattern)
            quantified
            (\inner -> expression tables inner value)
            (\subject -> bindEach tables pattern subject bound rest body scope)


bindEach :
    Tables
    -> Pattern
    -> Entry
    -> List Binder
    -> List (Resolved.Group Type)
    -> Expr
    -> Scope
    -> State
    -> ( Core.Expr, State )
bindEach tables pattern subject remaining rest body scope state =
    case remaining of
        [] ->
            definitions tables scope rest body state

        binder :: others ->
            state
                |> bindValue tables
                    scope
                    binder.name
                    (quantifiersOf tables binder.id)
                    (partOfWhole tables pattern subject binder)
                    (\entry -> bindEach tables pattern subject others rest body (enter binder.id entry scope))


{-| One name's part of a value that a pattern takes apart. Other names' variables do not matter to it.
-}
partOfWhole : Tables -> Pattern -> Entry -> Binder -> Scope -> State -> ( Core.Expr, State )
partOfWhole tables pattern subject binder scope state =
    let
        (Resolved.Pattern _ range kind _) =
            pattern

        ( target, afterTarget ) =
            case subject of
                Plain local ->
                    ( Core.Local local [], state )

                _ ->
                    reference tables (enter binder.id subject scope) -1 Unit range (Resolved.Local binder.id) state
                        |> Tuple.mapFirst (\(Core.Expr _ _ form) -> form)

        ( whole, after ) =
            make (typeIn tables scope kind) range target afterTarget
    in
    ( case places tables scope pattern |> Maybe.andThen (Dict.get binder.id) of
        Just place ->
            read whole place

        Nothing ->
            like whole (typeOf whole) (Core.Impossible ("a pattern does not say where " ++ binder.name ++ " is"))
    , after
    )



-- THE MODULE


type alias Head =
    { binder : Binder
    , parameters : List Pattern
    , range : Range
    , body : Expr
    , conditions : List (Resolved.Condition Type)
    , written : Maybe (Syntax.Located Syntax.TypeSyntax)
    , rules : Checked.Signature
    }


headOf : Binding -> Maybe Head
headOf (Resolved.Binding binding) =
    case binding.head of
        Resolved.Function binder parameters ->
            Just
                { binder = binder
                , parameters = parameters
                , range = binding.range
                , body = binding.body
                , conditions = binding.conditions
                , written = binding.written
                , rules = binding.rules
                }

        Resolved.Destructure _ ->
            Nothing


moduleHeads : Tables -> List ( Bool, List Head )
moduleHeads tables =
    tables.source.typed.groups
        |> List.map (\(Resolved.Group group) -> ( group.recursive, group.bindings |> List.filterMap headOf ))


invariantPrefix : String
invariantPrefix =
    "$invariant/"


isInvariant : Head -> Bool
isInvariant head =
    String.startsWith invariantPrefix head.binder.name


globalOf : Tables -> Head -> GlobalName
globalOf tables head =
    head.binder.global |> Maybe.withDefault { home = tables.source.home, name = head.binder.name }


{-| The module, or what is wrong with this compiler.
-}
lower : Source -> Result (List String) Core.Module
lower source =
    let
        patterns =
            source.typed.groups
                |> List.concatMap (\(Resolved.Group group) -> group.bindings)
                |> List.filter (\binding -> headOf binding == Nothing)
                |> List.map (\_ -> "a pattern is defined at the top of a module")

        made =
            lowerModule source
    in
    case patterns ++ Core.faults made of
        [] ->
            Ok made

        found ->
            Err found


lowerModule : Source -> Core.Module
lowerModule source =
    let
        tables =
            { source = source
            , variables = source.typed.variables |> List.map (\info -> ( info.id, info )) |> Dict.fromList
            , schemes = Dict.fromList source.typed.schemes
            , quantifiers = Dict.fromList source.typed.quantifiers
            , instantiations = Dict.fromList source.typed.instantiations
            }

        heads =
            moduleHeads tables

        scope =
            { types = Dict.empty
            , visible = Set.empty
            , entries =
                heads
                    |> List.concatMap Tuple.second
                    |> List.map
                        (\head -> ( head.binder.id, Top (globalOf tables head) (quantifiersOf tables head.binder.id) ))
                    |> Dict.fromList
            }

        defined =
            heads
                |> List.map (Tuple.mapSecond (List.filter (isInvariant >> not)))
                |> List.filter (Tuple.second >> List.isEmpty >> not)

        ( groups, afterGroups ) =
            { sites = [], siteCount = 0, locals = 0, variables = 0, externals = Dict.empty, wanted = Dict.empty }
                |> each (definitionGroup tables scope) defined

        ( conditions, afterConditions ) =
            afterGroups
                |> each (conditionsOf tables)
                    (groups
                        |> List.concatMap Tuple.second
                    )

        ( parts, afterParts ) =
            if source.types |> Dict.values |> List.all (.parts >> List.isEmpty) then
                ( [], afterConditions )

            else
                let
                    ( place, afterPlace ) =
                        site (Range 0 1 1 0 1 1) afterConditions
                in
                RecordRules.partsOf place (Dict.values source.types) afterPlace.locals
                    |> Tuple.mapSecond (\next -> { afterPlace | locals = next })

        ruleTexts =
            defined
                |> List.concatMap Tuple.second
                |> List.filter (\head -> RecordRules.isRule head.binder.name)
                |> List.map
                    (\head ->
                        let
                            (Resolved.Expr _ range _ _) =
                                head.body
                        in
                        ( typeName (globalOf tables head), textAt range source.text )
                    )
                |> Dict.fromList

        ( invariants, done ) =
            afterParts
                |> each (invariantOf tables scope)
                    (heads |> List.concatMap Tuple.second |> List.filter isInvariant)
    in
    { home = source.home
    , annotations =
        defined
            |> List.concatMap Tuple.second
            |> List.filterMap
                (\head -> head.written |> Maybe.map (Tuple.pair (typeName (globalOf tables head))))
            |> Dict.fromList
    , signatures =
        defined
            |> List.concatMap Tuple.second
            |> List.filter (\head -> not (List.all List.isEmpty (head.rules.gives :: head.rules.takes)))
            |> List.map (\head -> ( typeName (globalOf tables head), head.rules ))
            |> Dict.fromList
    , ruleTexts = ruleTexts
    , conditions = List.concat conditions
    , invariants = invariants
    , types = Dict.values source.types |> List.filterMap (typeDefinition tables)
    , aliases = Dict.values source.contract.types |> List.filterMap recordAlias
    , hidden = Dict.toList source.types |> List.filter (isHidden source.contract.types) |> List.map Tuple.first
    , definitions = List.map (Tuple.mapSecond (List.map (\( _, _, definition ) -> definition))) groups ++ parts
    , exports = Dict.keys source.contract.values |> Set.fromList
    , externals = done.externals
    , sites = List.reverse done.sites
    , derived = Dict.empty
    }


{-| Each definition with its head, and the scope that its conditions share.
-}
definitionGroup :
    Tables
    -> Scope
    -> ( Bool, List Head )
    -> State
    -> ( ( Bool, List ( Head, Scope, Core.Definition ) ), State )
definitionGroup tables scope ( isRecursive, heads ) state =
    let
        one head before =
            let
                ( ( quantified, inner ), afterVariables ) =
                    quantify tables scope (quantifiersOf tables head.binder.id) before
            in
            functionBody tables inner head.range head.parameters head.body afterVariables
                |> Tuple.mapFirst
                    (\body -> ( head, inner, { name = globalOf tables head, quantified = quantified, body = body } ))
    in
    state |> each one heads |> Tuple.mapFirst (Tuple.pair isRecursive)


conditionsOf : Tables -> ( Head, Scope, Core.Definition ) -> State -> ( List Core.Condition, State )
conditionsOf tables ( head, scope, definition ) state =
    let
        ofKind kind =
            head.conditions
                |> List.filter (\(Resolved.Condition condition) -> condition.kind == kind)
                |> List.indexedMap Tuple.pair
    in
    state
        |> each (conditionOf tables head scope) (ofKind Requires ++ ofKind Ensures)
        |> withRecordRules tables head definition


{-| Adds the invariants of the types that the signature names.
-}
withRecordRules : Tables -> Head -> Core.Definition -> ( List Core.Condition, State ) -> ( List Core.Condition, State )
withRecordRules tables head definition ( written, state ) =
    let
        nameOfParameter (Resolved.Pattern _ _ _ form) =
            case form of
                Resolved.BindPattern binder ->
                    Just binder.name

                _ ->
                    Nothing

        range =
            head.written |> Maybe.map (\(Syntax.At at _) -> at) |> Maybe.withDefault head.range

        condition found ( numbers, made ) =
            let
                number =
                    if found.kind == Requires then
                        numbers.requires + 1

                    else
                        numbers.ensures + 1
            in
            ( if found.kind == Requires then
                { numbers | requires = number }

              else
                { numbers | ensures = number }
            , { function = globalOf tables head
              , kind = found.kind
              , number = number
              , predicate = found.predicate
              , text = found.text
              , range = range
              , isFromName = True
              }
                :: made
            )

        count kind =
            written |> List.filter (\one -> one.kind == kind) |> List.length
    in
    if RecordRules.isRule head.binder.name || List.all List.isEmpty (head.rules.gives :: head.rules.takes) then
        ( written, state )

    else
        let
            ( place, after ) =
                site range state

            found =
                RecordRules.conditions
                    { site = place
                    , local = after.locals
                    , names = head.parameters |> List.map nameOfParameter
                    , arity =
                        if List.isEmpty written then
                            Nothing

                        else
                            Just (List.length head.parameters)
                    }
                    head.rules
                    (typeOf definition.body)
        in
        ( found.conditions
            |> List.foldl condition ( { requires = count Requires, ensures = count Ensures }, List.reverse written )
            |> Tuple.second
            |> List.reverse
        , { after | locals = found.local }
        )


conditionOf : Tables -> Head -> Scope -> ( Int, Resolved.Condition Type ) -> State -> ( Core.Condition, State )
conditionOf tables head scope ( index, Resolved.Condition condition ) state =
    let
        (Resolved.Expr _ _ resultType _) =
            head.body

        result =
            case condition.result of
                Just binder ->
                    [ Resolved.Pattern -1 condition.range resultType (Resolved.BindPattern binder) ]

                Nothing ->
                    []

        ( Core.Expr kind _ form, afterBody ) =
            functionBody tables scope head.range (head.parameters ++ result) condition.body state

        ( place, after ) =
            site condition.range afterBody

        (Resolved.Expr _ range _ _) =
            condition.body
    in
    ( { function = globalOf tables head
      , kind = condition.kind
      , number = index + 1
      , predicate = Core.Expr kind place form
      , text = textAt range tables.source.text
      , range = condition.range
      , isFromName = False
      }
    , after
    )


invariantOf : Tables -> Scope -> Head -> State -> ( Core.Invariant, State )
invariantOf tables scope head state =
    let
        ( ( quantified, inner ), afterVariables ) =
            quantify tables scope (quantifiersOf tables head.binder.id) state

        ( body, after ) =
            functionBody tables inner head.range head.parameters head.body afterVariables

        name =
            { home = tables.source.home, name = String.dropLeft (String.length invariantPrefix) head.binder.name }
    in
    ( { definition = { name = name, quantified = quantified, body = body }
      , target =
            split (typeOf body)
                |> Tuple.first
                |> List.head
                |> Maybe.withDefault (unknown "an invariant takes nothing")
      , text = textAt head.range tables.source.text
      }
    , after
    )


textAt : Range -> String -> String
textAt (Range start _ _ end _ _) text =
    String.slice start end text


recordAlias : TypeInfo -> Maybe Core.RecordAlias
recordAlias info =
    case info.shape of
        Checked.Alias (Checked.Record fields Nothing) ->
            Just { name = info.name, parameters = info.parameters, fields = fields }

        _ ->
            Nothing


{-| Whether other modules can not make a value of this custom type themselves.
-}
isHidden : Dict String TypeInfo -> ( String, TypeInfo ) -> Bool
isHidden offered ( name, { shape } ) =
    case ( shape, Dict.get name offered |> Maybe.map .shape ) of
        ( Checked.Union _, Just (Checked.Union _) ) ->
            False

        ( Checked.Union _, _ ) ->
            True

        _ ->
            False


typeDefinition : Tables -> TypeInfo -> Maybe Core.TypeDefinition
typeDefinition tables info =
    let
        item found =
            ( { owner = info.name, index = found.index, name = found.name.name, arity = List.length found.arguments }
            , found.arguments
            )

        with cases =
            Just
                { name = info.name
                , parameters = info.parameters
                , parameterNames = info.parameterNames
                , cases = cases
                , partRules = info.parts
                }
    in
    case info.shape of
        Checked.Alias _ ->
            Nothing

        Checked.Union cases ->
            if isBool tables info.name then
                with []

            else
                with (cases |> List.map item)

        _ ->
            with []
