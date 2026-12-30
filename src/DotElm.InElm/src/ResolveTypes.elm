module ResolveTypes exposing (Annotation, Declared, Imported, aliasRule, annotation, declare, poisonOf)

{-| Turns written types into checked ones, and type declarations into what the rest of the module may use.
-}

import Checked exposing (..)
import Dict exposing (Dict)
import Reports exposing (Reports, report)
import Set exposing (Set)
import Syntax
    exposing
        ( Declaration(..)
        , Located(..)
        , Name
        , QualifiedName
        , Range
        , TypeField(..)
        , TypeSyntax(..)
        )
import TypeText


{-| Finds a type from outside the module, or the errors that leave it unknown.
-}
type alias Imported =
    QualifiedName -> Reports -> ( Result (List String) TypeInfo, Reports )


{-| `constructors` has those of custom types and of closed record aliases, each with where it was written.
-}
type alias Declared =
    { home : ModuleId
    , imported : Imported
    , written : Dict String Written
    , invariants : Dict String Int
    , types : Dict String TypeInfo
    , constructors : Dict String ( ValueInfo, Name )
    }


type alias Written =
    { name : Name, parameters : List Name, body : WrittenBody }


type WrittenBody
    = WrittenAlias (Located TypeSyntax)
    | WrittenCases (List (Located Syntax.Constructor))


{-| `names` says what each variable was written as, by its number.
-}
type alias Annotation =
    { scheme : Scheme, names : Dict Int String, problems : List String, rules : Signature }


{-| `free` holds the variables that an annotation has named so far. `hasRules` says whether any type that was met has
rules, as few do, and only then are they looked for.
-}
type alias State =
    { declared : Declared, reports : Reports, free : Dict String VariableInfo, hasRules : Bool }


{-| The variables a declaration names, or those of an annotation, where each new name is one more variable.
-}
type Scope
    = Parameters (Dict String VariableInfo)
    | Free


declare : ModuleId -> List (Located Declaration) -> Imported -> Reports -> ( Declared, Reports )
declare home declarations imported reports =
    let
        ( written, next ) =
            declarations |> List.foldl gather ( Dict.empty, reports )

        declared =
            { home = home
            , imported = imported
            , written = written
            , invariants = declarations |> List.foldl countInvariant Dict.empty
            , types = Dict.empty
            , constructors = Dict.empty
            }

        state =
            declarations
                |> List.filterMap declaredName
                |> List.foldl
                    (\name now -> information [] name now |> Tuple.second)
                    { declared = declared, reports = next, free = Dict.empty, hasRules = False }

        forwardsRules info =
            case info.shape of
                Alias _ ->
                    not (List.isEmpty info.parameters)

                _ ->
                    False
    in
    ( if
        state.hasRules
            || not (Dict.isEmpty state.declared.invariants)
            || List.any forwardsRules (Dict.values state.declared.types)
      then
        (withRules state).declared

      else
        state.declared
    , state.reports
    )


annotation : Declared -> Located TypeSyntax -> Reports -> ( Annotation, Reports )
annotation declared written reports =
    let
        ( body, state ) =
            elaborate [] Free written { declared = declared, reports = reports, free = Dict.empty, hasRules = False }
    in
    ( { rules =
            if state.hasRules && List.isEmpty (poisonOf body) then
                signatureOf written state

            else
                { takes = [], gives = [] }
      , scheme = close (Dict.values state.free) body
      , names =
            state.free |> Dict.toList |> List.map (\( name, variable ) -> ( variable.id, name )) |> Dict.fromList
      , problems = distinct (poisonOf body)
      }
    , state.reports
    )


declaredName : Located Declaration -> Maybe String
declaredName (At _ declaration) =
    case declaration of
        TypeAlias (At _ name) _ _ ->
            Just name

        CustomType (At _ name) _ _ ->
            Just name

        _ ->
            Nothing


gather : Located Declaration -> ( Dict String Written, Reports ) -> ( Dict String Written, Reports )
gather (At _ declaration) found =
    case declaration of
        TypeAlias name parameters body ->
            found |> gatherOne { name = name, parameters = parameters, body = WrittenAlias body }

        CustomType name parameters cases ->
            found |> gatherOne { name = name, parameters = parameters, body = WrittenCases cases }

        _ ->
            found


gatherOne : Written -> ( Dict String Written, Reports ) -> ( Dict String Written, Reports )
gatherOne written ( known, reports ) =
    let
        (At _ name) =
            written.name
    in
    case Dict.get name known of
        Just first ->
            ( known, reports |> Reports.duplicate "unique type name" written.name first.name |> Tuple.second )

        Nothing ->
            ( Dict.insert name written known, reports )



-- VARIABLES


constraintOf : String -> Constraint
constraintOf name =
    if String.startsWith "number" name then
        Number

    else if String.startsWith "comparable" name then
        Comparable

    else if String.startsWith "appendable" name then
        Appendable

    else if String.startsWith "compappend" name then
        CompAppend

    else
        Unconstrained


poisonOf : Type -> List String
poisonOf kind =
    case kind of
        Poison ids ->
            ids

        Named _ items ->
            items |> List.concatMap poisonOf

        Tuple items ->
            items |> List.concatMap poisonOf

        Function argument result ->
            poisonOf argument ++ poisonOf result

        Record fields _ ->
            fields |> Dict.values |> List.concatMap poisonOf

        Variable _ ->
            []

        Unit ->
            []


{-| The variables of a type, the last met first, and those that are ever the rest of a record.
-}
type alias Used =
    { met : List Int, rests : Set Int }


used : Type -> Used
used kind =
    usedBy kind { met = [], rests = Set.empty }


usedBy : Type -> Used -> Used
usedBy kind found =
    case kind of
        Variable id ->
            meet id found

        Named _ items ->
            items |> List.foldl usedBy found

        Tuple items ->
            items |> List.foldl usedBy found

        Function argument result ->
            found |> usedBy argument |> usedBy result

        Record fields (Just id) ->
            let
                next =
                    meet id found
            in
            fields |> Dict.values |> List.foldl usedBy { next | rests = Set.insert id next.rests }

        Record fields Nothing ->
            fields |> Dict.values |> List.foldl usedBy found

        Unit ->
            found

        Poison _ ->
            found


meet : Int -> Used -> Used
meet id found =
    if List.member id found.met then
        found

    else
        { found | met = id :: found.met }


{-| Quantifies a body over the variables it mentions, in the order a reader meets them.
-}
close : List VariableInfo -> Type -> Scheme
close variables body =
    let
        { met, rests } =
            used body

        known =
            variables |> List.map (\variable -> ( variable.id, variable )) |> Dict.fromList

        closed id =
            known
                |> Dict.get id
                |> Maybe.map
                    (\variable -> { variable | recordOnly = variable.recordOnly || Set.member id rests })
    in
    { variables = met |> List.reverse |> List.filterMap closed, body = body }



-- WRITTEN TYPES


inReports : (Reports -> ( a, Reports )) -> State -> ( a, State )
inReports step state =
    let
        ( answer, reports ) =
            step state.reports
    in
    ( answer, { state | reports = reports } )


poisoned : String -> Range -> String -> String -> State -> ( Type, State )
poisoned code range expected found state =
    state |> inReports (report code range expected found []) |> Tuple.mapFirst (\id -> Poison [ id ])


plural : Int -> String -> String
plural count word =
    if count == 1 then
        "1 " ++ word

    else
        String.fromInt count ++ " " ++ word ++ "s"


variableIn : Scope -> Name -> State -> ( Type, State )
variableIn scope (At range name) state =
    case scope of
        Parameters known ->
            case Dict.get name known of
                Just variable ->
                    ( Variable variable.id, state )

                Nothing ->
                    state |> poisoned "R001" range "bound type variable" ("unbound type variable '" ++ name ++ "'")

        Free ->
            case Dict.get name state.free of
                Just variable ->
                    ( Variable variable.id, state )

                Nothing ->
                    let
                        id =
                            Dict.size state.free

                        variable =
                            { id = id, constraint = constraintOf name, recordOnly = False }
                    in
                    ( Variable id, { state | free = Dict.insert name variable state.free } )


{-| `expanding` lists the aliases being opened, the innermost first. Entering a custom type ends the list, because a
value of that type is needed before its contents are.
-}
elaborate : List String -> Scope -> Located TypeSyntax -> State -> ( Type, State )
elaborate expanding scope ((At range syntax) as written) state =
    case syntax of
        TypeName _ ->
            apply expanding scope range written [] state

        TypeVariable _ ->
            apply expanding scope range written [] state

        TypeApplication head arguments ->
            apply expanding scope range head arguments state

        FunctionType argument result ->
            let
                ( before, next ) =
                    elaborate expanding scope argument state

                ( after, last ) =
                    elaborate expanding scope result next
            in
            ( Function before after, last )

        UnitType ->
            ( Unit, state )

        TupleType items ->
            let
                ( kinds, next ) =
                    state |> each (elaborate expanding scope) items
            in
            if List.length items > 3 then
                next
                    |> poisoned "R014"
                        range
                        "2 or 3 tuple items"
                        (String.fromInt (List.length items) ++ " tuple items")

            else
                ( Tuple kinds, next )

        RecordType tail fields ->
            record expanding scope tail fields state


type alias Fields =
    { seen : Dict String Name, kinds : Dict String Type, problems : List String }


record : List String -> Scope -> Maybe Name -> List (Located TypeField) -> State -> ( Type, State )
record expanding scope tail fields state =
    let
        ( found, next ) =
            fields
                |> List.foldl (recordField expanding scope)
                    ( { seen = Dict.empty, kinds = Dict.empty, problems = [] }, state )

        ( rest, last ) =
            case tail of
                Just name ->
                    variableIn scope name next

                Nothing ->
                    ( Unit, next )
    in
    case ( found.problems, rest ) of
        ( _ :: _, _ ) ->
            ( Poison (List.reverse found.problems), last )

        ( [], Variable id ) ->
            ( Record found.kinds (Just id), last )

        ( [], Poison ids ) ->
            ( Poison ids, last )

        _ ->
            ( Record found.kinds Nothing, last )


recordField : List String -> Scope -> Located TypeField -> ( Fields, State ) -> ( Fields, State )
recordField expanding scope (At _ (TypeField ((At _ text) as name) written)) ( found, state ) =
    let
        ( kind, next ) =
            elaborate expanding scope written state
    in
    case Dict.get text found.seen of
        Just first ->
            next
                |> inReports (Reports.duplicate "unique field label" name first)
                |> Tuple.mapFirst (\id -> { found | problems = id :: found.problems })

        Nothing ->
            ( { found | seen = Dict.insert text name found.seen, kinds = Dict.insert text kind found.kinds }, next )


apply : List String -> Scope -> Range -> Located TypeSyntax -> List (Located TypeSyntax) -> State -> ( Type, State )
apply expanding scope range (At _ head) written state =
    let
        ( arguments, next ) =
            state |> each (elaborate expanding scope) written

        wrongCount expected =
            poisoned "R005" range (plural expected "type argument") (plural (List.length arguments) "type argument")
    in
    case ( head, arguments ) of
        ( TypeName name, _ ) ->
            let
                ( answer, last ) =
                    typeNamed expanding name next
            in
            case answer of
                Err ids ->
                    ( Poison ids, last )

                Ok info ->
                    if List.length info.parameters /= List.length arguments then
                        last |> wrongCount (List.length info.parameters)

                    else if List.isEmpty info.rules then
                        applied range info arguments last

                    else
                        applied range info arguments { last | hasRules = True }

        ( TypeVariable name, [] ) ->
            next |> variableIn scope name

        _ ->
            next |> wrongCount 0


applied : Range -> TypeInfo -> List Type -> State -> ( Type, State )
applied range info arguments state =
    case info.shape of
        Alias body ->
            let
                given =
                    List.map2 (\parameter argument -> ( parameter.id, argument )) info.parameters arguments
            in
            substitute range (Dict.fromList given) body state

        _ ->
            ( Named info.name arguments, state )


typeNamed : List String -> QualifiedName -> State -> ( Result (List String) TypeInfo, State )
typeNamed expanding ((At _ parts) as name) state =
    case parts of
        [ text ] ->
            if Dict.member text state.declared.written then
                { state | reports = state.reports |> Reports.mention name (TypeKey (own text state)) }
                    |> information expanding text

            else
                state |> inReports (state.declared.imported name)

        _ ->
            state |> inReports (state.declared.imported name)



-- RULES THAT A NAME BRINGS


{-| The name of a function made from an invariant of a type alias. No source can write it.
-}
aliasRule : String -> Int -> String
aliasRule name number =
    String.concat [ "$rule/", name, ".invariant", String.fromInt number ]


countInvariant : Located Declaration -> Dict String Int -> Dict String Int
countInvariant (At _ declaration) found =
    case declaration of
        Syntax.TypeAnnotation (At _ text) _ ->
            if String.startsWith "$rule/" text then
                let
                    name =
                        text |> String.dropLeft 6 |> String.split "." |> List.head |> Maybe.withDefault ""
                in
                Dict.insert name (1 + (Dict.get name found |> Maybe.withDefault 0)) found

            else
                found

        _ ->
            found


{-| Gives the types of a module their rules. A type can have itself inside, so this is repeated until nothing is new.
-}
withRules : State -> State
withRules state =
    let
        declared =
            state.declared

        given name info =
            case Dict.get name declared.written of
                Just written ->
                    info |> ruled written state

                Nothing ->
                    info

        types =
            declared.types |> Dict.map given

        rulesOf known =
            known |> Dict.values |> List.map (\info -> ( info.rules, info.parts ))

        next =
            { state | declared = { declared | types = types } }
    in
    if rulesOf types == rulesOf declared.types then
        state

    else
        withRules next


ruled : Written -> State -> TypeInfo -> TypeInfo
ruled written state info =
    let
        scope =
            Parameters
                (List.map2 (\variable (At _ text) -> ( text, variable )) info.parameters written.parameters
                    |> Dict.fromList
                )

        one (At _ (Syntax.Constructor _ kinds)) =
            kinds
                |> List.indexedMap (\index kind -> rulesIn scope kind state |> List.map (InItem index))
                |> List.concat
    in
    case ( written.body, info.shape ) of
        ( WrittenAlias body, Alias kind ) ->
            if List.isEmpty (poisonOf kind) then
                { info | rules = ownRules info state ++ rulesIn scope body state }

            else
                info

        ( WrittenCases cases, Union _ ) ->
            let
                parts =
                    cases |> List.map (one >> List.concatMap (withGiven []))
            in
            if List.any (List.isEmpty >> not) parts then
                { info | rules = [ Inside info.name ], parts = parts }

            else
                info

        _ ->
            info


ownRules : TypeInfo -> State -> List Rule
ownRules { name } state =
    case Dict.get name.name state.declared.invariants of
        Just count ->
            [ Holds name count ]

        Nothing ->
            []


signatureOf : Located TypeSyntax -> State -> Signature
signatureOf ((At _ syntax) as written) state =
    case syntax of
        FunctionType argument result ->
            let
                rest =
                    signatureOf result state
            in
            { rest | takes = rulesIn Free argument state :: rest.takes }

        _ ->
            { takes = [], gives = rulesIn Free written state }


{-| The rules of a type without errors.
-}
rulesIn : Scope -> Located TypeSyntax -> State -> List Rule
rulesIn scope (At _ syntax) state =
    let
        inside place part =
            rulesIn scope part state |> List.map place
    in
    case syntax of
        TypeName name ->
            rulesOfNamed name [] state

        TypeApplication (At _ (TypeName name)) arguments ->
            rulesOfNamed name (arguments |> List.map (\argument -> rulesIn scope argument state)) state

        TypeVariable (At _ text) ->
            case scope of
                Parameters known ->
                    Dict.get text known |> Maybe.map (\variable -> [ Given variable.id ]) |> Maybe.withDefault []

                Free ->
                    []

        TupleType items ->
            items |> List.indexedMap (\index item -> inside (InItem index) item) |> List.concat

        RecordType _ fields ->
            fields |> List.concatMap (\(At _ (TypeField (At _ label) kind)) -> inside (InField label) kind)

        FunctionType input output ->
            inside InInput input ++ inside InOutput output

        _ ->
            []


rulesOfNamed : QualifiedName -> List (List Rule) -> State -> List Rule
rulesOfNamed name given state =
    case typeNamed [] name state |> Tuple.first of
        Ok info ->
            case info.shape of
                Alias _ ->
                    info.rules |> List.concatMap (withGiven given)

                _ ->
                    given
                        |> List.indexedMap (\index rules -> rules |> List.map (InArgument index))
                        |> List.concat
                        |> List.append info.rules

        Err _ ->
            []


withGiven : List (List Rule) -> Rule -> List Rule
withGiven given rule =
    case rule of
        Holds _ _ ->
            [ rule ]

        Inside _ ->
            [ rule ]

        Given index ->
            given |> List.drop index |> List.head |> Maybe.withDefault []

        InField label inner ->
            withGiven given inner |> List.map (InField label)

        InItem index inner ->
            withGiven given inner |> List.map (InItem index)

        InArgument index inner ->
            withGiven given inner |> List.map (InArgument index)

        InInput inner ->
            withGiven given inner |> List.map InInput

        InOutput inner ->
            withGiven given inner |> List.map InOutput


own : String -> State -> GlobalName
own name state =
    { home = state.declared.home, name = name }


substitute : Range -> Dict Int Type -> Type -> State -> ( Type, State )
substitute range arguments kind state =
    case kind of
        Variable id ->
            ( arguments |> Dict.get id |> Maybe.withDefault kind, state )

        Named name items ->
            state |> each (substitute range arguments) items |> Tuple.mapFirst (Named name)

        Function argument result ->
            let
                ( before, next ) =
                    substitute range arguments argument state

                ( after, last ) =
                    substitute range arguments result next
            in
            ( Function before after, last )

        Tuple items ->
            state |> each (substitute range arguments) items |> Tuple.mapFirst Tuple

        Record fields tail ->
            let
                field ( name, item ) now =
                    substitute range arguments item now |> Tuple.mapFirst (Tuple.pair name)

                ( kinds, next ) =
                    state |> each field (Dict.toList fields)
            in
            extend range (Dict.fromList kinds) tail (tail |> Maybe.andThen (\id -> Dict.get id arguments)) next

        Unit ->
            ( kind, state )

        Poison _ ->
            ( kind, state )


{-| The fields of an alias with what was given for the rest of its record.
-}
extend : Range -> Dict String Type -> Maybe Int -> Maybe Type -> State -> ( Type, State )
extend range fields tail given state =
    case given of
        Nothing ->
            ( Record fields tail, state )

        Just (Variable id) ->
            ( Record fields (Just id), state )

        Just (Record inner rest) ->
            -- A field written in the alias hides one of the same name in what it extends.
            ( Record (Dict.union fields inner) rest, state )

        Just (Poison ids) ->
            ( Poison ids, state )

        Just other ->
            let
                variables =
                    (used other).met |> List.map (\id -> { id = id, constraint = Unconstrained, recordOnly = False })
            in
            state |> poisoned "T001" range "record type" (TypeText.mono variables other)



-- TYPE DECLARATIONS


takeUntil : String -> List String -> List String
takeUntil name names =
    case names of
        [] ->
            []

        first :: rest ->
            if first == name then
                []

            else
                first :: takeUntil name rest


{-| What a type declared in this module is, worked out when it is first needed.
-}
information : List String -> String -> State -> ( Result (List String) TypeInfo, State )
information expanding name state =
    case ( Dict.get name state.declared.types, Dict.get name state.declared.written ) of
        ( Just info, _ ) ->
            ( Ok info, state )

        ( Nothing, Nothing ) ->
            ( Err [], state )

        ( Nothing, Just written ) ->
            if List.member name expanding then
                let
                    (At range _) =
                        written.name

                    cycle =
                        name :: List.reverse (takeUntil name expanding) ++ [ name ]
                in
                state
                    |> inReports (report "R006" range "nonrecursive type alias" (String.join " -> " cycle) [])
                    |> Tuple.mapFirst (\id -> Err [ id ])

            else
                open expanding name written state |> Tuple.mapFirst Ok


type alias Parameter =
    ( VariableInfo, Name )


open : List String -> String -> Written -> State -> ( TypeInfo, State )
open expanding name written state =
    let
        parameters =
            written.parameters
                |> List.indexedMap
                    (\id ((At _ text) as parameter) ->
                        ( { id = id, constraint = constraintOf text, recordOnly = False }, parameter )
                    )

        ( scope, next ) =
            parameters |> List.foldl bindParameter ( [], state )

        info =
            { name = own name state
            , parameters = List.map Tuple.first parameters
            , parameterNames = List.map (\(At _ text) -> text) written.parameters
            , shape = Opaque
            , rules = []
            , parts = []
            }
    in
    case written.body of
        WrittenCases cases ->
            next |> finish name info |> customType name info (namedBy scope) cases

        WrittenAlias body ->
            next |> typeAlias expanding written info (List.reverse scope) body


{-| The first of two parameters keeps the name. The last one is first in the list.
-}
bindParameter : Parameter -> ( List Parameter, State ) -> ( List Parameter, State )
bindParameter (( _, At _ text ) as parameter) ( scope, state ) =
    case scope |> List.filter (\( _, At _ other ) -> other == text) of
        ( _, first ) :: _ ->
            ( scope
            , state
                |> inReports (Reports.duplicate "unique type variable" (Tuple.second parameter) first)
                |> Tuple.second
            )

        [] ->
            ( parameter :: scope, state )


namedBy : List Parameter -> Scope
namedBy parameters =
    parameters |> List.map (\( variable, At _ text ) -> ( text, variable )) |> Dict.fromList |> Parameters


finish : String -> TypeInfo -> State -> State
finish name info state =
    let
        declared =
            state.declared
    in
    { state | declared = { declared | types = Dict.insert name info declared.types } }


addConstructor : Name -> ValueInfo -> State -> State
addConstructor ((At _ text) as name) info state =
    let
        declared =
            state.declared
    in
    case Dict.get text declared.constructors of
        Just ( _, first ) ->
            state |> inReports (Reports.duplicate "unique constructor name" name first) |> Tuple.second

        Nothing ->
            { state
                | declared = { declared | constructors = Dict.insert text ( info, name ) declared.constructors }
            }


{-| Its own fields may mention a custom type, so it is known as opaque before they are read.
-}
customType : String -> TypeInfo -> Scope -> List (Located Syntax.Constructor) -> State -> ( TypeInfo, State )
customType name info scope cases state =
    let
        result =
            Named info.name (info.parameters |> List.map (\parameter -> Variable parameter.id))

        constructor ( index, At _ (Syntax.Constructor ((At _ text) as written) kinds) ) now =
            now
                |> each (elaborate [] scope) kinds
                |> Tuple.mapFirst
                    (\arguments ->
                        ( { name = own text state
                          , index = index
                          , arguments = arguments
                          , scheme = close info.parameters (arrows arguments result)
                          }
                        , written
                        )
                    )

        ( made, next ) =
            state |> each constructor (List.indexedMap Tuple.pair cases)

        add ( one, written ) =
            addConstructor written
                { name = one.name, scheme = one.scheme, kind = Constructor info.name one.index }

        after =
            made |> List.foldl add next

        whole =
            { info | shape = Union (List.map Tuple.first made) }
    in
    if List.isEmpty cases then
        ( info, after )

    else
        ( whole, after |> finish name whole )


typeAlias : List String -> Written -> TypeInfo -> List Parameter -> Located TypeSyntax -> State -> ( TypeInfo, State )
typeAlias expanding written info scope body state =
    let
        ( expanded, next ) =
            elaborate (info.name.name :: expanding) (namedBy scope) body state
    in
    case Dict.get info.name.name next.declared.types of
        Just known ->
            ( known, next )

        Nothing ->
            let
                { met, rests } =
                    used expanded

                parameters =
                    info.parameters
                        |> List.map (\variable -> { variable | recordOnly = Set.member variable.id rests })

                whole =
                    { info | parameters = parameters, shape = Alias expanded }

                checked =
                    if List.isEmpty (poisonOf expanded) then
                        scope |> List.foldl (reportUnused met) next

                    else
                        next
            in
            ( whole, checked |> finish info.name.name whole |> recordConstructor written.name whole body expanded )


reportUnused : List Int -> Parameter -> State -> State
reportUnused met ( variable, At range text ) state =
    if List.member variable.id met then
        state

    else
        state
            |> inReports (report "R015" range "used type variable" ("unused '" ++ text ++ "'") [])
            |> Tuple.second


{-| The constructor of a closed record. It exists also when its type has errors, so using it must not look like a
missing name.
-}
recordConstructor : Name -> TypeInfo -> Located TypeSyntax -> Type -> State -> State
recordConstructor written info (At _ body) expanded state =
    case body of
        RecordType Nothing fields ->
            let
                names =
                    fields |> List.map (\(At _ (TypeField (At _ name) _)) -> name)

                scheme =
                    case expanded of
                        Record kinds Nothing ->
                            arrows (names |> List.filterMap (\name -> Dict.get name kinds)) expanded
                                |> close info.parameters

                        _ ->
                            { variables = [], body = Poison (poisonOf expanded) }
            in
            state |> addConstructor written { name = info.name, scheme = scheme, kind = RecordConstructor names }

        _ ->
            state
