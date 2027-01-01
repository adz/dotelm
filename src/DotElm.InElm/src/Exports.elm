module Exports exposing (Exports, addInline, headerAndPorts, select)

{-| The parts of a module that others see: its header, its ports and foreign values, and what it exposes.
-}

import Checked exposing (..)
import Context exposing (Context, PortRule, damaged)
import Dict exposing (Dict)
import ForeignCases exposing (Handed)
import ForeignSyntax
import Reports exposing (Reports, report)
import ResolveTypes exposing (Declared)
import Set exposing (Set)
import Syntax
    exposing
        ( Declaration(..)
        , Exposed(..)
        , Exposing(..)
        , Header(..)
        , Located(..)
        , ModuleKind(..)
        , Name
        , Range
        , TypeSyntax
        )
import TypeText


{-| A type is exposed with whether its constructors are.
-}
type alias Exports =
    { values : Set String, types : Dict String Bool, operators : Set String }


type alias Statics =
    ( Dict String ValueInfo, Reports )


tell : String -> Range -> String -> String -> Reports -> Reports
tell code range expected found reports =
    reports |> report code range expected found [] |> Tuple.second


dotted : List String -> String
dotted parts =
    String.join "." parts



-- HEADER, PORTS AND FOREIGN VALUES


headerAndPorts : Context -> Declared -> Located Header -> List (Located Declaration) -> Statics -> Statics
headerAndPorts context declared (At range (Header kind _ _)) declarations ( statics, reports ) =
    let
        claims =
            if kind == Foreign then
                ForeignSyntax.claims declarations

            else
                Dict.empty
    in
    declarations
        |> List.foldl (external context declared kind claims) ( statics, reports |> reportKind context kind range )


reportKind : Context -> ModuleKind -> Range -> Reports -> Reports
reportKind context kind range reports =
    case kind of
        Effect _ ->
            if context.allowKernel then
                reports

            else
                reports |> tell "R010" range "ordinary application module" "effect module"

        Port ->
            if context.allowPorts then
                reports

            else
                reports |> tell "R010" range "ordinary module" "port module"

        Foreign ->
            if context.allowForeign then
                reports

            else
                reports |> tell "R010" range "ordinary application module" "foreign module"

        Ordinary ->
            reports


external :
    Context
    -> Declared
    -> ModuleKind
    -> Dict String ForeignSyntax.Claim
    -> Located Declaration
    -> Statics
    -> Statics
external context declared kind claims (At range declaration) (( statics, reports ) as before) =
    case ( declaration, kind ) of
        ( TypeAnnotation ((At _ text) as name) written, Foreign ) ->
            let
                ( made, next ) =
                    reports |> ResolveTypes.annotation declared written

                ( problems, last ) =
                    next |> claimProblems context name (Dict.get text claims) made |> foreignProblems written made
            in
            ( statics, last )
                |> add context
                    name
                    (String.concat [ context.home.package, " ", dotted context.home.name, ".", text ])
                    made.scheme
                    problems

        ( CustomType _ _ ((At place (Syntax.Constructor (At _ text) _)) :: _), Foreign ) ->
            ( statics
            , reports
                |> tell "R016" place "type or signature without a definition" ("constructor '" ++ text ++ "'")
            )

        ( PortDeclaration ((At _ text) as name) written, _ ) ->
            let
                ( made, next ) =
                    reports |> ResolveTypes.annotation declared written

                ( problems, last ) =
                    next |> portProblems context kind range written made
            in
            ( statics, last ) |> add context name ("port:" ++ text) made.scheme problems

        _ ->
            before


addInline :
    Context
    -> Declared
    -> ForeignSyntax.Binding
    -> ( Dict String Handed, Statics )
    -> ( Dict String Handed, Statics )
addInline context declared binding (( found, ( statics, reports ) ) as before) =
    case ( binding.name, binding.annotation ) of
        ( At range text, Just written ) ->
            let
                ( made, next ) =
                    reports |> ResolveTypes.annotation declared written

                ( problems, last ) =
                    next |> foreignProblems written made

                handed =
                    ForeignCases.handed declared.types made.scheme
            in
            ( Dict.insert text handed found
            , ( statics, last )
                |> add context
                    (At range (ForeignSyntax.privateName text))
                    (String.concat [ context.home.package, " ", dotted context.home.name, ".", text ])
                    (ForeignCases.withCases handed)
                    problems
            )

        _ ->
            before


add : Context -> Name -> String -> Scheme -> List String -> Statics -> Statics
add context (At range text) view scheme problems ( statics, reports ) =
    let
        shown =
            if List.isEmpty problems then
                scheme

            else
                { variables = [], body = Poison problems }
    in
    ( Dict.insert text { name = { home = context.home, name = text }, kind = External view, scheme = shown } statics
    , if Dict.member text statics then
        reports |> tell "R004" range "unique top-level name" ("duplicate '" ++ text ++ "'")

      else
        reports
    )


{-| A function that describes no work is called wherever Elm likes, so its author has to say that it does nothing else.
-}
claimProblems : Context -> Name -> Maybe ForeignSyntax.Claim -> ResolveTypes.Annotation -> Reports -> Reports
claimProblems context (At place text) claim made reports =
    -- Outside a library the whole module is a mistake, which has been told.
    case ( List.isEmpty made.problems && context.allowForeign, claim, describesWork made.scheme.body ) of
        ( True, Nothing, False ) ->
            reports
                |> tell "R016" place "a Task, or pure below the signature" ("'" ++ text ++ "' with neither")
                |> Reports.advise
                    ("If this function has no effects, write two lines below its signature: '"
                        ++ text
                        ++ " =' and, indented, 'pure'. Otherwise let it give a Task."
                    )

        ( True, Just { range }, True ) ->
            reports
                |> tell "R016" range "only a signature, as this function describes work" "pure"
                |> Reports.advise "Remove the definition. What the work does when it runs may have effects."

        ( True, Just { range, reason }, False ) ->
            ForeignSyntax.emptyReason range reason reports

        _ ->
            reports


{-| The types of Platform describe what happens outside the program, when it is run.
-}
describesWork : Type -> Bool
describesWork kind =
    case kind of
        Function _ result ->
            describesWork result

        Named { home } _ ->
            List.head home.name == Just "Platform"

        _ ->
            False


foreignProblems : Located TypeSyntax -> ResolveTypes.Annotation -> Reports -> ( List String, Reports )
foreignProblems (At range _) made reports =
    case ( made.problems, unsupported made.scheme.body ) of
        ( [], Just kind ) ->
            reports
                |> report "R016" range "type with a .NET form" (TypeText.mono made.scheme.variables kind) []
                |> Tuple.mapFirst List.singleton

        _ ->
            ( made.problems, reports )


{-| A record somewhere other than as a whole argument, whose fields could be handed over one by one.
-}
unsupported : Type -> Maybe Type
unsupported kind =
    case kind of
        Function (Record fields Nothing) result ->
            firstOf recordIn (Dict.values fields) |> orElse (unsupported result)

        Function argument result ->
            recordIn argument |> orElse (unsupported result)

        _ ->
            recordIn kind


recordIn : Type -> Maybe Type
recordIn kind =
    case kind of
        Record _ _ ->
            Just kind

        Named _ items ->
            firstOf recordIn items

        Tuple items ->
            firstOf recordIn items

        Function argument result ->
            recordIn argument |> orElse (recordIn result)

        _ ->
            Nothing


firstOf : (a -> Maybe b) -> List a -> Maybe b
firstOf look items =
    items |> List.filterMap look |> List.head


orElse : Maybe a -> Maybe a -> Maybe a
orElse other found =
    if found == Nothing then
        other

    else
        found


portProblems :
    Context
    -> ModuleKind
    -> Range
    -> Located TypeSyntax
    -> ResolveTypes.Annotation
    -> Reports
    -> ( List String, Reports )
portProblems context kind range (At place _) made reports =
    let
        shown =
            TypeText.mono made.scheme.variables

        wrong at expected found =
            reports |> report "R011" at expected found [] |> Tuple.mapFirst List.singleton
    in
    if not (List.isEmpty made.problems) then
        ( made.problems, reports )

    else if kind /= Port then
        wrong range "port module" "ordinary module"

    else
        case context.portRules |> List.filterMap (portPayload made.scheme.body) of
            [] ->
                wrong place "supported port shape" (shown made.scheme.body)

            payload :: _ ->
                if serialisable context payload then
                    ( [], reports )

                else
                    wrong place "closed serialisable port payload" (shown payload)


{-| What a port carries, if its type has the rule's shape and its message type is left open.
-}
portPayload : Type -> PortRule -> Maybe Type
portPayload kind rule =
    let
        matched =
            fits rule.shape.body kind (Just Dict.empty)
    in
    case matched |> Maybe.andThen (Dict.get rule.message) of
        Just (Variable _) ->
            matched |> Maybe.andThen (Dict.get rule.payload)

        _ ->
            Nothing


{-| What the variables of a shape stand for, or nothing when the type does not have that shape.
-}
fits : Type -> Type -> Maybe (Dict Int Type) -> Maybe (Dict Int Type)
fits shape kind matched =
    case ( matched, shape, kind ) of
        ( Nothing, _, _ ) ->
            Nothing

        ( Just found, Variable id, _ ) ->
            case Dict.get id found of
                Just earlier ->
                    matched |> onlyIf (earlier == kind)

                Nothing ->
                    Just (Dict.insert id kind found)

        ( _, Named left these, Named right those ) ->
            matched |> onlyIf (left == right) |> fitAll these those

        ( _, Function argument result, Function otherArgument otherResult ) ->
            matched |> fits argument otherArgument |> fits result otherResult

        ( _, Tuple these, Tuple those ) ->
            matched |> fitAll these those

        _ ->
            matched |> onlyIf (shape == kind)


fitAll : List Type -> List Type -> Maybe (Dict Int Type) -> Maybe (Dict Int Type)
fitAll these those matched =
    if List.length these == List.length those then
        List.map2 Tuple.pair these those |> List.foldl (\( one, other ) -> fits one other) matched

    else
        Nothing


onlyIf : Bool -> Maybe a -> Maybe a
onlyIf holds found =
    if holds then
        found

    else
        Nothing


serialisable : Context -> Type -> Bool
serialisable context kind =
    let
        policy =
            context.portPayload
    in
    case kind of
        Named name [] ->
            List.member name policy.atoms

        Named name items ->
            List.member name policy.containers && List.all (serialisable context) items

        Unit ->
            policy.unit

        Tuple items ->
            policy.tuples && List.all (serialisable context) items

        Record fields Nothing ->
            policy.records && List.all (serialisable context) (Dict.values fields)

        _ ->
            False



-- WHAT IS EXPOSED


{-| Everything that is declared, and what is chosen of it.
-}
type alias Choosing =
    { context : Context
    , declared : Declared
    , statics : Dict String ValueInfo
    , hasValue : String -> Bool
    , hasOperator : String -> Bool
    , chosen : Exports
    , seen : Dict String Name
    , reports : Reports
    }


{-| What a module exposes of its definitions with these names, its other values, its types and its operators.
-}
select :
    Context
    -> Declared
    -> Dict String ValueInfo
    -> Dict String defined
    -> Dict String operator
    -> Located Header
    -> Reports
    -> ( Exports, Reports )
select context declared statics defined operators (At _ (Header _ _ (At _ exposing_))) reports =
    case exposing_ of
        ExposeAll ->
            ( { values =
                    (Dict.keys defined ++ Dict.keys statics)
                        |> List.filter (\name -> not (Dict.member name context.added || ForeignSyntax.isPrivate name))
                        |> Set.fromList
              , types = declared.types |> Dict.map (\_ info -> isOpen info.shape)
              , operators = Set.fromList (Dict.keys operators)
              }
            , reports
            )

        Explicit items ->
            let
                done =
                    items
                        |> List.foldl choose
                            { context = context
                            , declared = declared
                            , statics = statics
                            , hasValue = \name -> Dict.member name defined || Dict.member name statics
                            , hasOperator = \name -> Dict.member name operators
                            , chosen = { values = Set.empty, types = Dict.empty, operators = Set.empty }
                            , seen = Dict.empty
                            , reports = reports
                            }
            in
            ( done.chosen, done.reports )


isOpen : TypeShape -> Bool
isOpen shape =
    case shape of
        Union _ ->
            True

        _ ->
            False


choose : Located Exposed -> Choosing -> Choosing
choose (At range item) choosing =
    case item of
        ExposedValue ((At _ text) as name) ->
            let
                next =
                    choosing |> once name ValueKey
            in
            if next.hasValue text then
                next |> chooseValue text

            else
                next |> missing "value" name (\damage -> List.member text damage.values)

        ExposedOperator ((At _ text) as name) ->
            let
                next =
                    choosing |> once name OperatorKey

                chosen =
                    next.chosen
            in
            if next.hasOperator text then
                { next | chosen = { chosen | operators = Set.insert text chosen.operators } }

            else
                next |> missing "operator" name (\damage -> List.member text damage.operators)

        ExposedType ((At _ text) as name) constructors ->
            let
                next =
                    choosing |> once name TypeKey
            in
            case Dict.get text next.declared.types of
                Just info ->
                    next |> chooseType range text constructors info

                Nothing ->
                    next |> missing "type" name (\damage -> List.member text damage.types)


chooseValue : String -> Choosing -> Choosing
chooseValue text choosing =
    let
        chosen =
            choosing.chosen
    in
    { choosing | chosen = { chosen | values = Set.insert text chosen.values } }


chooseType : Range -> String -> Bool -> TypeInfo -> Choosing -> Choosing
chooseType range text constructors info choosing =
    let
        chosen =
            choosing.chosen

        next =
            { choosing
                | chosen = { chosen | types = Dict.insert text (constructors && isOpen info.shape) chosen.types }
            }
    in
    case info.shape of
        Union cases ->
            if constructors then
                cases |> List.foldl (\one -> chooseValue one.name.name) next

            else
                next

        Alias body ->
            let
                told =
                    if constructors then
                        next.reports
                            |> tell "R013" range "custom union type" (aliasKind body ++ " '" ++ text ++ "'")

                    else
                        next.reports
            in
            if next.statics |> Dict.get text |> Maybe.map isRecordConstructor |> Maybe.withDefault False then
                { next | reports = told } |> chooseValue text

            else
                { next | reports = told }

        _ ->
            next


{-| Reports a name that is exposed a second time, and records what it stands for.
-}
once : Name -> (GlobalName -> OriginKey) -> Choosing -> Choosing
once ((At range text) as name) key choosing =
    let
        mention reports =
            reports |> Reports.mention (At range [ text ]) (key { home = choosing.context.home, name = text })
    in
    case Dict.get text choosing.seen of
        Just first ->
            { choosing
                | reports =
                    choosing.reports
                        |> Reports.duplicate "name exposed once" name first
                        |> Tuple.second
                        |> mention
            }

        Nothing ->
            { choosing | seen = Dict.insert text name choosing.seen, reports = mention choosing.reports }


missing : String -> Name -> (Context.Damage -> Bool) -> Choosing -> Choosing
missing kind (At range text) isDamaged choosing =
    let
        doubts =
            choosing.context
                |> damaged (\damage -> isDamaged damage || damage.unknownBindings || damage.imports)
    in
    if List.isEmpty doubts then
        { choosing
            | reports =
                choosing.reports
                    |> tell "R001"
                        range
                        (kind ++ " declared in this module")
                        ("unknown " ++ kind ++ " '" ++ text ++ "'")
        }

    else
        choosing
