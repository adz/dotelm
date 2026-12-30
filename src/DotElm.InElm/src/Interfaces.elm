module Interfaces exposing (canonical, create, mentioned, shown)

{-| What a checked module offers to the modules that import it.
-}

import Checked exposing (..)
import Context exposing (Context)
import Dict exposing (Dict)
import Infer exposing (Typed)
import Resolve exposing (ResolvedModule)
import Resolved exposing (Binding(..), Group(..), Head(..), Reference(..))
import Set exposing (Set)
import Syntax exposing (Associativity(..))


{-| Numbers a scheme's variables by where they first appear, so equal types are equal values. A record's remainder comes
before its fields, as it does wherever a definition is given its variables: uses name types by position.
-}
normal : Scheme -> Scheme
normal scheme =
    case scheme.variables of
        [] ->
            scheme

        variables ->
            let
                ( body, numbers ) =
                    renumber scheme.body Dict.empty

                own variable =
                    Dict.get variable.id numbers |> Maybe.map (\id -> { variable | id = id })
            in
            { variables = variables |> List.filterMap own |> List.sortBy .id, body = body }


numbered : Int -> Dict Int Int -> ( Int, Dict Int Int )
numbered id numbers =
    case Dict.get id numbers of
        Just number ->
            ( number, numbers )

        Nothing ->
            ( Dict.size numbers, Dict.insert id (Dict.size numbers) numbers )


renumber : Type -> Dict Int Int -> ( Type, Dict Int Int )
renumber kind numbers =
    case kind of
        Variable id ->
            numbers |> numbered id |> Tuple.mapFirst Variable

        Named _ [] ->
            ( kind, numbers )

        Named name items ->
            numbers |> each renumber items |> Tuple.mapFirst (Named name)

        Checked.Function argument result ->
            let
                ( first, after ) =
                    renumber argument numbers
            in
            renumber result after |> Tuple.mapFirst (Checked.Function first)

        Tuple items ->
            numbers |> each renumber items |> Tuple.mapFirst Tuple

        Record fields tail ->
            let
                ( rest, after ) =
                    case tail of
                        Just id ->
                            numbers |> numbered id |> Tuple.mapFirst Just

                        Nothing ->
                            ( Nothing, numbers )

                field ( name, item ) now =
                    renumber item now |> Tuple.mapFirst (Tuple.pair name)
            in
            after
                |> each field (Dict.toList fields)
                |> Tuple.mapFirst (\items -> Record (Dict.fromList items) rest)

        _ ->
            ( kind, numbers )


{-| Adds every named type in this one.
-}
mentioned : Type -> Set TypeName -> Set TypeName
mentioned kind found =
    case kind of
        Named name items ->
            items |> List.foldl mentioned (Set.insert (typeName name) found)

        Checked.Function argument result ->
            found |> mentioned argument |> mentioned result

        Tuple items ->
            items |> List.foldl mentioned found

        Record fields _ ->
            fields |> Dict.foldl (\_ item -> mentioned item) found

        _ ->
            found


{-| Only for a module without errors, missing cases included.
-}
create : Context -> ResolvedModule -> Typed -> Dict String (Dict String String) -> Interface
create context resolved typed needed =
    let
        definitions =
            typed.groups |> List.concatMap (definitionsOf context (Dict.fromList typed.schemes)) |> Dict.fromList

        named =
            definitions |> Dict.values |> List.map (\info -> ( info.name.name, info )) |> Dict.fromList

        value name =
            case Dict.get name resolved.statics of
                Just info ->
                    Just ( name, { info | scheme = normal info.scheme } )

                Nothing ->
                    Dict.get name named |> Maybe.map (Tuple.pair name)

        values =
            Set.toList resolved.exports.values |> List.filterMap value |> Dict.fromList

        types =
            offeredTypes context resolved

        operator name =
            Dict.get name resolved.operators
                |> Maybe.andThen (offeredOperator definitions)
                |> Maybe.map (Tuple.pair name)

        operators =
            Set.toList resolved.exports.operators |> List.filterMap operator |> Dict.fromList

        isReached name _ =
            Dict.member name values || List.any (\{ function } -> function.name.name == name) (Dict.values operators)

        exposed =
            Set.empty
                |> addAll (\info -> mentioned info.scheme.body) values
                |> addAll (\info -> mentioned info.function.scheme.body) operators
                |> addAll (\info found -> shown info |> List.foldl mentioned found) types

        isOwn ( home, name ) =
            home == ( context.home.package, context.home.name ) && Dict.member name types

        reference (( ( package, home ), name ) as key) =
            ( key
            , { name = { home = { package = package, name = home }, name = name }
              , parameters = parametersOf context resolved key
              , parameterNames = []
              , shape = Opaque
              , rules = []
              , parts = []
              }
            )
    in
    { home = context.home
    , values = values
    , types = types
    , operators = operators
    , referenced = Set.toList exposed |> List.filter (isOwn >> not) |> List.map reference |> Dict.fromList
    , needs = needed |> Dict.filter isReached |> Dict.map (\_ effects -> Dict.keys effects)
    }


addAll : (item -> found -> found) -> Dict String item -> found -> found
addAll add items found =
    items |> Dict.foldl (\_ item -> add item) found


{-| The types that a type's declaration shows.
-}
shown : TypeInfo -> List Type
shown info =
    case info.shape of
        Alias body ->
            [ body ]

        Union cases ->
            cases |> List.concatMap .arguments

        _ ->
            []


definitionsOf : Context -> Dict Int Scheme -> Group Type -> List ( Int, ValueInfo )
definitionsOf context schemes (Group { bindings }) =
    let
        one (Binding { head }) =
            case head of
                Resolved.Function binder _ ->
                    Dict.get binder.id schemes
                        |> Maybe.map
                            (\scheme ->
                                ( binder.id
                                , { name = { home = context.home, name = binder.name }
                                  , scheme = normal scheme
                                  , kind = Definition
                                  }
                                )
                            )

                -- Elm has no destructuring at the top of a module.
                Destructure _ ->
                    Nothing
    in
    bindings |> List.filterMap one


offeredTypes : Context -> ResolvedModule -> Dict String TypeInfo
offeredTypes context resolved =
    let
        { int, float, char, string, list } =
            context.language

        intrinsic =
            [ int, float, char, string, list ]

        one name isOpen =
            Dict.get name resolved.types |> Maybe.map (\info -> { info | shape = shapeOf isOpen info })

        shapeOf isOpen info =
            case info.shape of
                Union cases ->
                    if List.member info.name intrinsic then
                        Intrinsic

                    else if isOpen then
                        Union (cases |> List.map (\item -> { item | scheme = normal item.scheme }))

                    else
                        Opaque

                shape ->
                    shape

        -- A type that exists only in the syntax is offered by the module it is named after.
        header _ info found =
            if info.name.home == context.home && not (Dict.member info.name.name resolved.types) then
                Dict.insert info.name.name info found

            else
                found

        declared =
            resolved.exports.types
                |> Dict.toList
                |> List.filterMap (\( name, isOpen ) -> one name isOpen |> Maybe.map (Tuple.pair name))
                |> Dict.fromList
    in
    context.headers |> Dict.foldl header declared


offeredOperator : Dict Int ValueInfo -> Resolved.Operator -> Maybe OperatorInfo
offeredOperator definitions operator =
    let
        target =
            case operator.function of
                Resolved.Local id ->
                    Dict.get id definitions

                Resolved.Global info ->
                    Just info

                Broken _ ->
                    Nothing

                Gap _ ->
                    Nothing

        offered info =
            { name = operator.name
            , function = info
            , precedence = operator.precedence
            , associativity = operator.associativity
            }
    in
    target |> Maybe.map offered


{-| The parameters of a type that is mentioned, wherever it was declared. A kernel's own type has none: it is only known
by the signatures that mention it.
-}
parametersOf : Context -> ResolvedModule -> TypeName -> List VariableInfo
parametersOf context resolved (( home, name ) as key) =
    let
        own =
            if home == ( context.home.package, context.home.name ) then
                Dict.get name resolved.types

            else
                Nothing

        offered =
            case Dict.get home context.dependencies of
                Just (Ready contract) ->
                    Dict.get name contract.types

                _ ->
                    Nothing

        fromOthers _ dependency found =
            case ( found, dependency ) of
                ( Nothing, Ready contract ) ->
                    Dict.get key contract.referenced

                _ ->
                    found

        orElse next found =
            if found == Nothing then
                next ()

            else
                found
    in
    own
        |> orElse (\() -> Dict.get key context.headers)
        |> orElse (\() -> offered)
        |> orElse (\() -> context.dependencies |> Dict.foldl fromOthers Nothing)
        |> Maybe.map .parameters
        |> Maybe.withDefault []



-- A TEXT FOR AN INTERFACE


{-| A description that is the same for two interfaces exactly when nothing an importer could notice differs.
-}
canonical : Interface -> String
canonical contract =
    let
        value name info =
            [ "\nvalue", word name ] ++ kindParts info.kind ++ schemeParts info.scheme

        typeParts name info =
            [ "\ntype", word name ] ++ shapeParts info

        operator name info =
            [ "\noperator", word name, sideText info.associativity ++ String.fromInt info.precedence ]
                ++ nameParts info.function.name
                ++ schemeParts info.function.scheme

        reference _ info =
            "\nmentions" :: nameParts info.name ++ variableParts info.parameters

        needs name effects =
            [ "\nneeds", word name ] ++ List.map word effects

        section parts items =
            items |> Dict.toList |> List.concatMap (\( name, item ) -> parts name item)
    in
    [ nameParts { home = contract.home, name = "" }
    , section value contract.values
    , section typeParts contract.types
    , section operator contract.operators
    , section reference contract.referenced
    , section needs contract.needs
    ]
        |> List.concat
        |> List.map (\part -> part ++ " ")
        |> String.concat
        |> (++) "interface 1\n"


{-| Every name is written with its length, so no two different interfaces can run together into the same text.
-}
word : String -> String
word text =
    String.fromInt (String.length text) ++ ":" ++ text


nameParts : GlobalName -> List String
nameParts { home, name } =
    word home.package :: String.fromInt (List.length home.name) :: List.map word home.name ++ [ word name ]


ruleParts : Rule -> List String
ruleParts rule =
    case rule of
        Holds name count ->
            ("holds" ++ String.fromInt count) :: nameParts name

        Inside name ->
            "inside" :: nameParts name

        Given index ->
            [ "given" ++ String.fromInt index ]

        InField label inner ->
            "field" :: word label :: ruleParts inner

        InItem index inner ->
            ("item" ++ String.fromInt index) :: ruleParts inner

        InArgument index inner ->
            ("argument" ++ String.fromInt index) :: ruleParts inner

        InInput inner ->
            "input" :: ruleParts inner

        InOutput inner ->
            "output" :: ruleParts inner


sideText : Associativity -> String
sideText side =
    case side of
        LeftFirst ->
            "left"

        RightFirst ->
            "right"

        NoneFirst ->
            "non"


kindParts : ValueKind -> List String
kindParts kind =
    case kind of
        Constructor owner index ->
            ("constructor" ++ String.fromInt index) :: nameParts owner

        RecordConstructor fields ->
            ("record" ++ String.fromInt (List.length fields)) :: List.map word fields

        _ ->
            [ "value" ]


schemeParts : Scheme -> List String
schemeParts scheme =
    variableParts scheme.variables ++ writeType identity scheme.body []


variableParts : List VariableInfo -> List String
variableParts variables =
    let
        one variable =
            [ String.fromInt variable.id
            , constraintText variable.constraint
                ++ (if variable.recordOnly then
                        "-row"

                    else
                        ""
                   )
            ]
    in
    String.fromInt (List.length variables) :: List.concatMap one variables


constraintText : Constraint -> String
constraintText constraint =
    case constraint of
        Unconstrained ->
            "any"

        Number ->
            "number"

        Comparable ->
            "comparable"

        Appendable ->
            "appendable"

        CompAppend ->
            "compappend"


{-| Writes a type before what follows it, with `order` for the numbers of its variables.
-}
writeType : (Int -> Int) -> Type -> List String -> List String
writeType order kind rest =
    let
        all items =
            items |> List.foldr (writeType order) rest

        variable id =
            "v" ++ String.fromInt (order id)
    in
    case kind of
        Variable id ->
            variable id :: rest

        Named name items ->
            (("n" ++ String.fromInt (List.length items)) :: nameParts name) ++ all items

        Checked.Function argument result ->
            "f" :: writeType order argument (writeType order result rest)

        Unit ->
            "u" :: rest

        Tuple items ->
            ("t" ++ String.fromInt (List.length items)) :: all items

        Record fields tail ->
            ("r" ++ String.fromInt (Dict.size fields))
                :: (tail |> Maybe.map variable |> Maybe.withDefault "closed")
                :: Dict.foldr (\name item after -> word name :: writeType order item after) rest fields

        -- An interface has no unknown types.
        Poison _ ->
            rest


shapeParts : TypeInfo -> List String
shapeParts info =
    let
        -- Parameters have no order of appearance to number them by, but their own order is what matters.
        numbers =
            info.parameters |> List.indexedMap (\index variable -> ( variable.id, index )) |> Dict.fromList

        order id =
            Dict.get id numbers |> Maybe.withDefault id

        constructor item =
            word item.name.name
                :: String.fromInt (List.length item.arguments)
                :: List.foldr (writeType order) [] item.arguments
    in
    variableParts (info.parameters |> List.indexedMap (\index variable -> { variable | id = index }))
        ++ (case info.shape of
                Opaque ->
                    [ "opaque" ]

                Intrinsic ->
                    [ "intrinsic" ]

                Alias body ->
                    "alias" :: writeType order body []

                Union cases ->
                    ("union" ++ String.fromInt (List.length cases)) :: List.concatMap constructor cases
           )
        ++ List.concatMap ruleParts info.rules
