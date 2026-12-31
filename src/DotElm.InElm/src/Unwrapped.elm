module Unwrapped exposing (run)

{-| Leaves out the object of a type with one case that has one value, as `type Id = Id Int` is: a finished program has
the number itself. A wrapper stays when .NET code, display or equality can see its representation.
-}

import Checked exposing (Type(..), TypeName, typeName)
import Core exposing (Place(..), Step(..), Test(..), Tree(..))
import Dict exposing (Dict)
import Flat exposing (Code(..), Method, Op(..), substitute)
import Flattening exposing (Layout)
import Set exposing (Set)
import Types


{-| Each type to leave out, with the variables of its parameters and the type of its value.
-}
type alias Wrapped =
    Dict TypeName ( List Int, Type )


{-| The program without such objects. `bound` are the types that a library has, and `roots` the methods that other code
can call, so it sees the types of those.
-}
run : Set TypeName -> List Int -> Flattening.Program -> Flattening.Program
run bound roots program =
    let
        seen =
            seenOf (Set.fromList roots) program

        wrapper name { info } =
            case info.cases of
                [ ( _, [ kind ] ) ] ->
                    if
                        Set.member name seen
                            || Set.member name bound
                            || Dict.member name program.contents
                            || Set.member name (within program.types (namesIn kind []))
                    then
                        Nothing

                    else
                        Just ( List.map .id info.parameters, kind )

                _ ->
                    Nothing

        wrapped =
            program.types
                |> Dict.toList
                |> List.filterMap (\( name, layout ) -> wrapper name layout |> Maybe.map (Tuple.pair name))
                |> Dict.fromList
    in
    if Dict.isEmpty wrapped then
        program

    else
        { program
            | methods = program.methods |> List.map (bareMethod wrapped)
            , types = program.types |> Dict.map (\_ -> bareLayout wrapped)
        }


namesIn : Type -> List TypeName -> List TypeName
namesIn kind found =
    case kind of
        Named name items ->
            typeName name :: List.foldl namesIn found items

        Checked.Tuple items ->
            List.foldl namesIn found items

        Function argument result ->
            namesIn argument (namesIn result found)

        Checked.Record fields _ ->
            Dict.values fields |> List.foldl namesIn found

        _ ->
            found


{-| These types and all that values of them can have in them.
-}
within : Dict TypeName Layout -> List TypeName -> Set TypeName
within types starts =
    let
        inside waiting found =
            case waiting of
                [] ->
                    found

                name :: rest ->
                    if Set.member name found then
                        inside rest found

                    else
                        inside
                            (Dict.get name types
                                |> Maybe.map (.info >> .cases)
                                |> Maybe.withDefault []
                                |> List.concatMap Tuple.second
                                |> List.foldl namesIn rest
                            )
                            (Set.insert name found)
    in
    inside starts Set.empty


{-| Equality can see the wrapper's identity: one object holding NaN equals itself, but a bare NaN does not.
-}
isBlind : String -> Bool
isBlind view =
    String.startsWith "Elm.Kernel." view
        && not (String.startsWith "Elm.Kernel.Debug." view)
        && view /= "Elm.Kernel.Utils.equal"
        && view /= "Elm.Kernel.Utils.notEqual"


type alias Seen =
    { names : Set TypeName, variables : Set Int }


observe : Type -> Seen -> Seen
observe kind found =
    { names = namesIn kind [] |> List.foldl Set.insert found.names
    , variables = Types.mentioned kind found.variables
    }


observedIn : Set Int -> Method -> Seen
observedIn roots method =
    let
        look (Code kind _ op) found =
            case op of
                External view types items ->
                    if isBlind view then
                        found

                    else
                        (kind :: types ++ List.map (\(Code given _ _) -> given) items)
                            |> List.foldl observe found

                _ ->
                    found

        empty =
            { names = Set.empty, variables = Set.empty }
    in
    (if Set.member method.id roots then
        (method.result :: List.map .kind method.parameters) |> List.foldl observe empty

     else
        empty
    )
        |> Flat.fold look method.body


{-| An observer may only know a variable. Follow each instantiation of it through calls, closures and values,
including through a caller that is itself generic.
-}
seenOf : Set Int -> Flattening.Program -> Set TypeName
seenOf roots program =
    let
        methods =
            program.methods |> List.map (\method -> ( method.id, method )) |> Dict.fromList

        seen =
            program.methods |> List.map (\method -> ( method.id, observedIn roots method )) |> Dict.fromList

        waiting =
            seen
                |> Dict.toList
                |> List.filter (Tuple.second >> .variables >> Set.isEmpty >> not)
                |> List.map Tuple.first

        step called ( caller, given ) known =
            case ( Dict.get called known, Dict.get caller known ) of
                ( Just inner, Just outer ) ->
                    let
                        after =
                            inner.variables
                                |> Set.foldl (\id -> observe (substitute given (Variable id))) outer

                        sizes observed =
                            ( Set.size observed.names, Set.size observed.variables )
                    in
                    if sizes after == sizes outer then
                        Nothing

                    else
                        Just (Dict.insert caller after known)

                _ ->
                    Nothing

        found =
            if List.isEmpty waiting then
                seen

            else
                Flattening.propagate (Flattening.callersOf methods) step waiting seen
    in
    found |> Dict.foldl (\_ one -> Set.union one.names) Set.empty |> Set.toList |> within program.types


bare : Wrapped -> Type -> Type
bare wrapped kind =
    case kind of
        Named name items ->
            case Dict.get (typeName name) wrapped of
                Just ( variables, inner ) ->
                    inner |> substitute (Dict.fromList (List.map2 Tuple.pair variables items)) |> bare wrapped

                Nothing ->
                    if List.isEmpty items then
                        kind

                    else
                        Named name (List.map (bare wrapped) items)

        Checked.Tuple items ->
            Checked.Tuple (List.map (bare wrapped) items)

        Function argument result ->
            Function (bare wrapped argument) (bare wrapped result)

        Checked.Record fields rest ->
            Checked.Record (fields |> Dict.map (\_ -> bare wrapped)) rest

        _ ->
            kind


bareLayout : Wrapped -> Layout -> Layout
bareLayout wrapped layout =
    let
        info =
            layout.info
    in
    { layout | info = { info | cases = info.cases |> List.map (Tuple.mapSecond (List.map (bare wrapped))) } }


bareMethod : Wrapped -> Method -> Method
bareMethod wrapped method =
    let
        change =
            bare wrapped
    in
    { method
        | parameters = method.parameters |> List.map (Flat.retypedParameter change)
        , captures = method.captures |> List.map (Flat.retypedParameter change)
        , result = change method.result
        , keys = method.keys |> List.map change
        , body = bareCode wrapped method.body
    }


isWrapper : Wrapped -> Core.Case -> Bool
isWrapper wrapped { owner } =
    Dict.member (typeName owner) wrapped


barePlace : Wrapped -> Place -> Place
barePlace wrapped place =
    case place of
        SubjectPlace ->
            place

        PartPlace whole step kind ->
            case step of
                Argument constructor _ ->
                    if isWrapper wrapped constructor then
                        barePlace wrapped whole

                    else
                        PartPlace (barePlace wrapped whole) step kind

                _ ->
                    PartPlace (barePlace wrapped whole) step kind


bareTree : Wrapped -> Tree -> Tree
bareTree wrapped tree =
    let
        switch place cases otherwise =
            Switch (barePlace wrapped place)
                (cases |> List.map (Tuple.mapSecond (bareTree wrapped)))
                (otherwise |> Maybe.map (bareTree wrapped))
    in
    case tree of
        Leaf branch places ->
            Leaf branch (List.map (barePlace wrapped) places)

        Switch place cases otherwise ->
            case cases of
                ( CaseTest constructor, only ) :: _ ->
                    if isWrapper wrapped constructor then
                        bareTree wrapped only

                    else
                        switch place cases otherwise

                _ ->
                    switch place cases otherwise

        Stuck _ ->
            tree


bareCode : Wrapped -> Code -> Code
bareCode wrapped code =
    let
        changed =
            code |> Flat.mapChildren (bareCode wrapped) |> Flat.retyped (bare wrapped)

        (Code kind site op) =
            changed

        types =
            Dict.map (\_ -> bare wrapped)
    in
    case op of
        Case constructor [ item ] ->
            if isWrapper wrapped constructor then
                item

            else
                changed

        Part target (Argument constructor _) ->
            if isWrapper wrapped constructor then
                target

            else
                changed

        Match subject tree branches ->
            case ( bareTree wrapped tree, branches ) of
                ( Leaf _ [ SubjectPlace ], [ ( [ parameter ], body ) ] ) ->
                    Code kind site (Let parameter subject body)

                ( other, _ ) ->
                    Code kind site (Match subject other branches)

        Call id given items ->
            Code kind site (Call id (types given) items)

        Closure id given ->
            Code kind site (Closure id (types given))

        Value id given ->
            Code kind site (Value id (types given))

        _ ->
            changed
