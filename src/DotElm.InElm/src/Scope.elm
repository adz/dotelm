module Scope exposing
    ( Candidate(..), Scope, empty, nameOf
    , expose, exposeAll, qualify, qualifyAll, replace
    , known, qualified, unqualified
    )

{-| Everything imports bring in for one kind of name.

A module that is imported as a whole is kept as it is, and a name is looked for in it when something asks. Most modules
use few of the names that they could.

@docs Candidate, Scope, empty, nameOf
@docs expose, exposeAll, qualify, qualifyAll, replace
@docs known, qualified, unqualified

-}

import Checked exposing (GlobalName)
import Dict exposing (Dict)


{-| One thing a name could mean, and the errors that leave it unknown. The same thing imported twice has one name, so it
is not ambiguous.
-}
type Candidate a
    = Known GlobalName a
    | Unusable GlobalName (List String)


{-| `count` numbers what was added, because an error names the candidates in that order.
-}
type alias Scope a =
    { count : Int, bare : Names a, qualifiers : Dict String (Names a) }


{-| Names that were added one by one, the last one first, and all names of modules.
-}
type alias Names a =
    { single : Dict String (List (Single a)), whole : List ( Int, Dict String a ) }


{-| `isOnly` when nothing that was added before counts any more.
-}
type alias Single a =
    { at : Int, isOnly : Bool, candidate : Candidate a }


empty : Scope a
empty =
    { count = 0, bare = nothing, qualifiers = Dict.empty }


nothing : Names a
nothing =
    { single = Dict.empty, whole = [] }


expose : String -> Candidate a -> Scope a -> Scope a
expose name candidate scope =
    { scope | count = scope.count + 1, bare = scope.bare |> withSingle scope.count False name candidate }


{-| The name means only this from here on, until something else is added.
-}
replace : String -> Candidate a -> Scope a -> Scope a
replace name candidate scope =
    { scope | count = scope.count + 1, bare = scope.bare |> withSingle scope.count True name candidate }


exposeAll : Dict String a -> Scope a -> Scope a
exposeAll infos scope =
    { scope | count = scope.count + 1, bare = scope.bare |> withWhole scope.count infos }


qualify : String -> String -> Candidate a -> Scope a -> Scope a
qualify qualifier name candidate scope =
    scope |> under qualifier (withSingle scope.count False name candidate)


qualifyAll : String -> Dict String a -> Scope a -> Scope a
qualifyAll qualifier infos scope =
    scope |> under qualifier (withWhole scope.count infos)


under : String -> (Names a -> Names a) -> Scope a -> Scope a
under qualifier change scope =
    { scope
        | count = scope.count + 1
        , qualifiers = scope.qualifiers |> Dict.update qualifier (Maybe.withDefault nothing >> change >> Just)
    }


withSingle : Int -> Bool -> String -> Candidate a -> Names a -> Names a
withSingle at isOnly name candidate names =
    let
        single =
            { at = at, isOnly = isOnly, candidate = candidate }
    in
    { names | single = names.single |> Dict.update name (Maybe.withDefault [] >> (::) single >> Just) }


withWhole : Int -> Dict String a -> Names a -> Names a
withWhole at infos names =
    { names | whole = ( at, infos ) :: names.whole }


unqualified : String -> Scope { info | name : GlobalName } -> List (Candidate { info | name : GlobalName })
unqualified name scope =
    scope.bare |> found name


qualified : String -> String -> Scope { info | name : GlobalName } -> List (Candidate { info | name : GlobalName })
qualified qualifier name scope =
    scope.qualifiers |> Dict.get qualifier |> Maybe.map (found name) |> Maybe.withDefault []


found : String -> Names { info | name : GlobalName } -> List (Candidate { info | name : GlobalName })
found name names =
    let
        single =
            names.single |> Dict.get name |> Maybe.withDefault []

        from =
            single |> List.filter .isOnly |> List.head |> Maybe.map .at |> Maybe.withDefault 0

        inModule ( at, infos ) =
            infos |> Dict.get name |> Maybe.map (\info -> ( at, Known info.name info ))
    in
    (single |> List.map (\one -> ( one.at, one.candidate )))
        ++ (names.whole |> List.filterMap inModule)
        |> List.filter (\( at, _ ) -> at >= from)
        |> List.sortBy Tuple.first
        |> List.foldl (Tuple.second >> add) []


{-| Everything that a name can mean here. What was brought in twice is there twice.
-}
known : Scope a -> List a
known scope =
    let
        usable { candidate } =
            case candidate of
                Known _ info ->
                    Just info

                Unusable _ _ ->
                    Nothing

        inNames names =
            (names.single |> Dict.values |> List.concat |> List.filterMap usable)
                ++ (names.whole |> List.concatMap (Tuple.second >> Dict.values))
    in
    (scope.bare :: Dict.values scope.qualifiers) |> List.concatMap inNames


nameOf : Candidate a -> GlobalName
nameOf candidate =
    case candidate of
        Known name _ ->
            name

        Unusable name _ ->
            name


{-| Puts it in the place of an earlier candidate for the same thing, or else last.
-}
add : Candidate a -> List (Candidate a) -> List (Candidate a)
add candidate candidates =
    case candidates of
        [] ->
            [ candidate ]

        first :: rest ->
            if nameOf first == nameOf candidate then
                candidate :: rest

            else
                first :: add candidate rest
