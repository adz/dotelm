module Scope exposing (Candidate(..), Scope, empty, expose, nameOf, qualified, qualify, replace, unqualified)

{-| Everything imports bring in for one kind of name.
-}

import Checked exposing (GlobalName)
import Dict exposing (Dict)


{-| One thing a name could mean, and the errors that leave it unknown. The same thing imported twice has one name, so it
is not ambiguous.
-}
type Candidate a
    = Known GlobalName a
    | Unusable GlobalName (List String)


type alias Scope a =
    { unqualified : Dict String (List (Candidate a)), qualified : Dict ( String, String ) (List (Candidate a)) }


empty : Scope a
empty =
    { unqualified = Dict.empty, qualified = Dict.empty }


expose : String -> Candidate a -> Scope a -> Scope a
expose name candidate scope =
    { scope | unqualified = Dict.update name (add candidate) scope.unqualified }


{-| The name means only this from here on.
-}
replace : String -> Candidate a -> Scope a -> Scope a
replace name candidate scope =
    { scope | unqualified = Dict.insert name [ candidate ] scope.unqualified }


qualify : String -> String -> Candidate a -> Scope a -> Scope a
qualify qualifier name candidate scope =
    { scope | qualified = Dict.update ( qualifier, name ) (add candidate) scope.qualified }


unqualified : String -> Scope a -> List (Candidate a)
unqualified name scope =
    scope.unqualified |> Dict.get name |> Maybe.withDefault []


qualified : String -> String -> Scope a -> List (Candidate a)
qualified qualifier name scope =
    scope.qualified |> Dict.get ( qualifier, name ) |> Maybe.withDefault []


nameOf : Candidate a -> GlobalName
nameOf candidate =
    case candidate of
        Known name _ ->
            name

        Unusable name _ ->
            name


{-| Puts it in the place of an earlier candidate for the same thing, or else last.
-}
add : Candidate a -> Maybe (List (Candidate a)) -> Maybe (List (Candidate a))
add candidate found =
    let
        put candidates =
            case candidates of
                [] ->
                    [ candidate ]

                first :: rest ->
                    if nameOf first == nameOf candidate then
                        candidate :: rest

                    else
                        first :: put rest
    in
    found |> Maybe.withDefault [] |> put |> Just
