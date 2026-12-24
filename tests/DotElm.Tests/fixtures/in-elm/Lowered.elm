module Lowered exposing (damaged, lowered)

{-| The core of a module that has been checked.
-}

import Checked exposing (Dependency(..), Interface, distinct)
import Checking
import Context exposing (Context)
import Core
import Dict exposing (Dict)
import Lower
import Meanings exposing (Meanings)


source :
    Meanings
    -> Dict ( String, List String ) Interface
    -> Context
    -> String
    -> Checking.Result
    -> Interface
    -> Lower.Source
source meanings interfaces context text result contract =
    { home = context.home
    , text = text
    , language = context.language
    , meanings = meanings
    , interfaces = interfaces
    , types = result.resolved.types
    , typed = result.typed
    , contract = contract
    }


lowered :
    Meanings
    -> Dict ( String, List String ) Interface
    -> Context
    -> String
    -> Checking.Result
    -> Maybe (Result (List String) Core.Module)
lowered meanings interfaces context text result =
    case result.dependency of
        Ready contract ->
            source meanings interfaces context text result contract |> Lower.lower |> Just

        Blocked _ _ _ ->
            Nothing


{-| What is said when a module that has errors is lowered all the same, and when what is known of its types is lost.
-}
damaged : Meanings -> Dict ( String, List String ) Interface -> Context -> String -> Checking.Result -> List String
damaged meanings interfaces context text result =
    let
        whole =
            source meanings
                interfaces
                context
                text
                result
                { home = context.home
                , values = Dict.empty
                , types = Dict.empty
                , operators = Dict.empty
                , referenced = Dict.empty
                }

        said item =
            case Lower.lower item of
                Ok _ ->
                    "nothing"

                Err faults ->
                    -- The module's own errors are named by their place.
                    faults |> List.filter (String.startsWith "src/" >> not) |> distinct |> String.join "; "
    in
    [ said whole, said { whole | types = Dict.empty } ]
