module Finishing exposing (finish)

{-| Makes a whole program faster in the ways that only a finished one can have. Tests and checks do without these, so
that they are ready sooner.
-}

import Checked exposing (GlobalName, TypeName)
import Dict
import Flat exposing (Method)
import Flattening
import Marks
import Needed
import Set exposing (Set)
import Specialised
import Unwrapped


{-| `bound` are the types that a library has a .NET class for, and `roots` what other code can call.
-}
finish : Set TypeName -> List GlobalName -> Flattening.Program -> Flattening.Program
finish bound roots program =
    let
        called =
            roots
                |> List.map (\{ home, name } -> ( home.package, home.name, name ))
                |> Set.fromList

        isRoot : Method -> Bool
        isRoot { home, name, isTop } =
            isTop && Set.member ( home.package, home.name, name ) called

        ids =
            program.methods |> List.filter isRoot |> List.map .id

        bare =
            { program | methods = Specialised.run program.methods }
                |> Unwrapped.run bound ids

        methods =
            bare.methods
                |> Needed.only (Dict.values bare.contents ++ ids)
                |> Marks.run

        left =
            methods |> List.map .id |> Set.fromList
    in
    { bare | methods = methods, values = bare.values |> List.filter (\id -> Set.member id left) }
