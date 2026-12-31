module Effects exposing (json)

{-| What a program can get to outside itself, whether or not a run goes that far: an effect that a .NET function is
marked
with, or a service that it needs from its host.
-}

import Checked exposing (GlobalName)
import Core exposing (Definition, Expr(..), Form(..), Module)
import Dict exposing (Dict)
import Editor.Json exposing (encodeArray, encodeFields, encodeString)
import Provided exposing (Provided)
import Set exposing (Set)
import Syntax exposing (Range(..))


type alias Key =
    ( String, List String, String )


{-| Where a function of .NET is used: the module, the definition, and the number of the place.
-}
type alias Use =
    { home : Module, owner : String, site : Int }


type alias Reached =
    { seen : Set Key, uses : Dict String Use }


{-| Everything in reach of these functions, as JSON. `paths` says where the source of each module is.
-}
json : Provided -> Dict ( String, List String ) String -> List Module -> List GlobalName -> List String -> String
json provided paths modules roots claims =
    let
        definitions =
            modules
                |> List.concatMap
                    (\home ->
                        home.definitions
                            |> List.concatMap Tuple.second
                            |> List.map (\definition -> ( keyOf definition.name, ( home, definition ) ))
                    )
                |> Dict.fromList
    in
    roots
        |> List.map keyOf
        |> List.foldl (reach definitions) { seen = Set.empty, uses = Dict.empty }
        |> .uses
        |> Dict.toList
        |> List.concatMap (found provided paths)
        |> List.sortBy Tuple.first
        |> List.map Tuple.second
        |> (++) claims
        |> encodeArray


reach : Dict Key ( Module, Definition ) -> Key -> Reached -> Reached
reach definitions key reached =
    if Set.member key reached.seen then
        reached

    else
        case Dict.get key definitions of
            Nothing ->
                reached

            Just ( home, definition ) ->
                usesIn definitions home definition.name.name definition.body { reached | seen = Set.insert key reached.seen }


usesIn : Dict Key ( Module, Definition ) -> Module -> String -> Expr -> Reached -> Reached
usesIn definitions home owner (Expr _ site form) reached =
    let
        after =
            case form of
                External view _ ->
                    if Dict.member view reached.uses then
                        reached

                    else
                        { reached | uses = Dict.insert view { home = home, owner = owner, site = site } reached.uses }

                Global name _ ->
                    reach definitions (keyOf name) reached

                _ ->
                    reached
    in
    Core.children form |> List.foldl (usesIn definitions home owner) after


{-| What one function of .NET does, with what to sort it by.
-}
found :
    Provided
    -> Dict ( String, List String ) String
    -> ( String, Use )
    -> List ( ( Int, String, String ), String )
found { outside, effects } paths ( view, { home, owner, site } ) =
    let
        last separator text =
            text |> String.split separator |> List.reverse |> List.head |> Maybe.withDefault text

        function =
            last " " view

        line =
            case home.sites |> List.drop site |> List.head of
                Just (Range _ startLine _ _ _ _) ->
                    startLine

                Nothing ->
                    0

        shown kind name =
            ( ( if kind == "service" then
                    1

                else
                    0
              , name
              , function
              )
            , encodeFields
                [ ( "kind", encodeString kind )
                , ( "name", encodeString name )
                , ( "function", encodeString function )
                , ( "path"
                  , paths |> Dict.get ( home.home.package, home.home.name ) |> Maybe.withDefault "" |> encodeString
                  )
                , ( "line", String.fromInt line )
                , ( "owner", encodeString (String.join "." home.home.name ++ "." ++ owner) )
                ]
            )

        services =
            Dict.get view outside.functions |> Maybe.map .needs |> Maybe.withDefault []
    in
    (Dict.get view effects |> Maybe.withDefault [] |> List.map (shown "effect"))
        ++ (services |> List.map (last "." >> last "/" >> shown "service"))


keyOf : GlobalName -> Key
keyOf { home, name } =
    ( home.package, home.name, name )
