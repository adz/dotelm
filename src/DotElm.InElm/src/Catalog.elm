module Catalog exposing (Catalog, Package, Profile, Source, read)

{-| The libraries that come with the compiler, and the small trusted part of them that Elm cannot check: what the
JavaScript promises. All that is known about particular libraries comes from the texts given here.
-}

import Checked exposing (..)
import Context exposing (Language, PayloadPolicy, PortRule)
import Dict exposing (Dict)
import Json
import Parsing
import Reports
import ResolveTypes
import Set exposing (Set)
import Syntax exposing (Declaration(..), Header(..), Import, Located(..), ManagerEntry(..), ModuleKind(..))


type alias Catalog =
    { packages : Dict String Package, profile : Profile }


{-| `needs` has the packages it may import from. `views` has the signature of each kernel name for the definitions that
use it: by module, definition and kernel name. `added` has what the headers of effect modules add to them. An
`unavailable` module needs packages that are not here.
-}
type alias Package =
    { exposed : List (List String)
    , unavailable : Dict (List String) (List String)
    , needs : List String
    , sources : Dict (List String) Source
    , views : Dict (List String) (Dict String (Dict (List String) ValueInfo))
    , added : Dict (List String) (Dict String ValueInfo)
    }


{-| What every module starts with.
-}
type alias Profile =
    { language : Language
    , headers : Dict TypeName TypeInfo
    , defaults : List Import
    , portRules : List PortRule
    , portPayload : PayloadPolicy
    }


type alias Source =
    { home : ModuleId, path : String, tree : Parsing.Report }



-- THE FILES THEMSELVES


{-| A line that starts at the margin with the indented lines after it. `owners` are the names after `in`. What a line
with `given` says is for making programs, and is left out.
-}
type alias Entry =
    { text : String, owners : List String, isGiven : Bool }


entries : String -> List Entry
entries text =
    text |> String.lines |> List.foldl addLine [] |> List.reverse


addLine : String -> List Entry -> List Entry
addLine line found =
    let
        trimmed =
            String.trim line
    in
    if trimmed == "" || String.startsWith "--" trimmed then
        found

    else
        case found of
            last :: earlier ->
                if String.startsWith " " line then
                    continued trimmed last :: earlier

                else
                    { text = trimmed, owners = [], isGiven = False } :: found

            [] ->
                [ { text = trimmed, owners = [], isGiven = False } ]


continued : String -> Entry -> Entry
continued line entry =
    if String.startsWith "in " line then
        { entry | owners = entry.owners ++ String.words (String.dropLeft 3 line) }

    else if String.startsWith "given " line then
        { entry | isGiven = True }

    else if entry.isGiven && List.isEmpty entry.owners then
        entry

    else
        { entry | text = entry.text ++ " " ++ line }


{-| Splits `head : rest`.
-}
parted : String -> ( String, String )
parted text =
    case String.indexes " : " text of
        at :: _ ->
            ( String.left at text |> String.trim, String.dropLeft (at + 3) text |> String.trim )

        [] ->
            ( text, "" )


names : String -> List String
names text =
    String.split "." text


{-| The module and the name in it.
-}
divided : List String -> ( List String, String )
divided parts =
    case List.reverse parts of
        last :: path ->
            ( List.reverse path, last )

        [] ->
            ( [], "" )


unknowns : Int -> List VariableInfo
unknowns count =
    List.range 0 (count - 1) |> List.map (\id -> { id = id, constraint = Unconstrained, recordOnly = False })


type alias Known =
    Dict (List String) TypeInfo


{-| Reads a type written with full names only, so that it means the same wherever it is used.
-}
signature : Known -> String -> Result String Scheme
signature known text =
    let
        tree =
            Parsing.parse ("module Catalog exposing (..)\nentry : " ++ text ++ "\nentry = ()\n")

        home =
            { package = "", name = [ "Catalog" ] }

        imported (At range parts) reports =
            case Dict.get parts known of
                Just info ->
                    ( Ok info, reports )

                Nothing ->
                    reports
                        |> Reports.report "K002" range "a declared type" ("unknown type " ++ String.join "." parts) []
                        |> Tuple.mapFirst (List.singleton >> Err)

        written (At _ declaration) =
            case declaration of
                TypeAnnotation _ kind ->
                    Just kind

                _ ->
                    Nothing
    in
    case ( tree.errors, tree.declarations |> List.filterMap written ) of
        ( [], [ kind ] ) ->
            let
                ( declared, reports ) =
                    Reports.empty "" |> ResolveTypes.declare home tree.declarations imported

                ( found, after ) =
                    reports |> ResolveTypes.annotation declared kind
            in
            case after.errors of
                [] ->
                    Ok found.scheme

                error :: _ ->
                    Err (error.found ++ " in " ++ text)

        _ ->
            Err ("no type: " ++ text)



-- READING EVERYTHING


{-| What is read of one package before types, which may come from other packages, are looked at.
-}
type alias Draft =
    { id : String, name : String, manifest : Json.Json, entries : List Entry, sources : Dict (List String) Source }


{-| Reads the catalog from files by their paths, which use `/`. The first problem is given in words: these files come
with the compiler, whose own tests check them one by one, with the hash of each source.
-}
read : Dict String String -> Result String Catalog
read files =
    let
        profileName =
            "library-signatures/profile.txt"

        isPackage ( path, _ ) =
            String.startsWith "library-signatures/" path && path /= profileName
    in
    files
        |> Dict.toList
        |> List.filter isPackage
        |> allOk (\( _, text ) -> draft files text)
        |> Result.andThen
            (\drafts ->
                files
                    |> Dict.get profileName
                    |> Result.fromMaybe profileName
                    |> Result.andThen (entries >> build drafts)
            )


allOk : (item -> Result problem found) -> List item -> Result problem (List found)
allOk step items =
    items |> List.foldr (\item rest -> Result.map2 (::) (step item) rest) (Ok [])


draft : Dict String String -> String -> Result String Draft
draft files text =
    case entries text of
        first :: rest ->
            case String.words first.text of
                [ "package", name, version, "in", folder ] ->
                    let
                        id =
                            name ++ "@" ++ version

                        source entry =
                            case String.words entry.text of
                                [ "module", module_, _ ] ->
                                    sourceIn files id folder (names module_) |> Result.map List.singleton

                                _ ->
                                    Ok []
                    in
                    Result.map2
                        (\manifest sources ->
                            { id = id
                            , name = name
                            , manifest = manifest
                            , entries = rest
                            , sources =
                                sources
                                    |> List.concat
                                    |> List.map (\item -> ( item.home.name, item ))
                                    |> Dict.fromList
                            }
                        )
                        (Dict.get (folder ++ "/elm.json") files
                            |> Maybe.andThen Json.read
                            |> Result.fromMaybe (folder ++ "/elm.json")
                        )
                        (rest |> allOk source)

                _ ->
                    Err first.text

        [] ->
            Err "a file without entries"


sourceIn : Dict String String -> String -> String -> List String -> Result String Source
sourceIn files package folder name =
    let
        path =
            folder ++ "/src/" ++ String.join "/" name ++ ".elm"

        source text =
            { home = { package = package, name = name }, path = path, tree = Parsing.parse text }
    in
    Dict.get path files |> Result.fromMaybe path |> Result.map source


build : List Draft -> List Entry -> Result String Catalog
build drafts profileEntries =
    let
        declared =
            drafts |> List.concatMap typesOf |> Dict.fromList

        ownerOf parts =
            drafts
                |> List.filterMap (\one -> Dict.get parts one.sources |> Maybe.map .home)
                |> List.head
                |> Result.fromMaybe (String.join "." parts)

        primitive entry =
            case String.words entry.text of
                "primitive" :: kind :: "=" :: name :: parameters ->
                    let
                        ( path, last ) =
                            divided (names name)
                    in
                    ownerOf path
                        |> Result.map
                            (\home ->
                                [ ( kind
                                  , { name = { home = home, name = last }
                                    , parameters = unknowns (List.length parameters)
                                    , shape = Intrinsic
                                    }
                                  )
                                ]
                            )

                _ ->
                    Ok []

        addPrimitive ( _, info ) known =
            Dict.insert (info.name.home.name ++ [ info.name.name ]) info known

        finish found =
            let
                primitives =
                    List.concat found

                known =
                    primitives |> List.foldl addPrimitive declared
            in
            Result.map2 (\made packages -> { packages = Dict.fromList packages, profile = made })
                (profile known primitives profileEntries)
                (drafts |> allOk (packageOf drafts known (slotsOf profileEntries)))
    in
    profileEntries |> allOk primitive |> Result.andThen finish


{-| A signature may mention a type that any package declares, even a private one.
-}
typesOf : Draft -> List ( List String, TypeInfo )
typesOf one =
    let
        info home name count =
            ( home.name ++ [ name ]
            , { name = { home = home, name = name }, parameters = unknowns count, shape = Opaque }
            )

        inSource source =
            source.tree.declarations
                |> List.filterMap
                    (\(At _ declaration) ->
                        case declaration of
                            CustomType (At _ name) parameters _ ->
                                Just (info source.home name (List.length parameters))

                            _ ->
                                Nothing
                    )

        inEntry entry =
            case String.words entry.text of
                "carrier" :: name :: parameters ->
                    let
                        ( path, last ) =
                            divided (names name)
                    in
                    Just (info { package = one.id, name = path } last (List.length parameters))

                _ ->
                    Nothing
    in
    (Dict.values one.sources |> List.concatMap inSource) ++ List.filterMap inEntry one.entries



-- THE PROFILE


profile : Known -> List ( String, TypeInfo ) -> List Entry -> Result String Profile
profile known primitives found =
    let
        byName =
            Dict.fromList primitives

        named kind =
            Dict.get kind byName |> Maybe.map .name |> Result.fromMaybe ("primitive " ++ kind)

        rules =
            found |> List.filter (.text >> String.startsWith "port ") |> allOk (.text >> portRule known)

        defaults =
            found |> List.map .text |> List.filter (String.startsWith "import ") |> String.join "\n" |> importsOf

        finish language payload portRules =
            { language = language
            , headers = primitives |> List.map (\( _, info ) -> ( typeName info.name, info )) |> Dict.fromList
            , defaults = defaults
            , portRules = portRules
            , portPayload = payload
            }
    in
    Result.map3 finish
        (Result.map3 (\make ( char, string ) list -> make char string list)
            (Result.map3 Language (named "Int") (named "Float") (named "Bool"))
            (Result.map2 Tuple.pair (named "Char") (named "String"))
            (named "List")
        )
        (payloads known found)
        rules


importsOf : String -> List Import
importsOf text =
    (Parsing.parse ("module Catalog exposing (..)\n" ++ text ++ "\nend = ()\n")).imports
        |> List.map (\(At _ item) -> item)


{-| The shape of a port's type, with a pair before it that says which variable is which.
-}
portRule : Known -> String -> Result String PortRule
portRule known entry =
    case signature known ("(payload, msg) -> (" ++ String.dropLeft 5 entry ++ ")") of
        Ok scheme ->
            case scheme.body of
                Function (Tuple [ Variable payload, Variable message ]) body ->
                    Ok { shape = { variables = unknowns 2, body = body }, payload = payload, message = message }

                _ ->
                    Err entry

        Err problem ->
            Err problem


payloads : Known -> List Entry -> Result String PayloadPolicy
payloads known found =
    let
        items kind =
            found
                |> List.concatMap
                    (\entry ->
                        case String.words entry.text of
                            "payload" :: other :: listed ->
                                if other == kind then
                                    listed

                                else
                                    []

                            _ ->
                                []
                    )

        globalNames kind =
            items kind
                |> allOk (\name -> Dict.get (names name) known |> Maybe.map .name |> Result.fromMaybe name)
                |> Result.map (List.sortBy typeName)

        shapes =
            items "shapes"
    in
    Result.map2
        (\atoms containers ->
            { atoms = atoms
            , containers = containers
            , unit = List.member "unit" shapes
            , tuples = List.member "tuples" shapes
            , records = List.member "records" shapes
            }
        )
        (globalNames "atoms")
        (globalNames "containers")


{-| What the header of an effect module adds for each of its entries, as text with `Local` for the type it names.
-}
slotsOf : List Entry -> Dict String String
slotsOf found =
    found
        |> List.filterMap
            (\entry ->
                case String.words entry.text of
                    "slot" :: name :: ":" :: _ ->
                        Just ( name, Tuple.second (parted entry.text) )

                    _ ->
                        Nothing
            )
        |> Dict.fromList



-- PACKAGES


packageOf : List Draft -> Known -> Dict String String -> Draft -> Result String ( String, Package )
packageOf drafts known slots one =
    let
        unavailable entry =
            case String.words entry.text of
                "unavailable" :: name :: "requires" :: missing ->
                    Just ( names name, missing )

                _ ->
                    Nothing

        exposed =
            Json.field "exposed-modules" one.manifest |> Maybe.map Json.texts |> Maybe.withDefault []

        dependencies =
            case Json.field "dependencies" one.manifest of
                Just (Json.Fields fields) ->
                    List.map Tuple.first fields

                _ ->
                    []

        needed =
            drafts |> List.filter (\other -> List.member other.name dependencies) |> List.map .id

        finish views added =
            ( one.id
            , { exposed = exposed |> List.map names |> List.sort
              , unavailable = one.entries |> List.filterMap unavailable |> Dict.fromList
              , needs = List.sort needed
              , sources = one.sources
              , views = views |> List.concat |> List.foldl addView Dict.empty
              , added = added |> List.concat |> Dict.fromList
              }
            )
    in
    Result.map2 finish
        (one.entries |> allOk (viewsIn known one))
        (one.entries |> allOk (addedIn known slots one))


type alias View =
    { home : List String, owner : String, spelling : List String, info : ValueInfo }


addView :
    View
    -> Dict (List String) (Dict String (Dict (List String) ValueInfo))
    -> Dict (List String) (Dict String (Dict (List String) ValueInfo))
addView view =
    change view.home (change view.owner (Dict.insert view.spelling view.info))


{-| Changes a dictionary inside another one, which need not be there yet.
-}
change :
    comparable
    -> (Dict key item -> Dict key item)
    -> Dict comparable (Dict key item)
    -> Dict comparable (Dict key item)
change key step =
    Dict.update key (Maybe.withDefault Dict.empty >> step >> Just)


viewsIn : Known -> Draft -> Entry -> Result String (List View)
viewsIn known one entry =
    if String.startsWith "Elm.Kernel." entry.text then
        let
            ( head, written ) =
                parted entry.text

            spelling =
                head |> String.split "#" |> List.head |> Maybe.withDefault head |> names

            ( path, last ) =
                divided spelling

            view scheme owner =
                let
                    ( home, name ) =
                        divided (names owner)
                in
                { home = home
                , owner = name
                , spelling = spelling
                , info =
                    { name = { home = { package = one.id, name = path }, name = last }
                    , scheme = scheme
                    , kind = External head
                    }
                }
        in
        signature known written |> Result.map (\scheme -> entry.owners |> List.map (view scheme))

    else
        Ok []


addedIn : Known -> Dict String String -> Draft -> Entry -> Result String (List ( List String, Dict String ValueInfo ))
addedIn known slots one entry =
    case String.words entry.text of
        [ "manager", name ] ->
            case Dict.get (names name) one.sources |> Maybe.andThen effectsOf of
                Just ( home, managed ) ->
                    managed
                        |> allOk (slotValue known slots home (List.map Tuple.first managed))
                        |> Result.map (\values -> [ ( home.name, Dict.fromList values ) ])

                Nothing ->
                    Err ("effect module " ++ name)

        _ ->
            Ok []


effectsOf : Source -> Maybe ( ModuleId, List ( String, String ) )
effectsOf source =
    case source.tree.header of
        Just (At _ (Header (Effect managed) _ _)) ->
            Just
                ( source.home
                , managed |> List.map (\(At _ (ManagerEntry (At _ slot) (At _ local))) -> ( slot, local ))
                )

        _ ->
            Nothing


slotValue :
    Known
    -> Dict String String
    -> ModuleId
    -> List String
    -> ( String, String )
    -> Result String ( String, ValueInfo )
slotValue known slots home together ( slot, local ) =
    case ( Dict.get slot slots, Dict.get (home.name ++ [ local ]) known ) of
        ( Just text, Just info ) ->
            signature (Dict.insert [ "Local" ] info known) text
                |> Result.map
                    (\scheme ->
                        ( slot
                        , { name = { home = home, name = slot }
                          , scheme = scheme
                          , kind = External ("manager:" ++ slot ++ " of " ++ String.join "+" (List.sort together))
                          }
                        )
                    )

        _ ->
            Err ("slot " ++ slot)
