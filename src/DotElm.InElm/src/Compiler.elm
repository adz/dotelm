module Compiler exposing (compiled)

{-| From the texts of a project to a program: in C, or as the text of a .NET assembly.
-}

import Catalog exposing (Catalog)
import Checked exposing (GlobalName, Type(..), TypeName, typeName)
import Classes
import Core exposing (Definition, Expr(..), Module)
import CoreTold
import Dict exposing (Dict)
import Finishing
import Flattening
import Inlining
import Instructions
import Joining
import Native
import NativeLibrary
import Project exposing (Extent(..))
import Provided exposing (Provided)
import Reports exposing (Diagnostic)
import Set exposing (Set)
import Shortcuts
import Starting
import Suites
import Told


{-| For a program in C, `wanted` has the full name of the function that the part written by hand calls as `MAIN`, and
after it those that work in memory of their own. For .NET it is `dotnet` with the name of the program's value, or
`dotnet` alone when other .NET code calls all that the modules expose. The libraries then have files
whose names start with `provided`.

For `tests` it is the .NET program that runs the project's tests, in which nothing is left out as unneeded.
With `--unless-rules`, a project that has something to prove gets no program.

For `core` it is every module that the project needs, as `CoreTold` writes them, or every error as `Told` does.

For `check` the answer is every error, as `Told` writes them, and no program.

With each can come `--last-import-counts`, by which a type can be named in two imports, `--library` for a project
that is one, and `--listed=` with the names of the only packages that the project may import from, with commas between.

A file has its path and its text. The answer says whether it is a program or what is wrong.

-}
compiled : String -> List ( String, String ) -> List ( String, String ) -> ( Bool, String )
compiled wanted libraries files =
    case Catalog.read (Dict.fromList libraries) of
        Err fault ->
            ( False, fault )

        Ok catalog ->
            let
                ( options, words ) =
                    String.words wanted |> List.partition (String.startsWith "--")

                settings =
                    settingsOf options

                read =
                    project settings catalog files

                answer =
                    case words of
                        [ "check" ] ->
                            Ok (everyError settings catalog files)

                        [ "core" ] ->
                            coreOrErrors settings catalog files

                        [ "tests" ] ->
                            provided libraries
                                |> Result.andThen (forTests (List.member "--unless-rules" options) read)

                        "dotnet" :: main ->
                            provided libraries
                                |> Result.andThen (forDotNet read (List.map named main |> List.head))

                        names ->
                            read (\_ _ -> Ok Nothing)
                                |> Result.andThen (inC (List.map named names))
            in
            case answer of
                Ok text ->
                    ( True, text )

                Err faults ->
                    ( False, String.join "\n" faults )


settingsOf : List String -> Project.Settings
settingsOf options =
    let
        listed option =
            if String.startsWith "--listed=" option then
                Just (option |> String.dropLeft 9 |> String.split "," |> List.filter ((/=) ""))

            else
                Nothing
    in
    { isLibrary = List.member "--library" options
    , lastCounts = List.member "--last-import-counts" options
    , listed = List.filterMap listed options |> List.head
    }


coreOrErrors : Project.Settings -> Catalog -> List ( String, String ) -> Result (List String) String
coreOrErrors settings catalog files =
    let
        sources =
            List.map written files
    in
    case Project.cores Reached settings catalog sources (\_ -> Ok Nothing) of
        Ok modules ->
            Ok (CoreTold.lines catalog.contents (pathsOf catalog sources) modules)

        Err ( errors, [] ) ->
            Ok (Told.lines errors)

        Err ( _, faults ) ->
            Err faults


everyError : Project.Settings -> Catalog -> List ( String, String ) -> String
everyError settings catalog files =
    files
        |> List.map written
        |> Project.mistakes settings catalog
        |> Told.lines


provided : List ( String, String ) -> Result (List String) Provided
provided libraries =
    libraries
        |> List.filter (Tuple.first >> String.startsWith "provided")
        |> List.map Tuple.second
        |> String.join "\n"
        |> Provided.read
        |> Result.mapError List.singleton


{-| A project without errors. `paths` says where the source of each module is.
-}
type alias Project =
    { catalog : Catalog, paths : Dict ( String, List String ) String, modules : List Module }


pathsOf : Catalog -> List Project.Written -> Dict ( String, List String ) String
pathsOf catalog sources =
    let
        ofLibraries =
            Dict.values catalog.packages
                |> List.concatMap (.sources >> Dict.values)
                |> List.map (\{ home, path } -> ( ( home.package, home.name ), path ))
    in
    ofLibraries ++ List.map (\{ name, path } -> ( ( "app", name ), path )) sources |> Dict.fromList


{-| Writes one more file, if one is needed, when the paths and the modules of the others are known.
-}
type alias More =
    Dict ( String, List String ) String -> List Module -> Result String (Maybe ( String, String ))


project : Project.Settings -> Catalog -> List ( String, String ) -> More -> Result (List String) Project
project settings catalog files more =
    let
        sources =
            List.map written files

        generated =
            List.map (\path -> written ( path, "" )) [ Starting.path, Suites.path ]

        paths =
            pathsOf catalog (generated ++ sources)
    in
    Project.cores Everything
        settings
        catalog
        sources
        (more paths >> Result.map (Maybe.map written))
        |> Result.map (\modules -> { catalog = catalog, paths = paths, modules = modules })
        |> Result.mapError (\( errors, faults ) -> List.map shown errors ++ faults)


{-| A `main` that takes settings is started by a module that is written here. `read` makes a project of the files and of
what is written then.
-}
forDotNet : (More -> Result (List String) Project) -> Maybe GlobalName -> Provided -> Result (List String) String
forDotNet read main given =
    let
        startIn modules =
            main |> Maybe.andThen (\name -> startOf given name modules) |> Maybe.map (Tuple.pair Starting.path)

        started =
            named "Generated.Start.main"

        mainIn { modules } =
            if exposed modules |> List.any (.name >> (==) started) then
                Just started

            else
                main
    in
    read (\_ modules -> Ok (startIn modules))
        |> Result.andThen (\found -> assembly (mainIn found) given found)


{-| The tests are only known once the types are, so the module that runs them is added after that.
-}
forTests : Bool -> (More -> Result (List String) Project) -> Provided -> Result (List String) String
forTests unlessRules read given =
    let
        pathIn paths { package, name } =
            Dict.get ( package, name ) paths |> Maybe.withDefault ""

        withTests paths modules =
            if unlessRules && Suites.hasRules (pathIn paths) modules then
                Err "The project has rules."

            else
                Ok (Just ( Suites.path, Suites.source (pathIn paths) modules ))

        withList { paths, modules } program =
            Suites.told (pathIn paths) modules ++ [ program ] |> String.join "\n"
    in
    read withTests
        |> Result.andThen
            (\found ->
                case exposed found.modules |> List.filter (.name >> (==) (named "Generated.Tests.program")) of
                    [ program ] ->
                        inDotNet False [] (Just program) given found |> Result.map (withList found)

                    _ ->
                        Err [ "The module that runs the tests is not there." ]
            )


startOf : Provided -> GlobalName -> List Module -> Maybe String
startOf { runs } name modules =
    exposed modules
        |> List.filter (.name >> (==) name)
        |> List.head
        |> Maybe.andThen (\definition -> Starting.source runs name (typeOf definition))


{-| What the modules of the project offer to others.
-}
exposed : List Module -> List Definition
exposed modules =
    let
        published { definitions, exports } =
            let
                own =
                    List.concatMap Tuple.second definitions
                        |> List.map (\definition -> ( definition.name.name, definition ))
                        |> Dict.fromList
            in
            Set.toList exports |> List.filterMap (\name -> Dict.get name own)
    in
    modules |> List.filter (\{ home } -> home.package == "app") |> List.concatMap published


shorter : Set String -> List Module -> List Module
shorter implemented modules =
    modules |> Joining.join implemented |> Shortcuts.shorten implemented |> Inlining.inline


{-| A finished program, which has the program's value or else all that the project offers.
-}
assembly : Maybe GlobalName -> Provided -> Project -> Result (List String) String
assembly main given found =
    let
        offered =
            exposed found.modules

        started =
            offered |> List.filter (\{ name } -> Just name == main) |> List.head
    in
    case ( main, started |> Maybe.map (\definition -> ( definition, canRun given.runs definition )) ) of
        ( Nothing, _ ) ->
            inDotNet True (List.map .name offered) Nothing given found

        ( _, Just ( definition, True ) ) ->
            inDotNet True [] (Just definition) given found

        _ ->
            Err [ "The program has no such value that runs." ]


{-| The text of a .NET program. Without `isFinished` all work is done, also when nobody needs its result, and a value is
only made when something asks for it. So a test that stops the program does not stop the others.
-}
inDotNet : Bool -> List GlobalName -> Maybe Definition -> Provided -> Project -> Result (List String) String
inDotNet isFinished roots main { outside } { catalog, paths, modules } =
    let
        short =
            shorter (Dict.keys outside.functions |> Set.fromList) modules

        wanted =
            roots ++ (main |> Maybe.map (.name >> List.singleton) |> Maybe.withDefault [])

        externals =
            short |> List.foldl (\item found -> Dict.union item.externals found) Dict.empty

        arity view { body } =
            Dict.get view outside.functions
                |> Maybe.map (\binding -> Instructions.arity binding body)
                |> Maybe.withDefault (arrows body)

        homes =
            short
                |> List.map (\{ home, sites } -> ( ( home.package, home.name ), sites ))
                |> Dict.fromList
                |> Dict.map (\home sites -> { path = Dict.get home paths |> Maybe.withDefault "", sites = sites })

        finish program =
            if isFinished then
                Finishing.finish (Dict.keys outside.classes |> Set.fromList) wanted program

            else
                { program | values = [], methods = program.methods |> List.map (\item -> { item | delayed = True }) }
    in
    Flattening.flatten short catalog.contents (Dict.map arity externals) wanted
        |> finish
        |> Classes.write
            { roots = roots, main = main |> Maybe.map (\{ name, quantified } -> ( name, quantified )) }
            outside
            externals
            homes


canRun : Set TypeName -> Definition -> Bool
canRun runs definition =
    case typeOf definition of
        Named name _ ->
            Set.member (typeName name) runs

        _ ->
            False


typeOf : Definition -> Type
typeOf { body } =
    case body of
        Expr kind _ _ ->
            kind


inC : List GlobalName -> Project -> Result (List String) String
inC wanted { catalog, modules } =
    let
        library =
            NativeLibrary.inElm
                |> List.map (Tuple.mapSecond named)
                |> Dict.fromList

        short =
            shorter NativeLibrary.forShorter modules

        request =
            { roots = wanted |> List.take 1 |> List.map (\name -> ( name, "MAIN" ))
            , library = library
            , areas = List.drop 1 wanted
            }
    in
    wanted
        ++ Dict.values library
        |> Flattening.flatten short catalog.contents (arities short)
        |> Native.write request


{-| How many arguments each function from outside Elm takes, by its type.
-}
arities : List Module -> Dict String Int
arities modules =
    modules
        |> List.concatMap (.externals >> Dict.toList)
        |> List.map (Tuple.mapSecond (.body >> arrows))
        |> Dict.fromList


arrows : Type -> Int
arrows kind =
    case kind of
        Function _ result ->
            1 + arrows result

        _ ->
            0


{-| A module has the name that its path says, after the last folder called `src`, or after the one with checks or tests.
-}
written : ( String, String ) -> Project.Written
written ( path, text ) =
    let
        folders =
            String.dropRight 4 path |> String.split "/"

        name =
            folders
                |> List.foldl
                    (\folder found ->
                        if folder == "src" then
                            []

                        else
                            folder :: found
                    )
                    []
                |> List.reverse
    in
    { name = withoutFolder folders name, path = path, text = text }


withoutFolder : List String -> List String -> List String
withoutFolder folders name =
    case ( folders, name ) of
        ( "checks" :: _, "checks" :: rest ) ->
            rest

        ( "tests" :: _, "tests" :: rest ) ->
            rest

        _ ->
            name


named : String -> GlobalName
named text =
    case String.split "." text |> List.reverse of
        name :: home ->
            { home = { package = "app", name = List.reverse home }, name = name }

        [] ->
            { home = { package = "app", name = [] }, name = text }


shown : Diagnostic -> String
shown error =
    error.id ++ ": " ++ error.code ++ ": expected " ++ error.expected ++ "; found " ++ error.found ++ ". " ++ error.hint
