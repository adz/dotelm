module Compiler exposing (Reply(..), compiled, talk)

{-| From the texts of a project to a program: in C, or as the text of a .NET assembly.
-}

import Border
import Catalog exposing (Catalog)
import Changes
import Checked exposing (GlobalName, Type(..), TypeName, typeName)
import Classes
import Commented
import Core exposing (Definition, Expr(..), Module)
import CoreTold
import Dict exposing (Dict)
import Editor
import Effects
import Evaluator
import Finishing
import Flattening
import Formatted
import InlineForeign
import Inlining
import Instructions
import Joining
import Missing
import Native
import NativeLibrary
import Offered
import Project exposing (Extent(..))
import Proof.Again as Again
import Proof.Answers as Answers
import Proof.Dafny as Dafny
import Proof.Narrowed as Narrowed
import Proof.Opened.Types exposing (boolType)
import Proof.Review as Review
import Provided exposing (Provided)
import Proving
import Set exposing (Set)
import Shortcuts
import Starting
import Suites
import Syntax exposing (Range)
import Told
import Types
import Uses
import Watched


{-| For a program in C, `wanted` has the full name of the function that the part written by hand calls as `MAIN`, and
after it those that work in memory of their own. For .NET it is `dotnet` with the name of the program's value, or
`dotnet` alone when other .NET code calls all that the modules expose. The libraries then have files
whose names start with `provided`.

For `tests` it is the .NET program that runs the project's tests, in which nothing is left out as unneeded.
With `--unless-rules`, a project that has something to prove gets no program.

For `core` it is every module that the project needs, as `CoreTold` writes them, or every error as `Told` does.

For `check` the answer is every error, as `Told` writes them, and no program. For `service`, with the paths of the
changed modules, it is all that the running compiler tells after an edit, as one JSON object.

With each can come `--last-import-counts`, by which a type can be named in two imports, `--library` for a project
that is one, and `--listed=` with the names of the only packages that the project may import from, with commas between.

A file has its path and its text. The answer says whether it is a program or what is wrong.

-}
compiled : String -> List ( String, String ) -> List ( String, String ) -> ( Bool, String )
compiled wanted libraries files =
    let
        ( options, words ) =
            String.words wanted |> List.partition (String.startsWith "--")
    in
    case Formatted.answer options words files of
        Just answer ->
            resultText answer

        Nothing ->
            case Catalog.read (Dict.fromList libraries) of
                Err fault ->
                    ( False, fault )

                Ok catalog ->
                    let
                        settings =
                            settingsOf options

                        read =
                            project settings catalog files

                        answer =
                            case words of
                                "editor" :: question ->
                                    let
                                        sources =
                                            List.map written files

                                        analysis =
                                            Project.editor Project.Everything settings catalog sources
                                    in
                                    Ok (Editor.answer settings catalog sources analysis question)

                                "service" :: changed ->
                                    Ok (forService options settings catalog files changed)

                                "docs" :: question ->
                                    Offered.answer catalog (List.map written files) options question

                                [ "changes" ] ->
                                    Ok (Changes.lines files)

                                [ "docpages" ] ->
                                    Ok (Formatted.docPages catalog (List.map written files))

                                [ "check" ] ->
                                    Ok (everyError settings catalog files)

                                [ "core" ] ->
                                    coreOrErrors settings catalog files

                                [ "inline-foreign" ] ->
                                    List.map written files
                                        |> Project.editor Project.Everything settings catalog
                                        |> InlineForeign.bindings
                                        |> Ok

                                [ "claims-by-hand" ] ->
                                    List.map written files |> InlineForeign.claimsByHand |> Ok

                                "dafny" :: partial ->
                                    forDafny settings catalog files partial

                                "derived" :: names ->
                                    derived settings catalog files names

                                [ "evaluated", name ] ->
                                    read (\_ _ -> Ok Nothing) |> Result.andThen (evaluated (named name))

                                "uses" :: names ->
                                    uses settings catalog libraries files names |> Result.mapError List.singleton

                                [ "tests" ] ->
                                    provided libraries
                                        |> Result.andThen (forTests (List.member "--unless-rules" options) read)

                                "effects" :: main ->
                                    let
                                        claims =
                                            InlineForeign.claims catalog settings.isLibrary (List.map written files)
                                    in
                                    provided libraries
                                        |> Result.andThen (effects read claims (List.map named main |> List.head))

                                "dotnet" :: main ->
                                    provided libraries
                                        |> Result.andThen
                                            (forDotNet
                                                (List.member "--watched" options)
                                                read
                                                (List.map named main |> List.head)
                                            )

                                [ "native", main ] ->
                                    read (\_ _ -> Ok Nothing)
                                        |> Result.andThen (commandInC (named main))

                                names ->
                                    read (\_ _ -> Ok Nothing)
                                        |> Result.andThen (inC (List.map named names))
                    in
                    resultText answer


resultText : Result (List String) String -> ( Bool, String )
resultText answer =
    case answer of
        Ok text ->
            ( True, text )

        Err faults ->
            ( False, String.join "\n" faults )


{-| What the program says: questions, with what to do with the answers, or its last word, and whether that is good.
-}
type Reply
    = Asks String (List String -> Reply)
    | Ends Bool String
      -- The answer to the first question, and what answers each of the others. The program stays.
    | Stays String (List String -> Reply)


{-| The same as `compiled`, and `prove`, which gives every rule of the project and whether it holds. For that it asks
what the solver says and what programs do. With `--review` it also says what changed in the rules since those of the
library file `earlier-rules`, which `review-title` names.
-}
talk : String -> List ( String, String ) -> List ( String, String ) -> Reply
talk wanted libraries files =
    let
        ( options, words ) =
            String.words wanted |> List.partition (String.startsWith "--")
    in
    case words of
        [ "prove" ] ->
            case Catalog.read (Dict.fromList libraries) of
                Ok catalog ->
                    proving options catalog libraries files

                Err fault ->
                    Ends False fault

        [ "stay" ] ->
            case Catalog.read (Dict.fromList libraries) of
                Ok catalog ->
                    if List.member "--rules" options then
                        stayingProver options catalog libraries files

                    else
                        staying options catalog files

                Err fault ->
                    Ends False fault

        [ "missing" ] ->
            case Catalog.read (Dict.fromList libraries) of
                Ok catalog ->
                    missing options catalog libraries files

                Err fault ->
                    Ends False fault

        _ ->
            compiled wanted libraries files |> (\( isGood, text ) -> Ends isGood text)


{-| Checks the project once, and then answers `service` and `editor` after any edits. The answers it waits for are
the words of the question, and after them the path and the text of every file that isn't as it was at the start.
`--without=` has the paths of those that are gone. The part in C asks each time in a copy of the program, so what
was checked at the start stays as it is.
-}
staying : List String -> Catalog -> List ( String, String ) -> Reply
staying options catalog files =
    let
        settings =
            settingsOf options

        start =
            Project.whole settings catalog (List.map written files)

        startNotices =
            files |> List.map (\file -> ( Tuple.first file, noticesIn file )) |> Dict.fromList

        noticesIn file =
            Commented.noticesUnder settings.lastCounts [ file ]

        answer given =
            let
                question =
                    questionOf files given

                now =
                    runAgain question start

                sources =
                    List.map written question.files

                notices _ =
                    question.gone
                        |> List.foldl Dict.remove startNotices
                        |> Dict.union
                            (question.rewritten
                                |> List.map (\file -> ( Tuple.first file, noticesIn file ))
                                |> Dict.fromList
                            )
                        |> Dict.values
                        |> List.concat
            in
            case question.words of
                "editor" :: about ->
                    Editor.answer settings catalog sources (Project.analysisOf now) about |> Ends True

                "service" :: paths ->
                    paths
                        |> List.map spaced
                        |> wantedPages question.options
                        |> Editor.service settings catalog sources now (notices ())
                        |> Ends True

                _ ->
                    Ends False "A running compiler can't answer this."
    in
    Stays "" answer


{-| What is asked of a compiler that stays, and the project as it is then.
-}
type alias Question =
    { options : List String
    , words : List String
    , gone : List String
    , rewritten : List ( String, String )
    , files : List ( String, String )
    }


questionOf : List ( String, String ) -> List String -> Question
questionOf files given =
    let
        ( options, words ) =
            List.head given
                |> Maybe.withDefault ""
                |> String.words
                |> List.partition (String.startsWith "--")

        gone =
            options
                |> List.filterMap (after "--without=")
                |> List.concatMap (String.split "," >> List.map spaced)

        rewritten =
            pairs (List.drop 1 given)
    in
    { options = options
    , words = words
    , gone = gone
    , rewritten = rewritten
    , files =
        gone
            |> List.foldl Dict.remove (Dict.fromList files)
            |> Dict.union (Dict.fromList rewritten)
            |> Dict.toList
    }


runAgain : Question -> Project.Run -> Project.Run
runAgain { gone, rewritten } =
    Project.runAgain (gone |> List.map (\path -> written ( path, "" ) |> .name)) (List.map written rewritten)


{-| Proves the rules of the project, as `prove` does, and then after any edits those that the edits can matter to. For
`prove tests` it gives the tests that they can matter to before that, so that those run while it goes on.
-}
stayingProver : List String -> Catalog -> List ( String, String ) -> List ( String, String ) -> Reply
stayingProver options catalog libraries files =
    case provided libraries of
        Err faults ->
            Ends False (String.join "\n" faults)

        Ok given ->
            let
                start =
                    Project.withCore [ [ "Test", "DotElm" ] ] (settingsOf options) catalog (List.map written files)

                proved ends now prover run =
                    case Project.coresIn run of
                        Err ( errors, [] ) ->
                            ends Nothing (Told.lines errors)

                        Err ( _, faults ) ->
                            Ends False (String.join "\n" faults)

                        Ok modules ->
                            let
                                request =
                                    requestOf catalog given (List.map written now)

                                world =
                                    Proving.worldOf request given

                                program =
                                    byHome modules
                            in
                            prover world program
                                |> Proving.converse Asks
                                    (\answers ->
                                        Proving.linesOf request.paths answers |> ends (Just ( world, program, answers ))
                                    )

                earlier ( world, modules, answers ) =
                    Again.earlier world
                        (Dict.keys modules |> List.filter (Tuple.first >> (==) "app") |> Set.fromList)
                        modules
                        answers

                next before prover asked =
                    let
                        question =
                            questionOf files asked
                    in
                    case question.words of
                        "prove" :: rest ->
                            let
                                now =
                                    runAgain question start

                                rules _ =
                                    proved (\_ text -> Ends True text) question.files prover now
                            in
                            case ( before, rest ) of
                                ( Just known, "tests" :: also ) ->
                                    case testsAgain given also question catalog known now of
                                        Just text ->
                                            Asks ("tests-again " ++ Told.escaped text ++ "\n") rules

                                        Nothing ->
                                            rules []

                                _ ->
                                    rules []

                        _ ->
                            Ends False "This compiler only answers `prove`."

                stays found text =
                    let
                        before =
                            Maybe.map earlier found

                        prover =
                            case before of
                                Just known ->
                                    \world -> Again.prove world known

                                Nothing ->
                                    Answers.prove
                    in
                    Stays text (next before prover)
            in
            proved stays files Answers.prove start


after : String -> String -> Maybe String
after start text =
    if String.startsWith start text then
        Just (String.dropLeft (String.length start) text)

    else
        Nothing


{-| A path in a list of words has no spaces.
-}
spaced : String -> String
spaced =
    String.replace "%20" " "


pairs : List value -> List ( value, value )
pairs values =
    case values of
        first :: second :: others ->
            ( first, second ) :: pairs others

        _ ->
            []


wantedPages : List String -> List String -> Maybe (List String)
wantedPages options paths =
    if List.member "--all-types" options then
        Nothing

    else
        Just paths


missing : List String -> Catalog -> List ( String, String ) -> List ( String, String ) -> Reply
missing options catalog libraries files =
    case ( optionInt "--count=" 50 options, optionInt "--seed=" 217 options ) of
        ( Just count, Just seed ) ->
            if count < 1 || count > 2000 then
                Ends False "Mutation count must be between 1 and 2000; reduce --count."

            else
                case provided libraries of
                    Err faults ->
                        Ends False (String.join "\n" faults)

                    Ok given ->
                        let
                            sources =
                                List.map written files

                            generated =
                                List.map (\path -> written ( path, "" )) [ Starting.path, Suites.path ]

                            paths =
                                pathsOf catalog (generated ++ sources)

                            -- A file, because it can be more than one argument of a program can hold.
                            searched =
                                libraries
                                    |> List.filter (Tuple.first >> (==) "searched")
                                    |> List.concatMap (Tuple.second >> String.words)
                                    |> Set.fromList

                            withOwn { home } found =
                                Dict.insert ( home.package, home.name )
                                    ("Generated/" ++ String.join "/" home.name ++ ".elm")
                                    found

                            pathsFor parts =
                                parts
                                    |> List.foldl
                                        (\owner found ->
                                            let
                                                home =
                                                    owner.home

                                                key =
                                                    ( home.package, home.name )

                                                originalKey =
                                                    case home.name of
                                                        "$MutationOriginal" :: rest ->
                                                            ( home.package, rest )

                                                        _ ->
                                                            key
                                            in
                                            if Dict.member key found then
                                                found

                                            else
                                                case Dict.get originalKey found of
                                                    Just path ->
                                                        Dict.insert key path found

                                                    Nothing ->
                                                        Dict.insert key
                                                            ("Generated/" ++ String.join "/" home.name ++ ".elm")
                                                            found
                                        )
                                        paths

                            make parts roots =
                                { catalog = catalog
                                , paths = roots |> List.foldl withOwn (pathsFor parts)
                                , modules = parts
                                }
                                    |> inDotNet False roots Nothing given
                                    |> Result.withDefault ""

                            makeTests parts =
                                let
                                    programName =
                                        named "Generated.Tests.program"
                                in
                                case exposed parts |> List.filter (\{ name } -> name == programName) of
                                    [ program ] ->
                                        { catalog = catalog, paths = paths, modules = parts }
                                            |> inDotNet False [] (Just program) given
                                            |> Result.withDefault ""

                                    _ ->
                                        ""
                        in
                        Missing.asking
                            { catalog = catalog
                            , settings = settingsOf options
                            , sources = sources
                            , given = given
                            , paths = paths
                            , make = make
                            , makeTests = makeTests
                            , count = count
                            , seed = seed
                            , searched = searched
                            }
                            |> Proving.conversation identity
                            |> spoken

        _ ->
            Ends False "--count and --seed take whole numbers."


optionInt : String -> Int -> List String -> Maybe Int
optionInt prefix fallback options =
    case options |> List.filter (String.startsWith prefix) |> List.head of
        Nothing ->
            Just fallback

        Just option ->
            String.dropLeft (String.length prefix) option |> String.toInt


proving : List String -> Catalog -> List ( String, String ) -> List ( String, String ) -> Reply
proving options catalog libraries files =
    let
        sources =
            List.map written files

        review =
            if List.member "--review" options then
                Just (reviewed libraries sources)

            else
                Nothing
    in
    case ( Project.cores Reached (settingsOf options) catalog sources (\_ -> Ok Nothing), provided libraries ) of
        ( Err ( errors, [] ), _ ) ->
            Ends True (Told.lines errors)

        ( Err ( _, faults ), _ ) ->
            Ends False (String.join "\n" faults)

        ( _, Err faults ) ->
            Ends False (String.join "\n" faults)

        ( Ok modules, Ok given ) ->
            let
                { contents, paths, make } =
                    requestOf catalog given sources
            in
            modules
                |> Proving.asking
                    { contents = contents
                    , paths = paths
                    , make = make
                    , review = review
                    , why = options |> List.filterMap (after "--why=") |> List.head |> Maybe.map spaced
                    }
                    given
                |> spoken


{-| What the prover needs to know of the project, and how it makes programs of parts of it.
-}
requestOf :
    Catalog
    -> Provided
    -> List Project.Written
    ->
        { contents : Dict TypeName GlobalName
        , paths : Dict ( String, List String ) String
        , make : List Module -> List GlobalName -> String
        }
requestOf catalog given sources =
    let
        paths =
            pathsOf catalog sources

        -- The module of the rules has no file. What starts with `Generated` needs none.
        withOwn { home } found =
            Dict.insert ( home.package, home.name ) ("Generated/" ++ String.join "/" home.name ++ ".elm") found
    in
    { contents = catalog.contents
    , paths = paths
    , make =
        \parts roots ->
            { catalog = catalog, paths = roots |> List.foldl withOwn paths, modules = parts }
                |> inDotNet False roots Nothing given
                |> Result.withDefault ""
    }


reviewed : List ( String, String ) -> List Project.Written -> Proving.Earlier
reviewed libraries sources =
    let
        file name =
            libraries |> List.filter (Tuple.first >> (==) name) |> List.map Tuple.second |> List.head
    in
    { title = file "review-title" |> Maybe.withDefault ""
    , before =
        file "earlier-rules"
            |> Maybe.map Review.parseSnapshot
            |> Maybe.andThen Result.toMaybe
            |> Maybe.withDefault []
    , texts = sources |> List.map (\{ name, text } -> ( ( "app", name ), text )) |> Dict.fromList
    }


spoken : Proving.Said -> Reply
spoken said =
    case said of
        Proving.Asks questions go ->
            Asks questions (go >> spoken)

        Proving.Says answers ->
            Ends True answers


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
    , asksLines = List.member "--ask-lines" options
    , listed = List.filterMap listed options |> List.head
    }


uses :
    Project.Settings
    -> Catalog
    -> List ( String, String )
    -> List ( String, String )
    -> List String
    -> Result String String
uses settings catalog libraries files names =
    let
        sources =
            List.map written files

        paths =
            pathsOf catalog sources

        modules =
            Project.cores Everything settings catalog sources (\_ -> Ok Nothing)
                |> Result.mapError
                    (\( errors, faults ) ->
                        if List.isEmpty errors then
                            "Who uses what is not known while the code has errors:\n"
                                ++ String.join "\n" faults

                        else
                            "Who uses what is not known while the code has errors:\n" ++ Told.lines errors
                    )
    in
    provided libraries
        |> Result.mapError (String.join "\n")
        |> Result.andThen (\given -> Uses.answer given paths modules names)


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


{-| The rules of the project for Dafny. `partial` names the functions that Dafny said may fault, as `Sums_add`, the
promises that it doesn't prove, as `Sums_total/1`, and with `/0` the functions that it can't read.
-}
forDafny : Project.Settings -> Catalog -> List ( String, String ) -> List String -> Result (List String) String
forDafny settings catalog files partial =
    let
        ( numbered, mayFault ) =
            List.partition (String.contains "/") partial

        ( unread, without ) =
            List.partition (String.endsWith "/0") numbered

        sources =
            List.map written files

        givesTruth (Expr kind _ _) =
            Tuple.second (Types.split kind) == boolType

        rulesOf { home, exports, definitions } =
            if Proving.isCheck (pathsOf catalog sources) home then
                definitions
                    |> List.concatMap Tuple.second
                    |> List.filter (\{ name, body } -> Set.member name.name exports && givesTruth body)
                    |> List.map (.name >> typeName)

            else
                []

        asked =
            { partial = Set.fromList mayFault
            , without = Set.fromList without
            , unread = unread |> List.map (String.dropRight 2) |> Set.fromList
            }
    in
    case Project.cores Reached settings catalog sources (\_ -> Ok Nothing) of
        Ok modules ->
            Ok (Dafny.written (List.concatMap rulesOf modules |> Set.fromList) asked modules)

        Err ( errors, [] ) ->
            Err [ Told.lines errors ]

        Err ( _, faults ) ->
            Err faults


everyError : Project.Settings -> Catalog -> List ( String, String ) -> String
everyError settings catalog files =
    files
        |> List.map written
        |> Project.mistakes settings catalog
        |> Told.lines


{-| `changed` has the paths of the modules whose types are wanted. With `--all-types` it is those of all.
-}
forService : List String -> Project.Settings -> Catalog -> List ( String, String ) -> List String -> String
forService options settings catalog files changed =
    let
        notices =
            Commented.noticesUnder settings.lastCounts files

        sources =
            List.map written files
    in
    Editor.service settings
        catalog
        sources
        (Project.reached settings catalog sources)
        notices
        (changed |> List.map spaced |> wantedPages options)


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


type alias ReadProject =
    More -> Result (List String) Project


project : Project.Settings -> Catalog -> List ( String, String ) -> ReadProject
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
        |> Result.mapError
            (\( errors, faults ) ->
                if List.isEmpty errors then
                    faults

                else
                    [ Told.lines errors ]
            )


{-| A `main` that takes settings is started by a module that is written here. `read` makes a project of the files and of
what is written then.
-}
forDotNet :
    Bool
    -> (More -> Result (List String) Project)
    -> Maybe GlobalName
    -> Provided
    -> Result (List String) String
forDotNet watched read main given =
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
        |> Result.andThen
            (\found ->
                let
                    changed =
                        if watched then
                            { found | modules = Watched.run found.paths found.modules }

                        else if main == Nothing then
                            { found
                                | modules =
                                    Border.guarded found.paths (exposed found.modules |> List.map .name) found.modules
                            }

                        else
                            found
                in
                assembly (mainIn changed) given changed
            )


{-| Without a main, all that the modules expose counts.
-}
effects : ReadProject -> List String -> Maybe GlobalName -> Provided -> Result (List String) String
effects read claims main given =
    read (\_ _ -> Ok Nothing)
        |> Result.andThen
            (\{ modules, paths } ->
                let
                    all =
                        exposed modules |> List.map .name
                in
                case main of
                    Nothing ->
                        Ok (Effects.json given paths modules all claims)

                    Just name ->
                        if List.member name all then
                            Ok (Effects.json given paths modules [ name ] claims)

                        else
                            Err
                                (Told.mistakes
                                    [ "There is no exposed value "
                                        ++ String.join "." (name.home.name ++ [ name.name ])
                                        ++ "."
                                    ]
                                )
            )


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
                Ok (Just ( Suites.path, Suites.source (always True) (pathIn paths) modules ))

        withList { paths, modules } program =
            Suites.told (always True) (pathIn paths) modules ++ [ program ] |> String.join "\n"
    in
    read withTests |> Result.andThen (\found -> testProgram given found |> Result.map (withList found))


testProgram : Provided -> Project -> Result (List String) String
testProgram given found =
    case exposed found.modules |> List.filter (.name >> (==) (named "Generated.Tests.program")) of
        [ program ] ->
            inDotNet False [] (Just program) given found |> Result.mapError Told.mistakes

        _ ->
            Err [ "The module that runs the tests is not there." ]


{-| What `tests` gives after an edit, with a program of only the tests that the edit can matter to and of `also`, which
has names such as `Suite.all`. The others are listed as `same`. No answer when the edit could matter to everything, or
when there are errors: then whoever asks needs all that a new compiler gives.
-}
testsAgain : Provided -> List String -> Question -> Catalog -> Again.Earlier -> Project.Run -> Maybe String
testsAgain given also question catalog before now =
    let
        paths =
            pathsOf catalog (List.map written (( Suites.path, "" ) :: question.files))

        pathIn { package, name } =
            Dict.get ( package, name ) paths |> Maybe.withDefault ""

        earlierRoots =
            Dict.values before.modules |> Suites.roots pathIn |> List.map typeName |> Set.fromList

        isWanted difference name =
            Set.member (typeName name) difference.affected
                || not (Set.member (typeName name) earlierRoots)
                || List.member (String.join "." (name.home.name ++ [ name.name ])) also

        answerFor modules difference =
            let
                wanted =
                    Suites.roots pathIn modules |> List.filter (isWanted difference)

                runner =
                    Suites.source (isWanted difference) pathIn modules

                partOf all =
                    Narrowed.partOf before.known difference (byHome all) (List.map typeName wanted |> Set.fromList)

                program =
                    if List.isEmpty wanted then
                        Just ""

                    else
                        Project.withOne (written ( Suites.path, runner )) now
                            |> Project.coresOf
                            |> Result.toMaybe
                            |> Maybe.map (\all -> Project catalog paths (Dict.values (partOf all)))
                            |> Maybe.andThen (testProgram given >> Result.toMaybe)
            in
            program
                |> Maybe.map
                    (\text -> Suites.told (isWanted difference) pathIn modules ++ [ text ] |> String.join "\n")
    in
    case Project.coresIn now of
        Ok modules ->
            Again.differenceTo (byHome modules) before |> Maybe.andThen (answerFor modules)

        Err _ ->
            Nothing


byHome : List Module -> Dict ( String, List String ) Module
byHome modules =
    modules |> List.map (\({ home } as owner) -> ( ( home.package, home.name ), owner )) |> Dict.fromList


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
    modules |> List.filter isOwn |> List.concatMap published


isOwn : Module -> Bool
isOwn { home } =
    home.package == "app"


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
            inDotNet True (List.map .name offered) Nothing given found |> Result.mapError Told.mistakes

        ( _, Just ( definition, True ) ) ->
            inDotNet True [] (Just definition) given found |> Result.mapError Told.mistakes

        ( Just name, _ ) ->
            Err (Told.mistakes [ Starting.refusal given.runs name (Maybe.map typeOf started) ])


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

        finish program =
            if isFinished then
                Finishing.finish (Dict.keys outside.classes |> Set.fromList) wanted program

            else
                { program | values = [], methods = program.methods |> List.map (\item -> { item | delayed = True }) }
    in
    Flattening.flatten short catalog.contents (Dict.map arity externals) wanted
        |> finish
        |> Classes.write
            { roots = roots
            , aliases =
                if List.isEmpty roots then
                    []

                else
                    modules |> List.filter isOwn |> List.concatMap .aliases
            , hidden =
                if List.isEmpty roots then
                    Set.empty

                else
                    modules |> List.concatMap hiddenIn |> Set.fromList
            , main = main |> Maybe.map (\{ name, quantified } -> ( name, quantified ))
            }
            outside
            externals
            (sourcesOf paths short)


{-| The code that libraries write for a type, or for all of them. A type can be given with its module.
-}
derived : Project.Settings -> Catalog -> List ( String, String ) -> List String -> Result (List String) String
derived settings catalog files names =
    let
        isWanted ( home, { typeName } ) =
            List.isEmpty names
                || List.member typeName names
                || List.member (String.join "." (home ++ [ typeName ])) names

        shown ( home, { typeName, library, code } ) =
            $"-- {String.join "." home}.{typeName}, written by {library}\n\n\n{Formatted.withoutImports code}\n"

        errors =
            everyError settings catalog files
    in
    case Project.derived settings catalog (List.map written files) |> List.filter isWanted of
        [] ->
            Err
                [ if errors == "" then
                    "No such type has a line with deriving."

                  else
                    errors
                ]

        found ->
            Ok (found |> List.map shown |> String.join "\n\n")


{-| What a value of the project is, which has to be a text, without a program: as a library's function is run for
`deriving`. The tests compare it with what the program gives.
-}
evaluated : GlobalName -> Project -> Result (List String) String
evaluated name found =
    case Evaluator.call (Evaluator.program found.modules) name [] of
        Ok (Evaluator.Words text) ->
            Ok text

        Ok _ ->
            Err [ "It is no text." ]

        Err reason ->
            Err [ reason ]


hiddenIn : Module -> List TypeName
hiddenIn { home, hidden } =
    hidden |> List.map (\name -> typeName { home = home, name = name })


canRun : Set TypeName -> Definition -> Bool
canRun runs definition =
    case typeOf definition of
        Checked.Named name _ ->
            Set.member (typeName name) runs

        _ ->
            False


typeOf : Definition -> Type
typeOf { body } =
    case body of
        Expr kind _ _ ->
            kind


{-| The C of a program that starts with this value, which has to be a `Terminal.Command`.
-}
commandInC : GlobalName -> Project -> Result (List String) String
commandInC main found =
    let
        shown =
            String.join "." (main.home.name ++ [ main.name ])
    in
    case exposed found.modules |> List.filter (.name >> (==) main) |> List.head |> Maybe.map typeOf of
        Nothing ->
            Err (Told.mistakes [ "There is no exposed value " ++ shown ++ "." ])

        Just (Checked.Named { home, name } []) ->
            if home.name == [ "Terminal" ] && name == "Command" then
                inC [ main ] found

            else
                Err (notCommand shown)

        Just _ ->
            Err (notCommand shown)


notCommand : String -> List String
notCommand shown =
    Told.mistakes [ "A native program starts with a Terminal.Command, and " ++ shown ++ " is something else." ]


inC : List GlobalName -> Project -> Result (List String) String
inC wanted { catalog, paths, modules } =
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
            , sources = sourcesOf paths short
            }
    in
    wanted
        ++ Dict.values library
        |> Flattening.flatten short catalog.contents (arities short)
        |> Native.write request


{-| Where the code of each module is, for what a fault says.
-}
sourcesOf :
    Dict ( String, List String ) String
    -> List Module
    -> Dict ( String, List String ) { path : String, sites : List Range }
sourcesOf paths modules =
    modules
        |> List.map (\{ home, sites } -> ( ( home.package, home.name ), sites ))
        |> Dict.fromList
        |> Dict.map (\home sites -> { path = Dict.get home paths |> Maybe.withDefault "", sites = sites })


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
