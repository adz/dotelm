module Missing exposing (Request, asking, partsOfSource, randomValues)

{-| Looks for rules that are missing: changes the program in small ways and sees whether a rule or a test notices.
-}

import Array exposing (Array)
import Catalog exposing (Catalog)
import Changes exposing (Change, Edit)
import Checked
    exposing
        ( Dependency(..)
        , GlobalName
        , Interface
        , ModuleId
        , OriginKey(..)
        , Type(..)
        , TypeName
        , typeName
        )
import Checking
import Context exposing (Context)
import Core exposing (Definition, Module)
import Dict exposing (Dict)
import Fingerprint exposing (fingerprint)
import Lower
import Parsing
import Project exposing (Page, Settings, Written)
import Proof.Answers as Answers
import Proof.Asking as Asking exposing (Asking, Question(..))
import Proof.Differing as Differing exposing (Difference)
import Proof.Model exposing (Answer, Verdict(..))
import Proof.Narrowed as Narrowed
import Proof.Reaching as Reaching exposing (World)
import Provided exposing (Provided)
import Proving
import Reports exposing (Diagnostic, Related)
import Resolve
import Set exposing (Set)
import Suites
import Syntax exposing (Import(..), Located(..), Range(..))
import Told


type alias Key =
    ( String, List String )


type alias Request =
    { catalog : Catalog
    , settings : Settings
    , sources : List Written
    , given : Provided
    , paths : Dict ( String, List String ) String
    , make : List Module -> List GlobalName -> String
    , makeTests : List Module -> String
    , count : Int
    , seed : Int
    , searched : Set String
    }


type alias Baseline =
    { catalog : Catalog
    , settings : Settings
    , pages : Dict Key Page
    , interfaces : Dict Key Interface
    , origins : Dict Key (Dict String Related)
    , modules : Dict Key Module
    , own : Set Key
    , known : Narrowed.Known
    , world : World
    , hasTests : Bool
    , paths : Dict ( String, List String ) String
    }


{-| `part` is what the change can matter to, before and after it. `modules` is the whole changed program.
-}
type alias Changed =
    { part : Narrowed.Part
    , modules : Dict Key Module
    , interfaces : Dict Key Interface
    , origins : Dict Key (Dict String Related)
    }


type alias ModuleState =
    { dependency : Dependency
    , origins : Dict String Related
    }


type alias Progress =
    { modules : Dict Key Module
    , interfaces : Dict Key Interface
    , origins : Dict Key (Dict String Related)
    , states : Dict Key ModuleState
    }


type alias Candidate =
    { home : Key
    , path : String
    , kind : String
    , line : Int
    , column : Int
    , part : String
    , before : String
    , after : String
    }


{-| A change that could be tried.
-}
type alias Possible =
    { source : Written
    , change : Change
    }


type alias Outcome =
    { candidate : Candidate
    , outcome : String
    , detail : String
    }


type alias Rules =
    { count : Int
    , refuted : Set TypeName
    , unknown : Set TypeName
    , failing : List String
    }


keyOf : ModuleId -> Key
keyOf home =
    ( home.package, home.name )


keyOfName : GlobalName -> Key
keyOfName name =
    keyOf name.home


asking : Request -> Asking String
asking request =
    case buildBaseline request of
        Err reason ->
            Asking.answered reason

        Ok baseline ->
            baselineTestsQuestion request baseline
                |> Asking.andThen
                    (\hasTestAnswer ->
                        Answers.prove baseline.world baseline.modules
                            |> Asking.andThen
                                (\answers ->
                                    let
                                        rules =
                                            rulesBefore answers

                                        moduleSources =
                                            request.sources
                                                |> List.filter (isSuite >> not)
                                                |> List.sortBy .path

                                        allParts =
                                            moduleSources
                                                |> List.concatMap (\source -> partsOfSource source.path source.text)
                                                |> Set.fromList

                                        candidates =
                                            moduleSources
                                                |> List.concatMap (possibleIn request.searched)
                                                |> spread request.seed
                                    in
                                    runCampaign
                                        request
                                        baseline
                                        rules
                                        hasTestAnswer
                                        candidates
                                        Set.empty
                                        0
                                        []
                                        |> Asking.map
                                            (\results ->
                                                lastWord baseline rules allParts results
                                            )
                                )
                    )


baselineTestsQuestion : Request -> Baseline -> Asking Bool
baselineTestsQuestion request baseline =
    if not baseline.hasTests then
        Asking.answered False

    else
        let
            unchanged =
                { part = { original = baseline.modules, changed = baseline.modules }
                , modules = baseline.modules
                , interfaces = baseline.interfaces
                , origins = baseline.origins
                }
        in
        case testsText request baseline unchanged of
            Err _ ->
                Asking.answered False

            Ok program ->
                Asking.ask (Tests program) |> Asking.map (always True)


rulesBefore : List Answer -> Rules
rulesBefore answers =
    let
        ofVerdict wanted =
            answers
                |> List.filter (\answer -> answer.verdict == wanted)
                |> List.map (.property >> typeName)
                |> Set.fromList

        names =
            answers
                |> List.filter (\answer -> answer.verdict == Refuted)
                |> List.map (.property >> qualifiedName)
                |> Set.fromList
                |> Set.toList
    in
    { count = List.length answers
    , refuted = ofVerdict Refuted
    , unknown = ofVerdict Unknown
    , failing = names
    }


qualifiedName : GlobalName -> String
qualifiedName name =
    String.join "." (name.home.name ++ [ name.name ])


{-| Which call gives something else, and the fault if one of the two has one.
-}


{-| Which rule noticed the change, and for what.
-}
formatFailure : Answer -> String
formatFailure { property, counterexample } =
    case counterexample of
        Just values ->
            qualifiedName property ++ " fails for " ++ values

        Nothing ->
            qualifiedName property ++ " fails"


formatDifference : Difference -> String
formatDifference { name, place, reason } =
    let
        call =
            -- A value that needs no input has no place.
            "differs for " ++ String.trimRight (qualifiedName name ++ " " ++ place)
    in
    -- Both results are compared by a rule, and its False only says that they differ.
    if String.startsWith "returned False" reason then
        call

    else
        call ++ ": " ++ reason


{-| `tried` has the text of each module that was tried, by its path: two changes can give the same one.
-}
runCampaign :
    Request
    -> Baseline
    -> Rules
    -> Bool
    -> List Possible
    -> Set ( String, String )
    -> Int
    -> List Outcome
    -> Asking (List Outcome)
runCampaign request baseline rules hasTestAnswer candidates tried valid found =
    if valid >= request.count || List.isEmpty candidates then
        Asking.answered found

    else
        let
            ( batch, rest, triedNow ) =
                nextBatch (min (atOnce request rules) (request.count - valid)) candidates tried

            attempted =
                Set.size tried
        in
        batch
            |> List.indexedMap
                (\offset ( candidate, text ) ->
                    evaluateChange request baseline rules hasTestAnswer (attempted + offset) candidate text
                )
            |> Asking.all
            |> Asking.andThen (\results -> Asking.ask Pause |> Asking.map (always results))
            |> Asking.andThen
                (\results ->
                    let
                        validHere =
                            results |> List.filter (\item -> item.outcome /= "INVALID") |> List.length
                    in
                    runCampaign
                        request
                        baseline
                        rules
                        hasTestAnswer
                        rest
                        triedNow
                        (valid + validHere)
                        (found ++ results)
                )


{-| How many changes are tried in one round. Together they need less waiting for the solver, but memory is only given
back
after a round (`native/compiler.c`). A change takes some 180 bytes for each character of the program and as much for a
rule as for 950
characters, and a round may take about 600 MB.
-}
atOnce : Request -> Rules -> Int
atOnce { sources } { count } =
    let
        size =
            (sources |> List.map (.text >> String.length) |> List.sum) + 950 * count
    in
    clamp 1 8 (3300000 // max 1 size)


{-| So many changes, each with the text that it gives, and what is left.
-}
nextBatch :
    Int
    -> List Possible
    -> Set ( String, String )
    -> ( List ( Candidate, String ), List Possible, Set ( String, String ) )
nextBatch wanted candidates tried =
    case candidates of
        { source, change } :: rest ->
            if wanted <= 0 then
                ( [], candidates, tried )

            else
                case Changes.edit source.text change |> Maybe.andThen (notIn tried source.path) of
                    Nothing ->
                        nextBatch wanted rest tried

                    Just edit ->
                        let
                            ( others, left, triedNow ) =
                                nextBatch (wanted - 1) rest (Set.insert ( source.path, edit.changed ) tried)
                        in
                        ( ( candidateOf source change edit, edit.changed ) :: others, left, triedNow )

        [] ->
            ( [], [], tried )


notIn : Set ( String, String ) -> String -> Edit -> Maybe Edit
notIn tried path edit =
    if Set.member ( path, edit.changed ) tried then
        Nothing

    else
        Just edit


candidateOf : Written -> Change -> Edit -> Candidate
candidateOf source { kind, range, part } { before, after } =
    let
        (Range _ line column _ _ _) =
            range
    in
    { home = ( "app", source.name )
    , path = source.path
    , kind = kind
    , line = line
    , column = column
    , part = part
    , before = before
    , after = after
    }


evaluateChange :
    Request
    -> Baseline
    -> Rules
    -> Bool
    -> Int
    -> Candidate
    -> String
    -> Asking Outcome
evaluateChange request baseline before hasTestAnswer index candidate text =
    case checkChanged baseline candidate text of
        Err reason ->
            Asking.answered { candidate = candidate, outcome = "INVALID", detail = reason }

        Ok changed ->
            Answers.prove baseline.world changed.part.changed
                |> Asking.andThen
                    (\answers ->
                        case firstNewlyRefuted before.refuted answers of
                            Just answer ->
                                Asking.answered
                                    { candidate = candidate
                                    , outcome = "KILLED"
                                    , detail = formatFailure answer
                                    }

                            Nothing ->
                                afterRules request baseline before hasTestAnswer index candidate changed answers
                    )


afterRules :
    Request
    -> Baseline
    -> Rules
    -> Bool
    -> Int
    -> Candidate
    -> Changed
    -> List Answer
    -> Asking Outcome
afterRules request baseline before hasTestAnswer index candidate changed answers =
    if hasTestAnswer then
        case testsText request baseline changed of
            Err _ ->
                finishAfterTests request baseline before index candidate changed answers ""

            Ok program ->
                Asking.ask (Tests program)
                    |> Asking.andThen
                        (\answer ->
                            finishAfterTests request baseline before index candidate changed answers answer
                        )

    else
        finishAfterTests request baseline before index candidate changed answers ""


finishAfterTests :
    Request
    -> Baseline
    -> Rules
    -> Int
    -> Candidate
    -> Changed
    -> List Answer
    -> String
    -> Asking Outcome
finishAfterTests request baseline before index candidate changed answers testAnswer =
    if testAnswer /= "" then
        Asking.answered { candidate = candidate, outcome = "KILLED-BY-TEST", detail = testAnswer }

    else
        case firstNewlyUnknown before.unknown answers of
            Just answer ->
                Asking.answered
                    { candidate = candidate
                    , outcome = "SURVIVED-UNKNOWN"
                    , detail = qualifiedName answer.property
                    }

            Nothing ->
                Differing.compare
                    baseline.world
                    changed.part.original
                    baseline.own
                    changed.part.changed
                    (request.seed + index)
                    |> Asking.map
                        (\differences ->
                            case differences of
                                [] ->
                                    { candidate = candidate
                                    , outcome = "POSSIBLY-EQUIVALENT"
                                    , detail = ""
                                    }

                                first :: _ ->
                                    { candidate = candidate
                                    , outcome = "MISSED"
                                    , detail = formatDifference first
                                    }
                        )


firstNewlyRefuted : Set TypeName -> List Answer -> Maybe Answer
firstNewlyRefuted before answers =
    answers
        |> List.filter
            (\answer ->
                answer.verdict == Refuted && not (Set.member (typeName answer.property) before)
            )
        |> List.head


firstNewlyUnknown : Set TypeName -> List Answer -> Maybe Answer
firstNewlyUnknown before answers =
    answers
        |> List.filter
            (\answer ->
                answer.verdict == Unknown && not (Set.member (typeName answer.property) before)
            )
        |> List.head


lastWord : Baseline -> Rules -> Set String -> List Outcome -> String
lastWord baseline before allParts results =
    let
        weak =
            results
                |> List.filter (\item -> item.outcome == "MISSED")
                |> List.map (.candidate >> .part)
                |> Set.fromList

        searched =
            Set.diff allParts weak |> Set.toList |> String.join ","

        beforeLines =
            before.failing |> List.map (\name -> "before\t" ++ Told.escaped name)

        outcomeLines =
            results |> List.map outcomeLine
    in
    String.join "\n" (beforeLines ++ outcomeLines ++ [ "searched\t" ++ searched ]) ++ "\n"


outcomeLine : Outcome -> String
outcomeLine item =
    let
        candidate =
            item.candidate
    in
    [ "change"
    , item.outcome
    , candidate.kind
    , Told.escaped candidate.path
    , String.fromInt candidate.line
    , String.fromInt candidate.column
    , Told.escaped candidate.before
    , Told.escaped candidate.after
    , Told.escaped item.detail
    ]
        |> String.join "\t"



-- THE UNCHANGED PROGRAM


buildBaseline : Request -> Result String Baseline
buildBaseline request =
    let
        analysis =
            Project.editor Project.Everything request.settings request.catalog request.sources
    in
    if not (List.isEmpty analysis.errors) then
        Err (Told.lines analysis.errors)

    else
        let
            pages =
                analysis.pages
                    |> List.map (\page -> ( keyOf page.home, page ))
                    |> Dict.fromList

            interfaces =
                analysis.interfaces
                    |> List.map (\contract -> ( keyOf contract.home, contract ))
                    |> Dict.fromList

            origins =
                pages |> Dict.map (\_ page -> pageOrigins page)

            own =
                pages
                    |> Dict.toList
                    |> List.filter (\( _, page ) -> page.home.package == "app")
                    |> List.map Tuple.first
                    |> Set.fromList
        in
        lowerReachable request.catalog pages interfaces own
            |> Result.map
                (\modules ->
                    let
                        world =
                            Proving.worldOf
                                { isQuick = False
                                , contents = request.catalog.contents
                                , paths = request.paths
                                , make = request.make
                                }
                                request.given
                    in
                    { catalog = request.catalog
                    , settings = request.settings
                    , pages = pages
                    , interfaces = interfaces
                    , origins = origins
                    , modules = modules
                    , own = own
                    , known =
                        Narrowed.known
                            (\( package, name ) -> world.isCheck { package = package, name = name })
                            (Differing.isCompared modules)
                            own
                            modules
                    , world = world
                    , hasTests = List.any isSuite request.sources
                    , paths = request.paths
                    }
                )


pageOrigins : Page -> Dict String Related
pageOrigins page =
    page.origins
        |> List.filterMap
            (\( key, related ) ->
                case key of
                    ValueKey name ->
                        Just ( name.name, related )

                    _ ->
                        Nothing
            )
        |> Dict.fromList


lowerReachable :
    Catalog
    -> Dict Key Page
    -> Dict Key Interface
    -> Set Key
    -> Result String (Dict Key Module)
lowerReachable catalog pages interfaces own =
    let
        contents =
            catalog.contents |> Dict.values |> List.map (.home >> keyOf) |> Set.fromList

        reachable =
            reachableKeys pages (Set.union own contents)

        lowerOne key found =
            case Dict.get key pages of
                Nothing ->
                    Err ("no page for module " ++ String.join "." (Tuple.second key))

                Just page ->
                    lowerPage catalog pages interfaces key page
                        |> Result.map (\module_ -> Dict.insert key module_ found)
    in
    reachable
        |> Set.toList
        |> List.foldl
            (\key state -> Result.andThen (lowerOne key) state)
            (Ok Dict.empty)


reachableKeys : Dict Key Page -> Set Key -> Set Key
reachableKeys pages initial =
    let
        present =
            Set.filter (\key -> Dict.member key pages) initial

        expand queue found =
            case queue of
                [] ->
                    found

                key :: rest ->
                    let
                        targets =
                            Dict.get key pages
                                |> Maybe.map (.targets >> List.map keyOf)
                                |> Maybe.withDefault []
                                |> List.filter (\target -> Dict.member target pages)

                        fresh =
                            targets |> List.filter (\target -> not (Set.member target found))
                    in
                    expand (rest ++ fresh)
                        (fresh |> List.foldl (\target current -> Set.insert target current) found)
    in
    expand (Set.toList present) present


lowerPage :
    Catalog
    -> Dict Key Page
    -> Dict Key Interface
    -> Key
    -> Page
    -> Result String Module
lowerPage catalog pages interfaces key page =
    case ( page.context, page.resolved, page.typed ) of
        ( Just context, Just resolved, Just typed ) ->
            case page.dependency of
                Ready contract ->
                    Lower.lower
                        { home = page.home
                        , text = page.text
                        , language = context.language
                        , meanings = catalog.meanings
                        , interfaces = Dict.remove key interfaces
                        , types = resolved.types
                        , typed = typed
                        , contract = contract
                        }
                        |> Result.mapError (String.join "; ")

                Blocked _ _ _ ->
                    Err ("module " ++ String.join "." page.home.name ++ " could not be lowered")

        _ ->
            Err ("module " ++ String.join "." page.home.name ++ " has errors")



-- CHECKING ONE CHANGED MODULE AND THOSE THAT IMPORT IT


checkChanged : Baseline -> Candidate -> String -> Result String Changed
checkChanged baseline candidate changed =
    case Dict.get candidate.home baseline.pages of
        Nothing ->
            Err "The changed module is not in the project."

        Just page ->
            let
                affected =
                    importersOf baseline.pages baseline.own (Set.singleton candidate.home)

                ordered =
                    orderAffected baseline.pages affected

                start =
                    { modules = baseline.modules
                    , interfaces = baseline.interfaces
                    , origins = baseline.origins
                    , states = Dict.empty
                    }
            in
            walkAffected baseline candidate changed ordered start
                |> Result.map
                    (\progress ->
                        { part =
                            Narrowed.partFor baseline.known affected progress.modules
                                |> Maybe.withDefault { original = baseline.modules, changed = progress.modules }
                        , modules = progress.modules
                        , interfaces = progress.interfaces
                        , origins = progress.origins
                        }
                    )
                |> Result.mapError identity


importersOf : Dict Key Page -> Set Key -> Set Key -> Set Key
importersOf pages own affected =
    let
        adds page =
            page.targets
                |> List.map keyOf
                |> List.any (\target -> Set.member target affected)

        more =
            own
                |> Set.toList
                |> List.filter
                    (\key ->
                        not (Set.member key affected)
                            && (Dict.get key pages |> Maybe.map adds |> Maybe.withDefault False)
                    )
    in
    if List.isEmpty more then
        affected

    else
        importersOf pages own (Set.union affected (Set.fromList more))


orderAffected : Dict Key Page -> Set Key -> List Key
orderAffected pages affected =
    let
        dependencies key =
            Dict.get key pages
                |> Maybe.map (.targets >> List.map keyOf)
                |> Maybe.withDefault []
                |> List.filter (\target -> Set.member target affected)

        visit key ( visited, order ) =
            if Set.member key visited then
                ( visited, order )

            else
                let
                    ( afterDeps, afterOrder ) =
                        List.foldl visit ( visited, order ) (dependencies key)
                in
                ( Set.insert key afterDeps, key :: afterOrder )
    in
    affected
        |> Set.toList
        |> List.foldl visit ( Set.empty, [] )
        |> Tuple.second
        |> List.reverse


walkAffected :
    Baseline
    -> Candidate
    -> String
    -> List Key
    -> Progress
    -> Result String Progress
walkAffected baseline candidate changed ordered progress =
    case ordered of
        [] ->
            Ok progress

        key :: rest ->
            let
                text =
                    if key == candidate.home then
                        changed

                    else
                        Dict.get key baseline.pages
                            |> Maybe.map .text
                            |> Maybe.withDefault ""
            in
            case checkOne baseline key text progress of
                Err reason ->
                    Err reason

                Ok next ->
                    walkAffected baseline candidate changed rest next


checkOne : Baseline -> Key -> String -> Progress -> Result String Progress
checkOne baseline key text progress =
    case Dict.get key baseline.pages of
        Nothing ->
            Err "The module is not in the project."

        Just page ->
            let
                tree =
                    Parsing.parse text
            in
            if not (List.isEmpty tree.errors) then
                Err (Told.lines (syntaxErrors page.path tree))

            else
                case page.context of
                    Nothing ->
                        Err ("module " ++ String.join "." page.home.name ++ " could not be checked")

                    Just baseContext ->
                        let
                            context =
                                updatedContext baseContext progress.states

                            resolved =
                                Resolve.resolve context tree
                        in
                        case resolved of
                            Nothing ->
                                Err "The module has no header that can be read."

                            Just found ->
                                let
                                    result =
                                        Checking.check context found
                                in
                                if not (List.isEmpty result.errors) then
                                    Err (Told.lines result.errors)

                                else
                                    finishModule baseline key page text context result progress


updatedContext : Context -> Dict Key ModuleState -> Context
updatedContext base states =
    let
        dependencies =
            base.dependencies
                |> Dict.map
                    (\key old ->
                        Dict.get key states
                            |> Maybe.map .dependency
                            |> Maybe.withDefault old
                    )

        origins =
            base.origins
                |> Dict.map
                    (\key old ->
                        Dict.get key states
                            |> Maybe.map .origins
                            |> Maybe.withDefault old
                    )
    in
    { base
        | dependencies = dependencies
        , origins = origins
        , problems = []
        , damage = []
    }


finishModule :
    Baseline
    -> Key
    -> Page
    -> String
    -> Context
    -> Checking.Result
    -> Progress
    -> Result String Progress
finishModule baseline key page text context result progress =
    case result.dependency of
        Ready contract ->
            Lower.lower
                { home = page.home
                , text = text
                , language = context.language
                , meanings = baseline.catalog.meanings
                , interfaces = Dict.remove key progress.interfaces
                , types = result.resolved.types
                , typed = result.typed
                , contract = contract
                }
                |> Result.mapError (String.join "; ")
                |> Result.map
                    (\module_ ->
                        let
                            origins =
                                resolvedOrigins result.resolved
                        in
                        { progress
                            | modules = Dict.insert key module_ progress.modules
                            , interfaces = Dict.insert key contract progress.interfaces
                            , origins = Dict.insert key origins progress.origins
                            , states =
                                Dict.insert key
                                    { dependency = result.dependency, origins = origins }
                                    progress.states
                        }
                    )

        Blocked id _ _ ->
            Err ("module " ++ String.join "." id.name ++ " is not ready")


resolvedOrigins : { record | origins : List ( OriginKey, Related ) } -> Dict String Related
resolvedOrigins resolved =
    resolved.origins
        |> List.filterMap
            (\( key, related ) ->
                case key of
                    ValueKey name ->
                        Just ( name.name, related )

                    _ ->
                        Nothing
            )
        |> Dict.fromList


syntaxErrors : String -> Parsing.Report -> List Diagnostic
syntaxErrors path tree =
    let
        one error reports =
            reports
                |> Reports.report "P001" error.range error.problem.expected error.problem.found []
                |> Tuple.second
                |> Reports.advise error.problem.hint
    in
    tree.errors
        |> List.foldl one (Reports.empty path)
        |> .errors
        |> List.reverse



-- THE TEST PROGRAM


testsText : Request -> Baseline -> Changed -> Result String String
testsText request baseline changed =
    let
        pathOf moduleHome =
            Dict.get ( moduleHome.package, moduleHome.name ) request.paths |> Maybe.withDefault ""

        source =
            Suites.source (always True) pathOf (Dict.values changed.modules)

        generatedHome =
            { package = "app", name = [ "Generated", "Tests" ] }

        tree =
            Parsing.parse source

        context =
            generatedContext request baseline changed.interfaces changed.origins tree
    in
    if not (List.isEmpty tree.errors) then
        Err (Told.lines (syntaxErrors Suites.path tree))

    else
        case Resolve.resolve context tree of
            Nothing ->
                Err "The test program has no header."

            Just found ->
                let
                    result =
                        Checking.check context found
                in
                if not (List.isEmpty result.errors) then
                    Err (Told.lines result.errors)

                else
                    finishTests request baseline changed pathOf source generatedHome context result


finishTests :
    Request
    -> Baseline
    -> Changed
    -> (ModuleId -> String)
    -> String
    -> ModuleId
    -> Context
    -> Checking.Result
    -> Result String String
finishTests request baseline changed pathOf source generatedHome context result =
    let
        key =
            keyOf generatedHome
    in
    case result.dependency of
        Blocked _ _ _ ->
            Err "The test program is not ready."

        Ready contract ->
            Lower.lower
                { home = generatedHome
                , text = source
                , language = context.language
                , meanings = request.catalog.meanings
                , interfaces = Dict.remove key changed.interfaces
                , types = result.resolved.types
                , typed = result.typed
                , contract = contract
                }
                |> Result.mapError (String.join "; ")
                |> Result.andThen
                    (\module_ ->
                        let
                            needed =
                                generatedDependencies baseline context changed.modules

                            modules =
                                Dict.insert key module_ changed.modules
                        in
                        lowerMissingPages baseline changed.interfaces needed modules
                            |> Result.map (testsProgram request pathOf)
                    )


testsProgram : Request -> (ModuleId -> String) -> Dict Key Module -> String
testsProgram request pathOf modules =
    let
        program =
            request.makeTests (Dict.values modules)

        told =
            Suites.told (always True) pathOf (Dict.values modules)
    in
    String.join "\n" (told ++ [ program ])


generatedDependencies :
    Baseline
    -> Context
    -> Dict Key Module
    -> Set Key
generatedDependencies baseline context present =
    let
        initial =
            Dict.keys context.dependencies
                |> List.foldl (\key found -> Set.insert key found) Set.empty

        presentKeys =
            present |> Dict.keys |> Set.fromList

        expand queue found =
            case queue of
                [] ->
                    Set.diff found presentKeys

                key :: rest ->
                    let
                        targets =
                            Dict.get key baseline.pages
                                |> Maybe.map (.targets >> List.map keyOf)
                                |> Maybe.withDefault []
                                |> List.filter (\target -> Dict.member target baseline.pages)
                                |> List.filter (\target -> not (Set.member target found))
                    in
                    expand (rest ++ targets)
                        (targets |> List.foldl (\target current -> Set.insert target current) found)
    in
    expand (Set.toList initial) initial


lowerMissingPages :
    Baseline
    -> Dict Key Interface
    -> Set Key
    -> Dict Key Module
    -> Result String (Dict Key Module)
lowerMissingPages baseline interfaces keys modules =
    keys
        |> Set.toList
        |> List.foldl
            (\key state ->
                Result.andThen
                    (\found ->
                        case ( Dict.get key baseline.pages, Dict.get key modules ) of
                            ( Just page, Nothing ) ->
                                lowerPage baseline.catalog baseline.pages interfaces key page
                                    |> Result.map (\module_ -> Dict.insert key module_ found)

                            _ ->
                                Ok found
                    )
                    state
            )
            (Ok modules)


generatedContext :
    Request
    -> Baseline
    -> Dict Key Interface
    -> Dict Key (Dict String Related)
    -> Parsing.Report
    -> Context
generatedContext request baseline interfaces origins tree =
    let
        visibleMany =
            visibleModules request.catalog baseline

        visible =
            onlyVisible visibleMany

        ( collectedDependencies, collectedOrigins ) =
            generatedImports request visibleMany interfaces origins tree
    in
    { home = { package = "app", name = [ "Generated", "Tests" ] }
    , path = Suites.path
    , problems = []
    , damage = []
    , visible = visible
    , dependencies = collectedDependencies
    , origins = collectedOrigins
    , defaults = request.catalog.profile.defaults
    , language = request.catalog.profile.language
    , headers = request.catalog.profile.headers
    , hidden = Set.empty
    , primitives = Dict.empty
    , added = Dict.empty
    , kernelViews = Dict.empty
    , allowOperators = False
    , allowKernel = False
    , allowPorts = True
    , allowForeign = request.settings.isLibrary
    , lastCounts = request.settings.lastCounts
    , portRules = request.catalog.profile.portRules
    , portPayload = request.catalog.profile.portPayload
    }


onlyVisible : Dict (List String) (List ModuleId) -> Dict (List String) ModuleId
onlyVisible visibleMany =
    let
        onlyOne ( name, homes ) =
            case homes of
                [ home ] ->
                    Just ( name, home )

                _ ->
                    Nothing
    in
    visibleMany |> Dict.toList |> List.filterMap onlyOne |> Dict.fromList


generatedImports :
    Request
    -> Dict (List String) (List ModuleId)
    -> Dict Key Interface
    -> Dict Key (Dict String Related)
    -> Parsing.Report
    -> ( Dict Key Dependency, Dict Key (Dict String Related) )
generatedImports request visibleMany interfaces origins tree =
    let
        names =
            (request.catalog.profile.defaults |> List.map importParts)
                ++ (tree.imports |> List.map (\(At _ item) -> importParts item))

        keys =
            names
                |> List.filterMap
                    (\parts ->
                        Dict.get parts visibleMany
                            |> Maybe.andThen List.head
                            |> Maybe.map keyOf
                    )
                |> List.foldl (\key found -> Set.insert key found) Set.empty
                |> Set.toList

        addModule key ( foundDependencies, foundOrigins ) =
            case Dict.get key interfaces of
                Just contract ->
                    ( Dict.insert key (Ready contract) foundDependencies
                    , Dict.insert key (Dict.get key origins |> Maybe.withDefault Dict.empty) foundOrigins
                    )

                Nothing ->
                    ( foundDependencies, foundOrigins )
    in
    keys |> List.foldl addModule ( Dict.empty, Dict.empty )


importParts : Import -> List String
importParts (Import (At _ parts) _ _) =
    parts


visibleModules : Catalog -> Baseline -> Dict (List String) (List ModuleId)
visibleModules catalog baseline =
    let
        own =
            baseline.pages
                |> Dict.values
                |> List.filter (\page -> page.home.package == "app")
                |> List.map .home

        exposedBy ( packageName, package ) =
            package.exposed
                |> List.map (\name -> { package = packageName, name = name })

        others =
            catalog.packages
                |> Dict.toList
                |> List.concatMap exposedBy

        add home found =
            Dict.update home.name (Maybe.withDefault [] >> (::) home >> Just) found
    in
    (own ++ others)
        |> List.foldl (\home found -> add home found) Dict.empty
        |> Dict.map (\_ several -> nearest catalog "app" several)


nearest : Catalog -> String -> List ModuleId -> List ModuleId
nearest catalog packageName several =
    let
        comesWithTool id =
            [ "elm/", "elm-explorations/", "dotelm/" ]
                |> List.any (\start -> String.startsWith start id.package)

        distance id =
            if id.package == packageName then
                0

            else if comesWithTool id then
                2

            else
                1

        closest =
            several |> List.map distance |> List.minimum
    in
    if List.any (\id -> id.package == catalog.profile.language.int.home.package) several then
        several

    else
        several |> List.filter (\id -> Just (distance id) == closest)



-- CHANGES AND THEIR ORDER


isSuite : Written -> Bool
isSuite source =
    String.startsWith "tests/" (String.replace "\\" "/" source.path)
        && (case Parsing.parse source.text of
                report ->
                    report.imports
                        |> List.any
                            (\(At _ (Import (At _ name) _ _)) ->
                                List.member name [ [ "Test" ], [ "Expect" ], [ "Fuzz" ] ]
                            )
           )


partsOfSource : String -> String -> List String
partsOfSource path source =
    case Parsing.parse source of
        report ->
            if List.isEmpty report.errors then
                report.declarations
                    |> List.filterMap
                        (\(At range _) ->
                            case range of
                                Range start _ _ finish _ _ ->
                                    Just (path ++ "\n" ++ String.slice start finish source)
                        )
                    |> List.map fingerprint

            else
                []


possibleIn : Set String -> Written -> List Possible
possibleIn searched source =
    Changes.possible source.path source.text
        |> List.filter (\{ part } -> not (Set.member part searched))
        |> List.map (Possible source)


randomValues : Int -> Int -> List Int
randomValues seed count =
    if count <= 0 then
        []

    else
        List.range 1 count
            |> List.foldl
                (\_ ( state, found ) ->
                    let
                        ( value, next ) =
                            nextRandom state
                    in
                    ( next, value :: found )
                )
                ( seededRandom seed, [] )
            |> Tuple.second
            |> List.reverse


type alias RandomState =
    { array : Array Int
    , firstIndex : Int
    , secondIndex : Int
    }


seededRandom : Int -> RandomState
seededRandom seed =
    let
        subtraction =
            if seed == -2147483648 then
                2147483647

            else if seed < 0 then
                -seed

            else
                seed

        initial =
            Array.repeat 56 0 |> Array.set 55 (161803398 - subtraction)
    in
    { array = seedMix (seedFill (161803398 - subtraction) initial)
    , firstIndex = 0
    , secondIndex = 21
    }


seedFill : Int -> Array Int -> Array Int
seedFill initialMj initial =
    let
        fill index mk mj array =
            if index >= 55 then
                array

            else
                let
                    position =
                        modBy 55 (21 * index)

                    stored =
                        Array.set position mk array

                    nextMk =
                        mj - mk

                    normalizedMk =
                        if nextMk < 0 then
                            nextMk + 2147483647

                        else
                            nextMk

                    nextMj =
                        Array.get position stored |> Maybe.withDefault 0
                in
                fill (index + 1) normalizedMk nextMj stored
    in
    fill 1 1 initialMj initial


seedMix : Array Int -> Array Int
seedMix initial =
    let
        mix pass index array =
            if pass >= 5 then
                array

            else if index >= 56 then
                mix (pass + 1) 1 array

            else
                let
                    value =
                        (Array.get index array |> Maybe.withDefault 0)
                            - (Array.get (1 + modBy 55 (index + 30)) array |> Maybe.withDefault 0)

                    normalized =
                        if value < 0 then
                            value + 2147483647

                        else
                            value
                in
                mix pass (index + 1) (Array.set index normalized array)
    in
    mix 1 1 initial


nextRandom : RandomState -> ( Int, RandomState )
nextRandom state =
    let
        modulus =
            2147483647

        first =
            if state.firstIndex + 1 >= 56 then
                1

            else
                state.firstIndex + 1

        second =
            if state.secondIndex + 1 >= 56 then
                1

            else
                state.secondIndex + 1

        difference =
            (Array.get first state.array |> Maybe.withDefault 0)
                - (Array.get second state.array |> Maybe.withDefault 0)

        reduced =
            if difference == modulus then
                difference - 1

            else
                difference

        value =
            if reduced < 0 then
                reduced + modulus

            else
                reduced
    in
    ( value
    , { state
        | array = Array.set first value state.array
        , firstIndex = first
        , secondIndex = second
      }
    )


spread : Int -> List Possible -> List Possible
spread seed candidates =
    let
        groups =
            candidates |> groupBy (.change >> .kind)
    in
    groups
        |> shuffleGroups (seededRandom seed)
        |> Tuple.second
        |> interleaveGroups
        |> List.take 2000


{-| By their keys, each group in the order of the items.
-}
groupBy : (item -> comparable) -> List item -> List ( comparable, List item )
groupBy keyOfItem items =
    let
        add item =
            Dict.update (keyOfItem item) (Maybe.withDefault [] >> (::) item >> Just)
    in
    items |> List.foldr add Dict.empty |> Dict.toList


shuffleGroups :
    RandomState
    -> List ( String, List Possible )
    -> ( RandomState, List (List Possible) )
shuffleGroups state groups =
    let
        step ( _, items ) ( current, found ) =
            let
                ( next, shuffled ) =
                    shuffleKindGroup current items
            in
            ( next, found ++ [ shuffled ] )
    in
    List.foldl step ( state, [] ) groups


shuffleKindGroup : RandomState -> List Possible -> ( RandomState, List Possible )
shuffleKindGroup state items =
    let
        projects =
            items |> groupBy (.source >> .path)

        step ( _, projectItems ) ( current, found ) =
            let
                ( next, shuffled ) =
                    shuffleList projectItems current
            in
            ( next, found ++ [ shuffled ] )

        ( nextState, shuffledProjects ) =
            List.foldl step ( state, [] ) projects
    in
    ( nextState, interleaveGroups shuffledProjects )


shuffleList : List Possible -> RandomState -> ( RandomState, List Possible )
shuffleList items state =
    let
        step item ( current, keyed ) =
            let
                ( key, next ) =
                    nextRandom current
            in
            ( next, ( key, item ) :: keyed )

        ( nextState, keyedItems ) =
            List.foldl step ( state, [] ) items
    in
    ( nextState
    , keyedItems
        |> List.reverse
        |> List.sortBy Tuple.first
        |> List.map Tuple.second
    )


{-| The first of each group, then the second of each, and so on.
-}
interleaveGroups : List (List item) -> List item
interleaveGroups groups =
    groups
        |> List.indexedMap (\group -> List.indexedMap (\turn item -> ( ( turn, group ), item )))
        |> List.concat
        |> List.sortBy Tuple.first
        |> List.map Tuple.second


atIndex : Int -> List item -> Maybe item
atIndex index items =
    List.head (List.drop index items)
