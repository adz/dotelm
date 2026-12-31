module Project exposing
    ( Analysis
    , Extent(..)
    , Outcome
    , Page
    , Run
    , Settings
    , Written
    , analysisOf
    , check
    , cores
    , coresIn
    , coresOf
    , derived
    , editor
    , mistakes
    , reached
    , runAgain
    , whole
    , withCore
    , withOne
    )

{-| Checks a whole project: finds out what depends on what, and checks each module after everything it imports.
-}

import Array
import Catalog exposing (Catalog, Source)
import Checked exposing (..)
import Checking
import Codes
import Context exposing (Context)
import Core
import Deriving
import Dict exposing (Dict)
import Evaluator
import GapRules
import Graph
import Infer exposing (Typed)
import Lower
import Parsing
import Reports exposing (Diagnostic, Related)
import Resolve exposing (ResolvedModule)
import Set exposing (Set)
import Suggestions
import Syntax exposing (Header(..), Import(..), Located(..), QualifiedName, Range)


{-| A module as someone wrote it, with the name that its place in the project gives it.
-}
type alias Written =
    { name : List String, path : String, text : String }


{-| Only a library may have foreign modules. With `lastCounts`, naming a type again in a second import replaces what
the name meant. With `asksLines`, signatures and effects that are not written are told. The project may only
import from the packages in `listed`, which has their names, and without that list from every one there is.
-}
type alias Settings =
    { isLibrary : Bool, lastCounts : Bool, asksLines : Bool, listed : Maybe (List String) }


{-| Every error in the order of the files, and what each module without errors offers, those of the libraries
included.
-}
type alias Outcome =
    { errors : List Diagnostic, interfaces : List Interface }


{-| A module's identity in a form that dictionaries can hold.
-}
type alias Key =
    ( String, List String )


keyOf : ModuleId -> Key
keyOf { package, name } =
    ( package, name )


dotted : List String -> String
dotted =
    String.join "."


idOfKey : Key -> ModuleId
idOfKey ( package, name ) =
    { package = package, name = name }


{-| `origins` says where the module declares its values. `core` is there when it is asked for and the module has no
errors. `unwritten` has the lines that are missing.
-}
type alias Done =
    { dependency : Dependency
    , origins : Dict String Related
    , errors : List Diagnostic
    , unwritten : List Diagnostic
    , core : Maybe (Result (List String) Core.Module)
    , source : Source
    , mentions : List Mention
    , originsByKey : List ( OriginKey, Related )
    , examined : Maybe Examined
    , targets : List ModuleId
    }


type alias Examined =
    { resolved : ResolvedModule
    , typed : Typed
    , context : Context
    }


{-| One module as the editor can see it, whatever errors it has.
-}
type alias Page =
    { home : ModuleId
    , path : String
    , text : String
    , tree : Parsing.Report
    , errors : List Diagnostic
    , dependency : Dependency
    , origins : List ( OriginKey, Related )
    , mentions : List Mention
    , resolved : Maybe ResolvedModule
    , typed : Maybe Typed
    , context : Maybe Context
    , targets : List ModuleId
    }


{-| Every module, the interfaces and all errors, for an editor's questions.
-}
type alias Analysis =
    { pages : List Page
    , interfaces : List Interface
    , errors : List Diagnostic
    }


{-| Modules for an editor, including what could be read and typed despite errors.
-}
editor : Extent -> Settings -> Catalog -> List Written -> Analysis
editor extent settings catalog written =
    run extent False settings catalog written |> analysisOf


{-| The check of what a project reaches.
-}
reached : Settings -> Catalog -> List Written -> Run
reached =
    run Reached False


{-| The check of a project and of all libraries, which an editor also asks about. `runAgain` can go on from it.
-}
whole : Settings -> Catalog -> List Written -> Run
whole =
    run Everything False


{-| The check of what a project reaches, with core. `runAgain` can go on from it. A module that is added later can
import the libraries' modules with one of these names too.
-}
withCore : List (List String) -> Settings -> Catalog -> List Written -> Run
withCore names settings catalog =
    let
        isNamed { home } =
            List.member home.name names

        more =
            Dict.values catalog.packages
                |> List.concatMap (.sources >> Dict.values)
                |> List.filter isNamed
                |> List.map (.home >> keyOf)
    in
    runFrom (more ++ listingOf True catalog) Reached True settings catalog


{-| Every module as core, or what is wrong, as `cores` gives it.
-}
coresIn : Run -> Result ( List Diagnostic, List String ) (List Core.Module)
coresIn found =
    Dict.values found.done |> coresOf


{-| What an editor can ask about a check.
-}
analysisOf : Run -> Analysis
analysisOf found =
    let
        pages =
            found.done
                |> Dict.values
                |> List.map
                    (\done ->
                        let
                            { home, path, text, tree } =
                                done.source
                        in
                        { home = home
                        , path = path
                        , text = text
                        , tree = tree
                        , errors = done.errors
                        , dependency = done.dependency
                        , origins = done.originsByKey
                        , mentions = done.mentions
                        , resolved = Maybe.map .resolved done.examined
                        , typed = Maybe.map .typed done.examined
                        , context = Maybe.map .context done.examined
                        , targets = done.targets
                        }
                    )
                |> List.sortBy (\page -> ( page.home.package, page.home.name ))
    in
    { pages = pages
    , interfaces = found.done |> Dict.values |> List.filterMap offered
    , errors = errorsOf (Dict.values found.done)
    }


check : Settings -> Catalog -> List Written -> Outcome
check settings catalog written =
    let
        done =
            run Everything False settings catalog written |> .done |> Dict.values
    in
    { errors = errorsOf done, interfaces = done |> List.filterMap offered }


{-| Only the errors. Most programs use a small part of the libraries, and the rest is left alone.
-}
mistakes : Settings -> Catalog -> List Written -> List Diagnostic
mistakes settings catalog written =
    run Reached False settings catalog written |> .done |> Dict.values |> errorsOf


errorsOf : List Done -> List Diagnostic
errorsOf done =
    case done |> List.concatMap .errors of
        [] ->
            done |> List.concatMap .unwritten |> Reports.arrange

        found ->
            Reports.arrange found


{-| Every module as core, those of the libraries included, or the errors. The other list has what the compiler finds
wrong with itself.

`more` gives one more module of the project, which can only be written when the others are known, or a reason to go no
further. None of the others can use it, so they are not checked again.

-}
cores :
    Extent
    -> Settings
    -> Catalog
    -> List Written
    -> (List Core.Module -> Result String (Maybe Written))
    -> Result ( List Diagnostic, List String ) (List Core.Module)
cores extent settings catalog written more =
    let
        found =
            run extent True settings catalog written

        next modules =
            case more modules of
                Ok (Just one) ->
                    withOne one found |> coresOf

                Ok Nothing ->
                    Ok modules

                Err reason ->
                    Err ( [], [ reason ] )
    in
    Dict.values found.done |> coresOf |> Result.andThen next


coresOf : List Done -> Result ( List Diagnostic, List String ) (List Core.Module)
coresOf done =
    let
        add result ( made, faults ) =
            case result of
                Ok core ->
                    ( core :: made, faults )

                Err found ->
                    ( made, found ++ faults )

        ( modules, problems ) =
            done |> List.filterMap .core |> List.foldr add ( [], [] )

        errors =
            errorsOf done
    in
    if List.isEmpty errors && List.isEmpty problems then
        Ok modules

    else
        Err ( errors, problems )


withOne : Written -> Run -> List Done
withOne written { plan, views, done } =
    let
        source =
            ownSource plan.settings written

        key =
            keyOf source.home

        extended =
            { plan | modules = Dict.insert key (moduleOf plan.catalog views source) plan.modules }
    in
    group extended done [ key ] |> List.foldl (\( name, one ) -> Dict.insert name one) done |> Dict.values


{-| Which modules to check: all, or the project's own and whatever those import, directly or not. What lists the items
of an array or a dictionary is one of those too when core is needed: two of them are compared with it.
-}
type Extent
    = Everything
    | Reached


{-| What a check knew and what came of it. `views` has the modules that each package can import.
-}
type alias Run =
    { extent : Extent
    , listing : List Key
    , plan : Plan
    , sources : Dict Key Source

    -- The project's own as they were written, before anything was added for `deriving`.
    , plain : Dict Key Source
    , views : Dict String (Dict (List String) (List ModuleId))
    , done : Dict Key Done
    }


ownSource : Settings -> Written -> Source
ownSource settings { name, path, text } =
    { home = { package = "app", name = name }
    , path = path
    , text = text
    , tree =
        if settings.isLibrary then
            Parsing.parse text

        else
            Parsing.parseApplication text
    , derived = []
    }


moduleOf : Catalog -> Dict String (Dict (List String) (List ModuleId)) -> Source -> Module
moduleOf catalog views source =
    let
        seen =
            Dict.get (viewOf source.home) views |> Maybe.withDefault Dict.empty
    in
    { source = source, visible = seen, edges = edgesOf catalog seen source }


{-| What the compiler writes itself for a project may import from every package, listed or not.
-}
viewOf : ModuleId -> String
viewOf { package, name } =
    if List.head name == Just "Generated" then
        "generated"

    else
        package


run : Extent -> Bool -> Settings -> Catalog -> List Written -> Run
run extent needsCore settings catalog =
    runFrom (listingOf needsCore catalog) extent needsCore settings catalog


runFrom : List Key -> Extent -> Bool -> Settings -> Catalog -> List Written -> Run
runFrom listing extent needsCore settings catalog written =
    let
        libraries =
            Dict.values catalog.packages
                |> List.concatMap (.sources >> Dict.values)
                |> List.map (\source -> ( keyOf source.home, source ))
                |> Dict.fromList

        plain =
            written
                |> List.map (ownSource settings)
                |> List.map (\source -> ( keyOf source.home, source ))
                |> Dict.fromList

        views =
            viewsOf settings catalog (Dict.union plain libraries)

        sources =
            derive settings catalog views (Dict.union plain libraries)

        modules =
            modulesIn extent
                listing
                (\key -> Dict.get key sources |> Maybe.map (moduleOf catalog views))
                sources

        plan =
            { settings = settings, catalog = catalog, modules = modules, needsCore = needsCore }

        wave groups before =
            groups |> List.concatMap (group plan before) |> List.foldl (\( key, done ) -> Dict.insert key done) before
    in
    { extent = extent
    , listing = listing
    , plan = plan
    , sources = sources
    , plain = plain
    , views = views
    , done = groupsOf plan |> wavesOf plan |> List.foldl wave Dict.empty
    }


{-| What libraries write for the types of the project, by module.
-}
derived :
    Settings
    -> Catalog
    -> List Written
    -> List ( List String, { typeName : String, library : String, code : String } )
derived settings catalog written =
    reached settings catalog written
        |> .sources
        |> Dict.values
        |> List.concatMap (\source -> Deriving.codeOf source |> List.map (Tuple.pair source.home.name))


{-| Adds to each of the project's own modules what the libraries in its lines `deriving` write. Only those libraries
are made ready to run for it, and nothing at all when there is no such line.
-}
derive : Settings -> Catalog -> Dict String (Dict (List String) (List ModuleId)) -> Dict Key Source -> Dict Key Source
derive settings catalog views sources =
    let
        asked =
            sources
                |> Dict.filter (\( package, _ ) _ -> package == "app")
                |> Dict.map (\_ source -> Deriving.requests source.text source.tree)
                |> Dict.filter (\_ found -> not (List.isEmpty found))
    in
    if Dict.isEmpty asked then
        sources

    else
        deriveAsked settings catalog views sources asked


deriveAsked :
    Settings
    -> Catalog
    -> Dict String (Dict (List String) (List ModuleId))
    -> Dict Key Source
    -> Dict Key (List Deriving.Request)
    -> Dict Key Source
deriveAsked settings catalog views sources asked =
    let
        homeOf library =
            Dict.get "app" views
                |> Maybe.andThen (Dict.get library)
                |> Maybe.andThen List.head

        homes =
            Dict.values asked |> List.concat |> List.filterMap (.library >> homeOf)

        plan =
            { settings = settings
            , catalog = catalog
            , modules =
                List.map keyOf homes
                    ++ listingOf True catalog
                    |> ledTo (\key -> Dict.get key sources |> Maybe.map (moduleOf catalog views)) Dict.empty
            , needsCore = True
            }

        found =
            wavesOf plan (groupsOf plan)
                |> List.foldl
                    (\groups before ->
                        groups
                            |> List.concatMap (group plan before)
                            |> List.foldl (\( key, done ) -> Dict.insert key done) before
                    )
                    Dict.empty

        program =
            Dict.values found |> List.filterMap (.core >> Maybe.andThen Result.toMaybe) |> Evaluator.program

        isRight home =
            Dict.get (keyOf home) found |> Maybe.map (.errors >> List.isEmpty) |> Maybe.withDefault False

        answer request =
            case homeOf request.library of
                Just home ->
                    if isRight home then
                        Deriving.answered program home request

                    else
                        Err
                            (("mistakes in the module " ++ String.join "." request.library)
                                ++ "\nCorrect those first. They are told there."
                            )

                Nothing ->
                    Err
                        (("no module " ++ String.join "." request.library)
                            ++ "\nCorrect the name, or add the package that has it with `dotelm install`."
                        )

        extended key wanted all =
            Dict.update key
                (Maybe.map
                    (\source -> wanted |> List.foldl (\request -> Deriving.added request (answer request)) source)
                )
                all
    in
    asked |> Dict.foldl extended sources


viewsOf : Settings -> Catalog -> Dict Key Source -> Dict String (Dict (List String) (List ModuleId))
viewsOf settings catalog sources =
    Set.fromList ("app" :: Dict.keys catalog.packages)
        |> Set.toList
        |> List.map (\package -> ( package, visibleTo settings.listed catalog sources package ))
        |> (::) ( "generated", visibleTo Nothing catalog sources "app" )
        |> Dict.fromList


{-| What a program with core needs beside what it reaches.
-}
listingOf : Bool -> Catalog -> List Key
listingOf needsCore catalog =
    if needsCore then
        Dict.values catalog.contents |> List.map (.home >> keyOf)

    else
        []


{-| The modules to check. `listing` counts as reached too.
-}
modulesIn : Extent -> List Key -> (Key -> Maybe Module) -> Dict Key Source -> Dict Key Module
modulesIn extent listing find sources =
    case extent of
        Everything ->
            Dict.keys sources
                |> List.filterMap (\key -> find key |> Maybe.map (Tuple.pair key))
                |> Dict.fromList

        Reached ->
            reachedFrom listing find sources


{-| The project's own modules, those in the listing, and all that they lead to.
-}
reachedFrom : List Key -> (Key -> Maybe Module) -> Dict Key Source -> Dict Key Module
reachedFrom listing find sources =
    sources
        |> Dict.keys
        |> List.filter (\( package, _ ) -> package == "app")
        |> List.append listing
        |> ledTo find Dict.empty


{-| What `run` gives for the project after these files were written anew and those with these names were deleted. A
module is only checked again when it changed, or when what a module that it imports offers did. The check is of the same
kind as the one before.
-}
runAgain : List (List String) -> List Written -> Run -> Run
runAgain deleted written before =
    let
        { settings, catalog } =
            before.plan

        rewritten =
            written
                |> List.map (ownSource settings)
                |> List.map (\source -> ( keyOf source.home, source ))
                |> Dict.fromList

        without all =
            deleted |> List.foldl (\name -> Dict.remove ( "app", name )) all

        plain =
            without before.plain |> Dict.union rewritten

        undone =
            without before.sources |> Dict.union plain

        -- What an import means depends on which modules there are, and not on what is in them.
        isSameSet =
            List.isEmpty deleted && Dict.size undone == Dict.size before.sources

        views =
            if isSameSet then
                before.views

            else
                viewsOf settings catalog undone

        sources =
            derive settings catalog views undone

        -- What a library writes can be something else now, though the module is as it was.
        isSame key =
            not (Dict.member key rewritten)
                && (case ( Dict.get key sources, Dict.get key before.sources ) of
                        ( Just now, Just old ) ->
                            (List.isEmpty now.derived && List.isEmpty old.derived)
                                || (now.derived == old.derived && now.text == old.text)

                        _ ->
                            False
                   )

        find key =
            case ( isSameSet && isSame key, Dict.get key before.plan.modules ) of
                ( True, Just item ) ->
                    Just item

                _ ->
                    Dict.get key sources |> Maybe.map (moduleOf catalog views)

        modules =
            modulesIn before.extent before.listing find sources

        plan =
            { settings = settings, catalog = catalog, modules = modules, needsCore = before.plan.needsCore }

        isKept key =
            isSameSet && isSame key
    in
    { extent = before.extent
    , listing = before.listing
    , plan = plan
    , sources = sources
    , plain = plain
    , views = views
    , done =
        groupsOf plan
            |> wavesOf plan
            |> List.foldl (waveAgain plan isKept before.done)
                { done = Dict.empty, offers = Set.empty, places = Set.empty }
            |> .done
    }


{-| What is done so far. `offers` has the modules that offer something else than before, and `places` those that say of
something that it is declared elsewhere.
-}
type alias Again =
    { done : Dict Key Done, offers : Set Key, places : Set Key }


waveAgain : Plan -> (Key -> Bool) -> Dict Key Done -> List (List Key) -> Again -> Again
waveAgain plan isKept earlier groups now =
    let
        sameAs key item one =
            if List.any (\home -> Set.member home now.offers) item.edges.targets then
                Nothing

            else if List.any (\home -> Set.member home now.places) item.edges.targets then
                -- Only errors tell where something else is declared.
                if List.isEmpty one.errors then
                    Just { one | examined = one.examined |> Maybe.map (withPlaces item) }

                else
                    Nothing

            else
                Just one

        withPlaces item examined =
            let
                context =
                    examined.context

                origins =
                    context.origins
                        |> Dict.map (\key old -> Dict.get key now.done |> Maybe.map .origins |> Maybe.withDefault old)
            in
            { examined | context = { context | origins = origins } }

        reused members =
            case members of
                [ key ] ->
                    if isKept key then
                        Maybe.map2 (sameAs key) (Dict.get key plan.modules) (Dict.get key earlier)
                            |> Maybe.andThen identity
                            |> Maybe.map (Tuple.pair key)

                    else
                        Nothing

                -- Those that import one another have an error, and are looked at again.
                _ ->
                    Nothing

        sorted members ( old, new ) =
            case reused members of
                Just one ->
                    ( one :: old, new )

                Nothing ->
                    ( old, members :: new )

        ( kept, wanted ) =
            groups |> List.foldl sorted ( [], [] )

        checked =
            wanted |> List.concatMap (group plan now.done)

        differs part ( key, done ) =
            Maybe.map part (Dict.get key earlier) /= Just (part done)

        changed part =
            checked |> List.filter (differs part) |> List.map Tuple.first |> Set.fromList
    in
    { done = (kept ++ checked) |> List.foldl (\( key, done ) -> Dict.insert key done) now.done
    , offers = changed .dependency |> Set.union now.offers
    , places = changed .origins |> Set.union now.places
    }


{-| The modules with these keys and all that they import, added to those that were found before.
-}
ledTo : (Key -> Maybe Module) -> Dict Key Module -> List Key -> Dict Key Module
ledTo find found keys =
    case keys of
        [] ->
            found

        key :: others ->
            if Dict.member key found then
                ledTo find found others

            else
                case find key of
                    Just item ->
                        ledTo find (Dict.insert key item found) (item.edges.targets ++ others)

                    Nothing ->
                        ledTo find found others


{-| Modules that import one another go together, after everything that they import.
-}
groupsOf : Plan -> List (List Key)
groupsOf { modules } =
    let
        keys =
            Dict.keys modules

        numbers =
            keys |> List.indexedMap (\index key -> ( key, index )) |> Dict.fromList

        byNumber =
            Array.fromList keys

        numbersOf one =
            one.edges.targets |> List.filterMap (\key -> Dict.get key numbers)
    in
    Dict.values modules
        |> List.map numbersOf
        |> Graph.components
        |> List.map (List.filterMap (\index -> Array.get index byNumber))


{-| The groups of a wave need nothing of each other, so they can be checked at the same time. Whatever they import is in
an earlier wave.
-}
wavesOf : Plan -> List (List Key) -> List (List (List Key))
wavesOf { modules } groups =
    let
        targets key =
            Dict.get key modules |> Maybe.map (.edges >> .targets) |> Maybe.withDefault []

        place members ( numbers, waves ) =
            let
                number =
                    members
                        |> List.concatMap targets
                        |> List.filterMap (\key -> Dict.get key numbers)
                        |> List.foldl (\before -> max (before + 1)) 0
            in
            ( members |> List.foldl (\key -> Dict.insert key number) numbers
            , Dict.update number (Maybe.withDefault [] >> (::) members >> Just) waves
            )
    in
    groups |> List.foldl place ( Dict.empty, Dict.empty ) |> Tuple.second |> Dict.values |> List.map List.reverse


offered : Done -> Maybe Interface
offered done =
    case done.dependency of
        Ready contract ->
            Just contract

        Blocked _ _ _ ->
            Nothing



-- WHAT DEPENDS ON WHAT


{-| A module with the modules it may import, by name, and those it does import. Several can have one name.
-}
type alias Module =
    { source : Source, visible : Dict (List String) (List ModuleId), edges : Edges }


type alias Edges =
    { targets : List Key, errors : List Diagnostic }


visibleTo : Maybe (List String) -> Catalog -> Dict Key Source -> String -> Dict (List String) (List ModuleId)
visibleTo listed catalog sources package =
    let
        exposedBy id =
            Dict.get id catalog.packages
                |> Maybe.map .exposed
                |> Maybe.withDefault []
                |> List.map (\name -> { package = id, name = name })

        own =
            sources |> Dict.values |> List.map .home |> List.filter (\home -> home.package == package)

        others =
            case Dict.get package catalog.packages of
                Just found ->
                    found.needs

                Nothing ->
                    Dict.keys catalog.packages |> List.filter (isListed listed)

        add home =
            Dict.update home.name (Maybe.withDefault [] >> (::) home >> Just)
    in
    own
        ++ List.concatMap exposedBy others
        ++ borrowed catalog package
        |> List.foldr add Dict.empty
        |> Dict.map (\_ -> nearest catalog package)


isListed : Maybe (List String) -> String -> Bool
isListed listed id =
    listed |> Maybe.map (List.member (nameOfPackage id)) |> Maybe.withDefault True


{-| Without its version.
-}
nameOfPackage : String -> String
nameOfPackage id =
    id |> String.split "@" |> List.head |> Maybe.withDefault id


{-| Of modules with one name, a library's or project's own goes before those of other libraries, and those before the
ones that come with the tool. Every module imports some of elm/core, so there a second one is a mistake.
-}
nearest : Catalog -> String -> List ModuleId -> List ModuleId
nearest catalog package several =
    let
        comesWithTool id =
            [ "elm/", "elm-explorations/", "dotelm/" ] |> List.any (\start -> String.startsWith start id.package)

        distance id =
            if id.package == package then
                0

            else if comesWithTool id then
                2

            else
                1

        closest =
            several |> List.map distance |> List.minimum
    in
    if several |> List.any (\id -> id.package == catalog.profile.language.int.home.package) then
        several

    else
        several |> List.filter (\id -> Just (distance id) == closest)


{-| A library that comes with the tool and is made of a module that elm/core keeps to itself.
-}
borrowed : Catalog -> String -> List ModuleId
borrowed catalog package =
    if String.startsWith "dotelm/flat-array@" package then
        [ { package = catalog.profile.language.int.home.package, name = [ "Elm", "JsArray" ] } ]

    else
        []


isCore : Catalog -> Source -> Bool
isCore catalog source =
    source.home.package == catalog.profile.language.int.home.package


{-| What a module imports without saying so. Nobody wrote these, so what is wrong with one is told at the name of the
module.
-}
defaultsOf : Catalog -> Source -> List Import
defaultsOf catalog source =
    let
        at range (Import (At _ parts) alias items) =
            Import (At range parts) alias items
    in
    case ( isCore catalog source, source.tree.header ) of
        ( True, _ ) ->
            []

        ( False, Just (At _ (Header _ (At range _) _)) ) ->
            catalog.profile.defaults |> List.map (at range)

        ( False, Nothing ) ->
            catalog.profile.defaults


edgesOf : Catalog -> Dict (List String) (List ModuleId) -> Source -> Edges
edgesOf catalog seen source =
    let
        nameOf (Import name _ _) =
            name

        written =
            source.tree.imports |> List.map (\(At _ item) -> nameOf item)

        one ((At _ parts) as name) ( found, reports ) =
            if List.take 2 parts == [ "Elm", "Kernel" ] then
                ( found, reports )

            else
                case target catalog source.home seen name of
                    Ok home ->
                        ( keyOf home :: found, reports )

                    Err wrong ->
                        ( found, reports |> wrong )

        -- They are all of elm/core, so when that is not listed the first says it for the others.
        untilWrong name ( found, wrongs ) =
            if List.isEmpty wrongs then
                case target catalog source.home seen name of
                    Ok home ->
                        ( keyOf home :: found, [] )

                    Err wrong ->
                        ( found, [ wrong ] )

            else
                ( found, wrongs )

        ( targets, problems ) =
            case source.tree.header of
                Nothing ->
                    ( [], Reports.empty source.path )

                Just _ ->
                    let
                        ( known, wrongs ) =
                            defaultsOf catalog source |> List.map nameOf |> List.foldl untilWrong ( [], [] )
                    in
                    written
                        |> List.foldl one ( known, List.foldl (<|) (Reports.empty source.path) wrongs )
    in
    { targets = List.reverse targets, errors = Reports.arranged problems }


{-| The module that an import means, or the error to report.
-}
target :
    Catalog
    -> ModuleId
    -> Dict (List String) (List ModuleId)
    -> QualifiedName
    -> Result (Reports.Reports -> Reports.Reports) ModuleId
target catalog from seen (At range parts) =
    let
        packages =
            Dict.values catalog.packages

        wrong code expected found =
            Err (Reports.report code range expected found [] >> Tuple.second)

        missing kind =
            Err
                (Reports.report "R001" range "visible module" (kind ++ " module '" ++ dotted parts ++ "'") []
                    >> Tuple.second
                    >> Reports.advise (Suggestions.forModule parts (Dict.keys seen))
                )

        -- All that a package exposes to a project is seen, unless the project does not list it.
        unlisted =
            if Dict.member from.package catalog.packages then
                Nothing

            else
                Dict.toList catalog.packages
                    |> List.filter (Tuple.second >> .exposed >> List.member parts)
                    |> List.head
                    |> Maybe.map (Tuple.first >> nameOfPackage)
    in
    case ( packages |> List.filterMap (.unavailable >> Dict.get parts), Dict.get parts seen ) of
        ( needed :: _, _ ) ->
            wrong "R001"
                "a module whose dependencies are bundled"
                ("module '"
                    ++ dotted parts
                    ++ "' requires "
                    ++ String.join " and " needed
                    ++ ", which are not bundled"
                )

        ( [], Just [ home ] ) ->
            Ok home

        ( [], Just homes ) ->
            wrong "R003"
                "one module with this name"
                ("'" ++ dotted parts ++ "' in " ++ (homes |> List.map .package |> List.sort |> String.join ", "))

        ( [], Nothing ) ->
            case unlisted of
                Just package ->
                    Err
                        (Reports.report "R001"
                            range
                            "a module of a package that elm.json lists"
                            ("module '" ++ dotted parts ++ "' of " ++ package)
                            []
                            >> Tuple.second
                            >> Reports.advise (Suggestions.toInstall package)
                        )

                Nothing ->
                    if packages |> List.any (.sources >> Dict.member parts) then
                        missing "unexposed"

                    else
                        missing "unknown"



-- CHECKING


type alias Plan =
    { settings : Settings, catalog : Catalog, modules : Dict Key Module, needsCore : Bool }


{-| Checks modules that import one another, or a single one. What else they import is done.
-}
group : Plan -> Dict Key Done -> List Key -> List ( Key, Done )
group plan before members =
    let
        cycle =
            cycleOf plan members

        imported key =
            case ( cycle, List.member key members ) of
                ( Just error, True ) ->
                    Dict.get key plan.modules
                        |> Maybe.map
                            (\item ->
                                ( key
                                , stopped item.source
                                    (List.map idOfKey item.edges.targets)
                                    (blocked key Nothing [ error.id ])
                                    []
                                )
                            )

                _ ->
                    Dict.get key before |> Maybe.map (Tuple.pair key)

        one key item =
            ( key
            , checkOne plan before (item.edges.targets |> List.filterMap imported |> Dict.fromList) cycle item
            )
    in
    members |> List.filterMap (\key -> Dict.get key plan.modules |> Maybe.map (one key))


stopped : Source -> List ModuleId -> Dependency -> List Diagnostic -> Done
stopped source targets dependency errors =
    { dependency = dependency
    , origins = Dict.empty
    , errors = errors
    , unwritten = []
    , core = Nothing
    , source = source
    , mentions = []
    , originsByKey = []
    , examined = Nothing
    , targets = targets
    }


blocked : Key -> Maybe Surface -> List String -> Dependency
blocked ( package, name ) =
    Blocked { package = package, name = name }


{-| `before` has every module that is done, and `imported` those that this one imports.
-}
checkOne : Plan -> Dict Key Done -> Dict Key Done -> Maybe Diagnostic -> Module -> Done
checkOne plan before imported cycle item =
    let
        { home, path, tree } =
            item.source

        syntax =
            syntaxErrors item.source

        underived =
            item.source.derived
                |> List.filterMap
                    (\written ->
                        Deriving.reasonOf written
                            |> Maybe.map
                                (\{ found, hint } ->
                                    let
                                        expected =
                                            "a type that " ++ written.library ++ " can write code for"

                                        error =
                                            create "D001" path written.range expected found []
                                    in
                                    { error | hint = hint }
                                )
                    )

        misplaced =
            case tree.header of
                Just (At _ (Header _ (At range name) _)) ->
                    if name == home.name then
                        []

                    else
                        [ create "G003" path range ("module " ++ dotted home.name) ("module " ++ dotted name) [] ]

                Nothing ->
                    []

        -- Every member has the error, so that none counts as checked. It is shown once.
        here =
            cycle |> Maybe.map List.singleton |> Maybe.withDefault []

        importedPage other =
            Dict.get (keyOf other) imported
                |> Maybe.andThen
                    (\done -> done.examined |> Maybe.map (\examined -> pageOf done.source examined.resolved))

        context =
            contextOf plan imported item (syntax ++ item.edges.errors ++ misplaced ++ underived ++ here) syntax
    in
    case Resolve.resolve context tree of
        Nothing ->
            stopped item.source
                (List.map idOfKey item.edges.targets)
                (blocked (keyOf home) Nothing (List.map .id syntax))
                syntax

        Just resolved ->
            let
                found =
                    Checking.check context resolved
            in
            { dependency = found.dependency
            , origins = valuesOf resolved
            , errors =
                found.errors
                    |> GapRules.told importedPage (pageOf item.source resolved)
                    |> Deriving.told item.source
            , unwritten = found.unwritten |> Deriving.told item.source
            , core =
                if plan.needsCore then
                    coreOf plan before item.source context found

                else
                    Nothing
            , source = item.source
            , mentions = resolved.mentions
            , originsByKey = resolved.origins
            , examined = Just { resolved = resolved, typed = found.typed, context = context }
            , targets = List.map idOfKey item.edges.targets
            }


pageOf : Source -> ResolvedModule -> GapRules.Page
pageOf { path, text, tree } resolved =
    { path = path, text = text, declarations = tree.declarations, resolved = resolved }


coreOf : Plan -> Dict Key Done -> Source -> Context -> Checking.Result -> Maybe (Result (List String) Core.Module)
coreOf plan before source context found =
    let
        lowered contract =
            Lower.lower
                { home = source.home
                , text = source.text
                , language = context.language
                , meanings = plan.catalog.meanings
                , interfaces = before |> Dict.toList |> List.filterMap interfaceOf |> Dict.fromList
                , types = found.resolved.types
                , typed = found.typed
                , contract = contract
                }

        interfaceOf ( key, done ) =
            offered done |> Maybe.map (Tuple.pair key)
    in
    offered
        { dependency = found.dependency
        , origins = Dict.empty
        , errors = []
        , unwritten = []
        , core = Nothing
        , source = source
        , mentions = []
        , originsByKey = []
        , examined = Nothing
        , targets = []
        }
        |> Maybe.map (lowered >> Result.map (Deriving.placed source.derived))


create : String -> String -> Range -> String -> String -> List Related -> Diagnostic
create code path range expected found related =
    let
        ( id, _ ) =
            Reports.empty path |> Reports.report code range expected found related
    in
    { id = id
    , code = code
    , path = path
    , range = range
    , expected = expected
    , found = found
    , hint = Codes.hint code
    , related = related
    }


{-| What the parser found, in its own words.
-}
syntaxErrors : Source -> List Diagnostic
syntaxErrors { path, tree } =
    let
        one { problem, range } reports =
            reports
                |> Reports.report "P001" range problem.expected problem.found []
                |> Tuple.second
                |> Reports.advise problem.hint
    in
    tree.errors |> List.foldl one (Reports.empty path) |> .errors |> List.reverse


valuesOf : ResolvedModule -> Dict String Related
valuesOf resolved =
    let
        value ( key, place ) =
            case key of
                ValueKey { name } ->
                    Just ( name, place )

                _ ->
                    Nothing
    in
    resolved.origins |> List.filterMap value |> Dict.fromList


contextOf : Plan -> Dict Key Done -> Module -> List Diagnostic -> List Diagnostic -> Context
contextOf { settings, catalog } imported { source, visible, edges } problems syntax =
    let
        library =
            Dict.get source.home.package catalog.packages

        isPinned =
            library |> Maybe.map .isPinned |> Maybe.withDefault False

        ids =
            syntax |> List.map .id |> Array.fromList

        damage part =
            ( part, Array.get part.errorIndex ids |> Maybe.map List.singleton |> Maybe.withDefault [] )

        only ( name, homes ) =
            case homes of
                [ home ] ->
                    Just ( name, home )

                _ ->
                    Nothing

        { language, headers, defaults, portRules, portPayload } =
            catalog.profile
    in
    { home = source.home
    , path = source.path
    , problems = problems
    , damage = List.map damage source.tree.damage
    , visible = visible |> Dict.toList |> List.filterMap only |> Dict.fromList
    , dependencies = imported |> Dict.map (\_ done -> done.dependency)
    , origins = imported |> Dict.map (\_ done -> done.origins)
    , defaults = defaultsOf catalog source
    , language = language
    , headers = headers
    , hidden =
        library
            |> Maybe.andThen
                (\{ exposed, bound } ->
                    if List.member source.home.name exposed then
                        Just (bound |> List.map (Tuple.pair source.home.package) |> Set.fromList)

                    else
                        Nothing
                )
            |> Maybe.withDefault Set.empty
    , primitives =
        if isCore catalog source then
            headers |> Dict.values |> List.map (\info -> ( info.name.name, info )) |> Dict.fromList

        else
            Dict.empty
    , added = library |> Maybe.andThen (.added >> Dict.get source.home.name) |> Maybe.withDefault Dict.empty
    , kernelViews = library |> Maybe.andThen (.views >> Dict.get source.home.name) |> Maybe.withDefault Dict.empty
    , allowOperators = isPinned
    , allowKernel = isPinned
    , allowPorts = library == Nothing
    , allowForeign = not isPinned && (library /= Nothing || settings.isLibrary)
    , lastCounts = library /= Nothing || settings.lastCounts
    , asksLines =
        settings.asksLines
            && (library == Nothing)
            && not isPinned
            && (List.head source.home.name /= Just "Generated")
    , portRules = portRules
    , portPayload = portPayload
    }



-- MODULES THAT IMPORT ONE ANOTHER


{-| One error for each group of modules that import one another, at the first module's import.
-}
cycleOf : Plan -> List Key -> Maybe Diagnostic
cycleOf plan members =
    let
        items =
            members |> List.filterMap (\key -> Dict.get key plan.modules)

        numbers =
            members |> List.indexedMap (\index key -> ( key, index )) |> Dict.fromList

        targets =
            items |> List.map (\item -> item.edges.targets |> List.filterMap (\key -> Dict.get key numbers))

        byNumber =
            Array.fromList items

        pairs numbered =
            List.map2 Tuple.pair numbered (List.drop 1 numbered)
                |> List.filterMap
                    (\( from, to ) -> Maybe.map2 Tuple.pair (Array.get from byNumber) (Array.get to byNumber))
    in
    if List.length members == 1 && targets == [ [] ] then
        Nothing

    else
        case Graph.shortestCycle 0 targets |> Maybe.map pairs of
            Just ((( start, next ) :: rest) as all) ->
                create "G001"
                    start.source.path
                    (siteOf start next)
                    "acyclic module imports"
                    (start
                        :: List.map Tuple.second all
                        |> List.map (.source >> .home >> .name >> dotted)
                        |> String.join " -> "
                    )
                    (rest
                        |> List.map
                            (\( from, to ) ->
                                { path = from.source.path
                                , range = siteOf from to
                                , message = "Cycle continues here."
                                , origin = Nothing
                                }
                            )
                    )
                    |> Just

            _ ->
                Nothing


{-| Where a module imports another one, or its name when it does so without saying.
-}
siteOf : Module -> Module -> Range
siteOf from to =
    let
        site (At _ (Import (At range name) _ _)) =
            if name == to.source.home.name then
                Just range

            else
                Nothing
    in
    case ( from.source.tree.imports |> List.filterMap site, from.source.tree.header ) of
        ( range :: _, _ ) ->
            range

        ( [], Just (At _ (Header _ (At range _) _)) ) ->
            range

        ( [], Nothing ) ->
            Reports.nowhere
