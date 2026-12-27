module Uses exposing (about, answer, find, make, text, typeOf, unguarded, way)

{-| Who uses what: the direct users of a function, what a change to it can reach, the effects it can get to, and
the rules and tests that reach it.
-}

import Array
import Checked exposing (GlobalName, ModuleId, Type(..), TypeName)
import Core exposing (Definition, Expr(..), Module)
import Dict exposing (Dict)
import Editor.Json exposing (encodeArray, encodeFields, encodeString)
import Proof.Contracts as Contracts
import Proof.Inputs as Inputs
import Proof.Model as Model
import Proof.Rules as Rules
import Provided exposing (Provided)
import Set exposing (Set)
import Syntax exposing (Range(..))
import TypeText
import Types


{-| A function by its package, module name and own name.
-}
type alias Key =
    ( String, List String, String )


type alias Guard =
    { name : String, reaches : Set Key }


type alias Effect =
    { name : String, isService : Bool, function : String, owner : String }


type alias Program =
    { modules : Dict ( String, List String ) Module
    , paths : Dict ( String, List String ) String
    , definitions : Dict Key Definition
    , allDefinitions : List Definition
    , directUses : Dict Key (List Key)
    , callers : Dict Key (List Key)
    , rules : List Guard
    , tests : List Guard
    , provided : Provided
    }


type alias Answer =
    { key : Key
    , path : String
    , line : Int
    , typeText : String
    , uses : List Key
    , usedBy : List Key
    , affects : List Key
    , effects : List Effect
    , rules : List String
    , tests : List String
    }


type alias Walked =
    { names : List Key, views : List String }


moduleKey : ModuleId -> ( String, List String )
moduleKey home =
    ( home.package, home.name )


keyOf : GlobalName -> Key
keyOf name =
    ( name.home.package, name.home.name, name.name )


keyName : Key -> GlobalName
keyName ( package, moduleName, valueName ) =
    { home = { package = package, name = moduleName }, name = valueName }


keyText : Key -> String
keyText ( _, moduleName, valueName ) =
    String.join "." moduleName ++ "." ++ valueName


typeNameKey : TypeName -> Key
typeNameKey ( ( package, moduleName ), valueName ) =
    ( package, moduleName, valueName )


keyPackage : Key -> String
keyPackage ( package, _, _ ) =
    package


keyModuleName : Key -> List String
keyModuleName ( _, moduleName, _ ) =
    moduleName


modulePath : Dict ( String, List String ) String -> ModuleId -> String
modulePath paths home =
    Dict.get (moduleKey home) paths |> Maybe.withDefault ""


pathOfKey : Dict ( String, List String ) String -> Key -> String
pathOfKey paths ( package, moduleName, _ ) =
    Dict.get ( package, moduleName ) paths |> Maybe.withDefault ""


isGuardPath : String -> Bool
isGuardPath path =
    path
        |> String.replace "\\" "/"
        |> String.split "/"
        |> List.any (\part -> part == "checks" || part == "tests")


definitionsOf : Module -> List Definition
definitionsOf owner =
    owner.definitions |> List.concatMap Tuple.second


definitionType : Definition -> Type
definitionType definition =
    case definition.body of
        Expr kind _ _ ->
            kind


{-| The type of a definition, with its own variables named as a reader would.
-}
typeOf : Definition -> String
typeOf definition =
    TypeText.mono definition.quantified (definitionType definition)


{-| The name of a function as people write it.
-}
text : GlobalName -> String
text name =
    keyText (keyOf name)


{-| Every function and outside view that an expression names, called or not, each once in the order met.
-}
usedIn : Expr -> ( List Key, List String )
usedIn item =
    let
        walked =
            walk item { names = [], views = [] }
    in
    ( List.reverse walked.names, List.reverse walked.views )


walk : Expr -> Walked -> Walked
walk (Expr _ _ form) state =
    case form of
        Core.Global name _ ->
            let
                found =
                    keyOf name
            in
            if List.member found state.names then
                state

            else
                { state | names = found :: state.names }

        Core.External view _ ->
            if List.member view state.views then
                state

            else
                { state | views = view :: state.views }

        _ ->
            Core.children form |> List.foldl walk state


usesIn : Dict Key Definition -> Key -> List Key
usesIn definitions key =
    definitions
        |> Dict.get key
        |> Maybe.map (\definition -> usedIn definition.body |> Tuple.first)
        |> Maybe.withDefault []


callersOf : Dict Key Definition -> Dict Key (List Key)
callersOf definitions =
    Dict.toList definitions
        |> List.foldl
            (\( caller, definition ) found ->
                usedIn definition.body
                    |> Tuple.first
                    |> List.foldl
                        (\used known ->
                            Dict.update used
                                (\before -> Just (caller :: Maybe.withDefault [] before))
                                known
                        )
                        found
            )
            Dict.empty


walkClosure :
    Dict Key Definition
    -> (Key -> List Key)
    -> Set Key
    -> List Key
    -> Set Key
walkClosure definitions next seen waiting =
    case waiting of
        [] ->
            seen

        key :: rest ->
            if Set.member key seen || not (Dict.member key definitions) then
                walkClosure definitions next seen rest

            else
                let
                    fresh =
                        next key |> List.filter (\other -> Dict.member other definitions)
                in
                walkClosure definitions next (Set.insert key seen) (fresh ++ rest)


closure : Dict Key Definition -> (Key -> List Key) -> List Key -> List Key
closure definitions next roots =
    let
        start =
            List.filter (\root -> Dict.member root definitions) roots
    in
    walkClosure definitions next Set.empty start
        |> Set.toList
        |> List.filter (\key -> Dict.member key definitions)


reach : Dict Key Definition -> List Key -> List Key
reach definitions roots =
    closure definitions (usesIn definitions) roots


reaching : Program -> List Key -> List Key
reaching program roots =
    closure program.definitions
        (\key -> Dict.get key program.callers |> Maybe.withDefault [])
        roots


isOwn : Program -> Key -> Bool
isOwn program key =
    keyPackage key
        == "app"
        && not (isGuardPath (pathOfKey program.paths key))


isTestType : Type -> Bool
isTestType kind =
    case kind of
        Named name [] ->
            name.name == "Test" && name.home.name == [ "Test", "Internal" ]

        Variable _ ->
            False

        Named _ _ ->
            False

        Function _ _ ->
            False

        Unit ->
            False

        Tuple _ ->
            False

        Record _ _ ->
            False

        Poison _ ->
            False


hasContracts : Dict ( String, List String ) Module -> Bool
hasContracts modules =
    modules
        |> Dict.values
        |> List.any (\owner -> not (List.isEmpty owner.conditions))


rulesOf :
    Dict ( String, List String ) String
    -> Dict ( String, List String ) Module
    -> Dict Key Definition
    -> List Guard
rulesOf paths modules definitions =
    if hasContracts modules || Rules.hasRules modules then
        let
            contracts =
                Contracts.prepare modules
        in
        rulesFromPrepared paths definitions contracts

    else
        rulesFromModules paths modules definitions definitions Set.empty Set.empty


rulesFromPrepared :
    Dict ( String, List String ) String
    -> Dict Key Definition
    -> Contracts.Prepared
    -> List Guard
rulesFromPrepared paths originalDefinitions contracts =
    let
        rulesPrepared =
            Rules.prepareWith
                (\home -> isGuardPath (modulePath paths home))
                contracts.forced
                contracts.premises
                contracts.modules

        ignored =
            Set.union
                (Dict.keys contracts.consistency |> List.map typeNameKey |> Set.fromList)
                (Dict.keys rulesPrepared.consistency |> List.map typeNameKey |> Set.fromList)

        forced =
            Set.union
                (Set.toList contracts.forced |> List.map typeNameKey |> Set.fromList)
                (Set.toList rulesPrepared.forced |> List.map typeNameKey |> Set.fromList)

        allDefinitions =
            rulesPrepared.modules
                |> Dict.values
                |> List.concatMap definitionsOf
                |> List.map (\definition -> ( keyOf definition.name, definition ))
                |> Dict.fromList
    in
    rulesFromModules paths rulesPrepared.modules originalDefinitions allDefinitions forced ignored


rulesFromModules :
    Dict ( String, List String ) String
    -> Dict ( String, List String ) Module
    -> Dict Key Definition
    -> Dict Key Definition
    -> Set Key
    -> Set Key
    -> List Guard
rulesFromModules paths selectionModules originalDefinitions allDefinitions forced ignored =
    let
        ruleFor owner definition =
            let
                nameKey =
                    keyOf definition.name

                result =
                    Types.split (definitionType definition) |> Tuple.second

                chosen =
                    isGuardPath (modulePath paths owner.home)
                        || Set.member nameKey forced
            in
            if
                chosen
                    && Set.member definition.name.name owner.exports
                    && Model.typeKey result
                    == Model.typeKey Inputs.boolType
                    && not (Set.member nameKey ignored)
                    && not (String.endsWith "/$entry" definition.name.name)
            then
                let
                    ownKey =
                        ( keyPackage nameKey
                        , keyModuleName nameKey
                        , definition.name.name
                            |> String.split "/"
                            |> List.head
                            |> Maybe.withDefault definition.name.name
                        )

                    reached =
                        reach allDefinitions [ nameKey, ownKey ]
                            |> List.filter (\other -> Dict.member other originalDefinitions)
                in
                [ { name = keyText nameKey
                  , reaches = Set.remove nameKey (Set.fromList reached)
                  }
                ]

            else
                []
    in
    selectionModules
        |> Dict.toList
        |> List.concatMap
            (\( _, owner ) ->
                definitionsOf owner |> List.concatMap (ruleFor owner)
            )


testsOf :
    Dict ( String, List String ) String
    -> Dict ( String, List String ) Module
    -> Dict Key Definition
    -> List Guard
testsOf paths modules definitions =
    modules
        |> Dict.toList
        |> List.concatMap
            (\( _, owner ) ->
                if isGuardPath (modulePath paths owner.home) then
                    definitionsOf owner
                        |> List.filter
                            (\definition ->
                                Set.member definition.name.name owner.exports
                                    && isTestType (definitionType definition)
                            )

                else
                    []
            )
        |> List.map
            (\definition ->
                { name = text definition.name
                , reaches = Set.fromList (reach definitions [ keyOf definition.name ])
                }
            )


shortClassName : String -> String
shortClassName className =
    let
        afterDot =
            className
                |> String.split "."
                |> List.reverse
                |> List.head
                |> Maybe.withDefault className
    in
    afterDot
        |> String.split "/"
        |> List.reverse
        |> List.head
        |> Maybe.withDefault afterDot


functionOfView : String -> String
functionOfView view =
    view
        |> String.split " "
        |> List.reverse
        |> List.head
        |> Maybe.withDefault view


effectsForView : Program -> String -> String -> List Effect
effectsForView program view owner =
    case Dict.get view program.provided.outside.functions of
        Nothing ->
            []

        Just binding ->
            let
                function =
                    functionOfView view

                effects =
                    Dict.get view program.provided.effects
                        |> Maybe.withDefault []
                        |> List.map (\name -> { name = name, isService = False, function = function, owner = owner })

                services =
                    binding.needs
                        |> List.map
                            (\service ->
                                { name = shortClassName service
                                , isService = True
                                , function = function
                                , owner = owner
                                }
                            )
            in
            effects ++ services


ownersOfViews : Program -> Key -> Dict String String
ownersOfViews program key =
    let
        reached =
            reach program.definitions [ key ] |> Set.fromList
    in
    program.allDefinitions
        |> List.filter (\definition -> Set.member (keyOf definition.name) reached)
        |> List.foldl
            (\definition found ->
                usedIn definition.body
                    |> Tuple.second
                    |> List.foldl
                        (\view known ->
                            if Dict.member view known then
                                known

                            else
                                Dict.insert view (keyText (keyOf definition.name)) known
                        )
                        found
            )
            Dict.empty


effectsOf : Program -> Key -> List Effect
effectsOf program key =
    ownersOfViews program key
        |> Dict.toList
        |> List.concatMap (\( view, owner ) -> effectsForView program view owner)
        |> List.sortBy
            (\effect ->
                ( if effect.isService then
                    1

                  else
                    0
                , effect.name
                , effect.function
                )
            )


make : Provided -> Dict ( String, List String ) String -> List Module -> Program
make provided paths moduleList =
    let
        modules =
            moduleList
                |> List.map (\owner -> ( moduleKey owner.home, owner ))
                |> Dict.fromList

        orderedDefinitions =
            modules
                |> Dict.toList
                |> List.concatMap (\( _, owner ) -> definitionsOf owner)

        definitions =
            orderedDefinitions
                |> List.map (\definition -> ( keyOf definition.name, definition ))
                |> Dict.fromList
    in
    { modules = modules
    , paths = paths
    , definitions = definitions
    , allDefinitions = orderedDefinitions
    , directUses = definitions |> Dict.map (\_ definition -> usedIn definition.body |> Tuple.first)
    , callers = callersOf definitions
    , rules = rulesOf paths modules definitions
    , tests = testsOf paths modules definitions
    , provided = provided
    }


lineOfSite : Module -> Int -> Int
lineOfSite owner site =
    owner.sites
        |> Array.fromList
        |> Array.get site
        |> Maybe.map
            (\(Range _ line _ _ _ _) ->
                line
            )
        |> Maybe.withDefault 0


guards : Key -> List Guard -> List String
guards key items =
    items
        |> List.filter (\guard -> Set.member key guard.reaches)
        |> List.map .name
        |> List.sort


siteOf : Expr -> Int
siteOf (Expr _ site _) =
    site


aboutKey : Program -> Key -> Maybe Answer
aboutKey program key =
    case Dict.get key program.definitions of
        Nothing ->
            Nothing

        Just definition ->
            let
                owner =
                    Dict.get (moduleKey definition.name.home) program.modules

                line =
                    owner
                        |> Maybe.map (\home -> lineOfSite home (siteOf definition.body))
                        |> Maybe.withDefault 0

                used =
                    Dict.get key program.directUses |> Maybe.withDefault []

                usedBy =
                    Dict.get key program.callers
                        |> Maybe.withDefault []
                        |> List.sort

                affects =
                    reaching program [ key ]
                        |> List.filter (\other -> other /= key && isOwn program other)
            in
            Just
                { key = key
                , path = pathOfKey program.paths key
                , line = line
                , typeText = typeOf definition
                , uses = used
                , usedBy = usedBy
                , affects = affects
                , effects = effectsOf program key
                , rules = guards key program.rules
                , tests = guards key program.tests
                }


about : Program -> GlobalName -> Maybe Answer
about program name =
    aboutKey program (keyOf name)


find : Program -> String -> Maybe Key
find program fullName =
    program.definitions
        |> Dict.keys
        |> List.filter (\key -> keyPackage key == "app")
        |> List.filter (\key -> keyText key == fullName)
        |> List.head


unguarded : Program -> List GlobalName
unguarded program =
    let
        reached =
            program.rules
                ++ program.tests
                |> List.foldl (\guard found -> Set.union guard.reaches found) Set.empty
    in
    program.definitions
        |> Dict.keys
        |> List.filter (isOwn program)
        |> List.filter (\key -> not (Set.member key reached))
        |> List.map keyName


way : Program -> Key -> Key -> Maybe (List Key)
way program from target =
    searchWays program target (Set.singleton from) [ [ from ] ]


searchWays : Program -> Key -> Set Key -> List (List Key) -> Maybe (List Key)
searchWays program target seen waiting =
    case waiting of
        [] ->
            Nothing

        _ ->
            case List.filter (\path -> List.head path == Just target) waiting |> List.head of
                Just path ->
                    Just (List.reverse path)

                Nothing ->
                    let
                        ( nextSeen, nextWaiting ) =
                            List.foldl (expandPath program) ( seen, [] ) waiting
                    in
                    searchWays program target nextSeen nextWaiting


expandPath :
    Program
    -> List Key
    -> ( Set Key, List (List Key) )
    -> ( Set Key, List (List Key) )
expandPath program path ( seen, next ) =
    case List.head path of
        Nothing ->
            ( seen, next )

        Just head ->
            let
                fresh =
                    (Dict.get head program.directUses |> Maybe.withDefault [])
                        |> List.filter (\name -> not (Set.member name seen))
            in
            ( List.foldl Set.insert seen fresh
            , next ++ List.map (\name -> name :: path) fresh
            )


mostListed : Int
mostListed =
    40


listed : (item -> String) -> List item -> String
listed write items =
    encodeFields
        [ ( "count", String.fromInt (List.length items) )
        , ( "items", encodeArray (items |> List.take mostListed |> List.map write) )
        ]


keyJson : Key -> String
keyJson key =
    encodeString (keyText key)


effectJson : Effect -> String
effectJson effect =
    encodeFields
        [ ( "name", encodeString effect.name )
        , ( "kind"
          , encodeString
                (if effect.isService then
                    "service"

                 else
                    "effect"
                )
          )
        , ( "function", encodeString effect.function )
        , ( "usedBy", encodeString effect.owner )
        ]


typedJson : Program -> Key -> String
typedJson program used =
    let
        written =
            program.definitions
                |> Dict.get used
                |> Maybe.map typeOf
                |> Maybe.withDefault ""
    in
    encodeFields
        [ ( "name", keyJson used )
        , ( "type", encodeString written )
        ]


functionFields : Program -> Answer -> List ( String, String )
functionFields program found =
    [ ( "type", encodeString found.typeText )
    , ( "path", encodeString found.path )
    , ( "line", String.fromInt found.line )
    , ( "uses", listed (typedJson program) found.uses )
    , ( "usedBy", listed (typedJson program) found.usedBy )
    , ( "affects", listed keyJson found.affects )
    , ( "effects", listed effectJson found.effects )
    , ( "rules", listed encodeString found.rules )
    , ( "tests", listed encodeString found.tests )
    ]


functionJson : Program -> Answer -> String
functionJson program found =
    encodeFields (( "name", keyJson found.key ) :: functionFields program found)


unguardedJson : Program -> String
unguardedJson program =
    let
        names =
            program |> unguarded |> List.map keyOf
    in
    encodeFields [ ( "unguarded", listed keyJson names ) ]


answer :
    Provided
    -> Dict ( String, List String ) String
    -> Result String (List Module)
    -> List String
    -> Result String String
answer provided paths moduleResult names =
    case moduleResult of
        Err problem ->
            case names of
                first :: _ ->
                    Ok
                        (encodeFields
                            [ ( "name", encodeString first )
                            , ( "incomplete", encodeString problem )
                            ]
                        )

                [] ->
                    Err problem

        Ok moduleList ->
            make provided paths moduleList |> (\program -> answerNames program names)


answerNames : Program -> List String -> Result String String
answerNames program names =
    case names of
        [] ->
            Ok (unguardedJson program)

        [ full ] ->
            case find program full of
                Nothing ->
                    Err ("There is no function '" ++ full ++ "' in the project. Give it with its module.")

                Just key ->
                    case aboutKey program key of
                        Nothing ->
                            Err ("There is no function '" ++ full ++ "' in the project. Give it with its module.")

                        Just found ->
                            Ok (functionJson program found)

        [ first, second ] ->
            case find program second of
                Nothing ->
                    Err ("There is no function '" ++ second ++ "' in the project. Give it with its module.")

                Just target ->
                    case find program first of
                        Nothing ->
                            Err ("There is no function '" ++ first ++ "' in the project. Give it with its module.")

                        Just from ->
                            case way program from target of
                                Just path ->
                                    Ok (encodeFields [ ( "way", encodeArray (List.map keyJson path) ) ])

                                Nothing ->
                                    Ok (encodeFields [ ( "way", "null" ) ])

        _ ->
            Err "Give one function, or two for the way from the first to the second."
