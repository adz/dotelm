module Proof.NarrowedTests exposing (all)

{-| Which part of a program a change in it can matter to. In these programs `main` uses everything.
-}

import Checked exposing (GlobalName, Type(..), typeName)
import Core exposing (Constant(..), Definition, Expr(..), Form(..), Module)
import Dict
import Proof.Model exposing (Modules)
import Proof.Narrowed as Narrowed
import Set
import Syntax exposing (ConditionKind(..), Range(..))


all : List ( String, Bool )
all =
    [ ( "what the change does not reach is left out", othersGo )
    , ( "a function that can be compared stands for those that use it", nearestCounts )
    , ( "one that cannot be compared does not", nextOneCounts )
    , ( "a rule that uses the changed function stays", rulesStay )
    , ( "so does the caller of a function with a condition", callersOfConditionsStay )
    , ( "what makes values of a type for samples stays", makersStay )
    , ( "a rule can help to prove a promise", helpersStay )
    , ( "a change in the rule of a type matters to all", invariantsMatterToAll )
    , ( "libraries stay whole", librariesStay )
    ]


{-| `low` is used by `middle` and that by `main`, which also uses `other`.
-}
program : List ( String, List Definition )
program =
    [ ( "App"
      , [ define "App" "low" number []
        , define "App" "middle" number [ global "App" "low" ]
        , define "App" "other" number []
        , define "App" "main" number [ global "App" "middle", global "App" "other" ]
        ]
      )
    ]


othersGo : Bool
othersGo =
    keptOf (always True) program "low" == Just [ "low" ]


nearestCounts : Bool
nearestCounts =
    keptOf (.name >> .name >> (/=) "low") program "low" == Just [ "low", "middle" ]


nextOneCounts : Bool
nextOneCounts =
    keptOf (.name >> .name >> (==) "main") program "low" == Just [ "low", "main", "middle", "other" ]


rulesStay : Bool
rulesStay =
    keptOf (always True)
        (program
            ++ [ ( "Rules"
                 , [ define "Rules" "aboutMiddle" number [ global "App" "middle" ]
                   , define "Rules" "aboutOther" number [ global "App" "other" ]
                   ]
                 )
               ]
        )
        "low"
        == Just [ "aboutMiddle", "low", "middle" ]


callersOfConditionsStay : Bool
callersOfConditionsStay =
    let
        guarded =
            modulesOf program |> Dict.map (\_ owner -> { owner | conditions = [ conditionOn "middle" ] })
    in
    keptIn (always True) guarded "low" == Just [ "low", "main", "middle", "other" ]


conditionOn : String -> Core.Condition
conditionOn name =
    { function = global "App" name
    , kind = Requires
    , isFromName = False
    , number = 1
    , predicate = truth
    , text = "True"
    , range = Range 0 0 0 0 0 0
    }


makersStay : Bool
makersStay =
    keptOf (always True)
        [ ( "App"
          , [ define "App" "low" (Function (own "Shelf") number) []
            , define "App" "empty" (own "Shelf") [ global "App" "size" ]
            , define "App" "size" number []
            , define "App" "other" number []
            ]
          )
        ]
        "low"
        == Just [ "empty", "low", "size" ]


helpersStay : Bool
helpersStay =
    let
        promised =
            modulesOf
                (program
                    ++ [ ( "Rules"
                         , [ define "Rules" "aboutLow" number [ global "App" "low" ]
                           , define "Rules" "aboutOther" number [ global "App" "other" ]
                           ]
                         )
                       ]
                )
                |> Dict.map
                    (\( _, name ) owner ->
                        if name == [ "App" ] then
                            { owner | conditions = [ conditionOn "middle" ] }

                        else
                            owner
                    )
    in
    -- `middle` changes and uses `low`, so what is known of `low` can help.
    keptIn (always False) promised "middle" == Just [ "aboutLow", "aboutOther", "low", "main", "middle", "other" ]


invariantsMatterToAll : Bool
invariantsMatterToAll =
    let
        ruled =
            modulesOf program
                |> Dict.map
                    (\_ owner ->
                        { owner
                            | invariants =
                                [ { definition = define "App" "rule" number [ global "App" "low" ]
                                  , target = own "Shelf"
                                  , text = "low"
                                  }
                                ]
                        }
                    )
    in
    keptIn (always True) ruled "low" == Nothing


librariesStay : Bool
librariesStay =
    let
        library =
            { package = "elm/core@1.0.5", name = [ "Library" ] }

        whole =
            moduleOf "Library" [ define "Library" "unused" number [] ]
    in
    modulesOf program
        |> Dict.insert ( library.package, library.name ) { whole | home = library }
        |> (\modules -> keptIn (always True) modules "low")
        |> (==) (Just [ "low", "unused" ])



-- PROGRAMS


number : Type
number =
    Named { home = { package = "elm/core@1.0.5", name = [ "Basics" ] }, name = "Int" } []


own : String -> Type
own name =
    Named (global "App" name) []


global : String -> String -> GlobalName
global home name =
    { home = { package = "app", name = [ home ] }, name = name }


truth : Expr
truth =
    Expr number 0 (Constant (Bool True))


define : String -> String -> Type -> List GlobalName -> Definition
define home name kind uses =
    { name = global home name
    , quantified = []
    , body = Expr kind 0 (Core.Tuple (truth :: List.map (\used -> Expr number 0 (Global used [])) uses))
    }


moduleOf : String -> List Definition -> Module
moduleOf name definitions =
    { home = { package = "app", name = [ name ] }
    , annotations = Dict.empty
    , signatures = Dict.empty
    , ruleTexts = Dict.empty
    , conditions = []
    , invariants = []
    , aliases = []
    , hidden = []
    , types =
        if name == "App" then
            [ { name = global "App" "Shelf", parameters = [], parameterNames = [], cases = [], partRules = [] } ]

        else
            []
    , definitions = List.map (\definition -> ( False, [ definition ] )) definitions
    , exports = Set.empty
    , externals = Dict.empty
    , sites = []
    , derived = Dict.empty
    }


modulesOf : List ( String, List Definition ) -> Modules
modulesOf parts =
    parts |> List.map (\( name, definitions ) -> ( ( "app", [ name ] ), moduleOf name definitions )) |> Dict.fromList


keptOf : (Definition -> Bool) -> List ( String, List Definition ) -> String -> Maybe (List String)
keptOf isCompared parts =
    keptIn isCompared (modulesOf parts)


{-| The names of the functions that are left when this one of App becomes something else.
-}
keptIn : (Definition -> Bool) -> Modules -> String -> Maybe (List String)
keptIn isCompared modules name =
    let
        app =
            ( "app", [ "App" ] )

        changedOne definition =
            if definition.name == global "App" name then
                case definition.body of
                    Expr kind site form ->
                        { definition | body = Expr kind site (Core.Tuple (truth :: Core.children form)) }

            else
                definition

        after =
            Dict.update app
                (Maybe.map
                    (\owner ->
                        { owner
                            | definitions =
                                owner.definitions
                                    |> List.map (\( isGroup, members ) -> ( isGroup, List.map changedOne members ))
                        }
                    )
                )
                modules

        ownHomes =
            Dict.keys modules |> List.filter (\( package, _ ) -> package == "app") |> Set.fromList

        isCheck ( _, home ) =
            home == [ "Rules" ]
    in
    Narrowed.partFor (Narrowed.known isCheck isCompared ownHomes modules) (Set.singleton app) after
        |> Maybe.map
            (.changed
                >> Dict.values
                >> List.concatMap (.definitions >> List.concatMap Tuple.second)
                >> List.map (.name >> .name)
                >> List.sort
            )
