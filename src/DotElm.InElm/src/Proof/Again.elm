module Proof.Again exposing (Earlier, differenceTo, earlier, prove)

{-| The answers about the rules of a program after an edit, when those before it are known.

Only what the edit can matter to is proved anew: what is said of a function that changed or that uses one, and what
rests on another rule when a rule changed. What names a line of an edited file is made again too. What had no proof is
tried again each time, as a busy computer may have been the reason. Everything is proved anew when an edit could
matter to all of the program. Either way the answers are those that `Answers.prove` gives for all of it.

-}

import Checked exposing (GlobalName, TypeName, typeName)
import Dict exposing (Dict)
import Proof.Answers as Answers exposing (Report)
import Proof.Asking as Asking exposing (Asking)
import Proof.Model exposing (Answer, Modules, Verdict(..))
import Proof.Narrowed as Narrowed
import Proof.Reaching exposing (World)
import Set exposing (Set)


type alias Earlier =
    { known : Narrowed.Known, own : Set Key, modules : Modules, answers : Report }


type alias Key =
    ( String, List String )


earlier : World -> Set Key -> Modules -> Report -> Earlier
earlier world own modules answers =
    let
        isCheck ( package, name ) =
            world.isCheck { package = package, name = name }
    in
    { known = Narrowed.known isCheck (always False) own modules
    , own = own
    , modules = modules
    , answers = answers
    }


prove : World -> Earlier -> Modules -> Asking Report
prove world before after =
    let
        touched =
            touchedIn before after

        hasTypeRules =
            Dict.values after
                |> List.any (\owner -> not (List.isEmpty owner.invariants && Dict.isEmpty owner.signatures))
    in
    if hasTypeRules then
        Answers.prove world after

    else
        case differenceTo after before of
            Nothing ->
                Answers.prove world after

            Just difference ->
                let
                    wanted =
                        toProve world before touched difference

                    isWanted { property } =
                        Set.member (aboutOf property) wanted

                    kept =
                        before.answers |> List.filter (isWanted >> not)
                in
                if Set.isEmpty wanted then
                    Asking.answered kept

                else
                    Narrowed.partAbout before.known difference after wanted
                        |> Answers.prove world
                        |> Asking.map (List.filter isWanted >> List.append kept >> List.sortBy (.property >> typeName))


touchedIn : Earlier -> Modules -> Set Key
touchedIn before after =
    before.own |> Set.filter (\key -> Dict.get key before.modules /= Dict.get key after)


{-| What an edit can matter to. `Nothing` when that could be all of the program.
-}
differenceTo : Modules -> Earlier -> Maybe Narrowed.Difference
differenceTo after before =
    if Dict.keys before.modules == Dict.keys after then
        Narrowed.difference before.known (touchedIn before after) after

    else
        Nothing


{-| The functions of which everything that is said has to be proved anew.
-}
toProve : World -> Earlier -> Set Key -> Narrowed.Difference -> Set TypeName
toProve world before touched { affected } =
    let
        speaking =
            affected |> Set.filter (Narrowed.isSpeaking before.known)

        homeOf { home } =
            ( home.package, home.name )

        -- A line there can have another number now.
        places =
            touched
                |> Set.toList
                |> List.filterMap (\key -> Dict.get key before.modules)
                |> List.map (\{ home } -> world.pathOf home ++ ":")

        namesPlace answer =
            places |> List.any (\place -> String.contains place answer.found || String.contains place answer.hint)

        isStale answer =
            Set.member (homeOf answer.property) touched
                || Set.member (homeOf answer.place) touched
                || namesPlace answer
                || answer.verdict
                == Unknown
                || not (List.isEmpty answer.lemmas || Set.isEmpty speaking)
    in
    before.answers
        |> List.filter isStale
        |> List.map (.property >> aboutOf)
        |> Set.fromList
        |> Set.union speaking


{-| `fill/ensures1` is about `fill`.
-}
aboutOf : GlobalName -> TypeName
aboutOf name =
    typeName { name | name = String.split "/" name.name |> List.head |> Maybe.withDefault name.name }
