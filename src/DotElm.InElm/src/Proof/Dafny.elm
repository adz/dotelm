module Proof.Dafny exposing (written)

{-| The rules of a project as a program for Dafny, which has a prover of its own. What can't be written out is left
out, and so is all that needs it, each with the reason.

A function keeps its parameters, its body and its conditions. So a proof by Dafny rests on this translation, and on
nothing that the prover here works out. An `Int` is a whole number with the limits of 64 bits, and Dafny itself asks
whether each result fits.

-}

import Checked exposing (GlobalName, Type(..), TypeName, typeName)
import Core exposing (Condition, Definition, Expr(..), Form(..), Module, Parameter)
import Dict exposing (Dict)
import Proof.Dafny.Expressions as Expressions exposing (Names, Told, World)
import Proof.Dafny.Types
import Proof.Induction
import Proof.Opened.PlainLists
import Set exposing (Set)
import Syntax exposing (ConditionKind(..))
import Types


{-| A definition as Dafny has it, or why it has none. `rules` has how many there are to prove in it.
-}
type alias Part =
    { name : GlobalName, rules : Int, told : Result String Told }


type alias Program =
    { world : World
    , conditions : Dict TypeName (List Condition)
    , walks : Dict TypeName Int
    , rules : Set TypeName
    }


{-| The functions in `rules` have to be true for all their arguments. A function in `partial`, as Dafny names it,
may fault, as `add first second = first + second` does: it is only called where it is shown not to. Without that Dafny
refuses the function itself.

A line in front of each part has its name, how many rules it has and what it calls. That a call meets what the other
function requires is one too, as in the answers of the prover here. At the end is what was left out.

-}
written : Set TypeName -> Set String -> List Module -> String
written rules partial modules =
    let
        definitions =
            modules
                |> List.concatMap (.definitions >> List.concatMap Tuple.second)
                |> List.map (\definition -> ( typeName definition.name, Proof.Opened.PlainLists.plain definition ))
                |> Dict.fromList

        ruled =
            Set.union (modules |> List.concatMap .types |> List.filterMap ruledPart |> Set.fromList)
                (modules |> List.concatMap .invariants |> List.filterMap (.target >> ruledType) |> Set.fromList)

        known =
            modules |> List.concatMap .types |> Proof.Dafny.Types.knownOf ruled

        allConditions =
            List.concatMap .conditions modules

        program =
            { world =
                { definitions = definitions
                , known = known
                , partial = partial
                , asking =
                    allConditions
                        |> List.filter (.kind >> (==) Requires)
                        |> List.map (.function >> typeName)
                        |> Set.fromList
                }
            , conditions = List.foldr gather Dict.empty allConditions
            , walks = Proof.Induction.walks definitions |> Dict.map (\_ { argument } -> argument)
            , rules = rules
            }

        -- A call has to meet what the other function requires, also in a function that promises nothing. So does a new
        -- value with the rules of its type.
        hasRules definition =
            Set.member (typeName definition.name) rules
                || List.any (.kind >> (==) Ensures) (conditionsOf program definition.name)
                || List.any (\name -> Set.member name program.world.asking) (calledIn definition.body)
                || List.any (\name -> Set.member name ruled) (madeIn definition.body)

        parts =
            Dict.values definitions
                |> List.filter hasRules
                |> List.map (.name >> typeName)
                |> reached program Dict.empty

        refused =
            refusals parts Dict.empty

        kept =
            Dict.filter (\name _ -> not (Dict.member name refused)) parts

        declarations =
            Dict.values kept
                |> List.filterMap (.told >> Result.toMaybe)
                |> List.concatMap (.types >> Set.toList)
                |> Proof.Dafny.Types.reached known.types
                |> Dict.values
                |> List.filterMap (Proof.Dafny.Types.declaration known >> Result.toMaybe)
    in
    (Expressions.prelude :: declarations)
        ++ List.filterMap shown (Dict.values kept)
        ++ List.filterMap leftOut (Dict.toList refused)
        |> String.join "\n"


{-| A type with an invariant, or with one on a record that it holds.
-}
ruledType : Type -> Maybe TypeName
ruledType target =
    case target of
        Named name _ ->
            Just (typeName name)

        _ ->
            Nothing


ruledPart : Core.TypeDefinition -> Maybe TypeName
ruledPart { name, partRules } =
    if List.all List.isEmpty partRules then
        Nothing

    else
        Just (typeName name)


gather : Condition -> Dict TypeName (List Condition) -> Dict TypeName (List Condition)
gather condition found =
    Dict.update (typeName condition.function) (Maybe.withDefault [] >> (::) condition >> Just) found


conditionsOf : Program -> GlobalName -> List Condition
conditionsOf { conditions } name =
    Dict.get (typeName name) conditions |> Maybe.withDefault []


{-| These definitions and all that they call.
-}
reached : Program -> Dict TypeName Part -> List TypeName -> Dict TypeName Part
reached program found names =
    case names of
        [] ->
            found

        name :: rest ->
            case ( Dict.member name found, Dict.get name program.world.definitions ) of
                ( False, Just definition ) ->
                    let
                        part =
                            partOf program definition

                        uses =
                            part.told |> Result.map (.uses >> Set.toList) |> Result.withDefault []
                    in
                    reached program (Dict.insert name part found) (uses ++ rest)

                _ ->
                    reached program found rest


{-| What is left out because it can't be written, and then what needs that.
-}
refusals : Dict TypeName Part -> Dict TypeName String -> Dict TypeName String
refusals parts found =
    let
        reasonOf name part =
            case part.told of
                Err reason ->
                    Just reason

                Ok { uses } ->
                    Set.remove name uses
                        |> Set.toList
                        |> List.filter (\other -> Dict.member other found)
                        |> List.head
                        |> Maybe.map (\( ( _, home ), other ) -> "it needs " ++ String.join "." (home ++ [ other ]))

        next =
            parts
                |> Dict.filter (\name _ -> not (Dict.member name found))
                |> Dict.toList
                |> List.filterMap (\( name, part ) -> reasonOf name part |> Maybe.map (Tuple.pair name))
    in
    if List.isEmpty next then
        found

    else
        refusals parts (Dict.union found (Dict.fromList next))


shown : Part -> Maybe String
shown { name, rules, told } =
    case told of
        Ok { text, uses, duties } ->
            [ "// part " ++ Proof.Dafny.Types.nameOf name
            , String.fromInt (rules + duties)
            , Set.toList uses |> List.map nameIn |> String.join " "
            ]
                |> String.join " | "
                |> (\line -> Just (line ++ "\n" ++ text))

        Err _ ->
            Nothing


nameIn : TypeName -> String
nameIn ( ( package, home ), name ) =
    Proof.Dafny.Types.nameOf { home = { package = package, name = home }, name = name }


leftOut : ( TypeName, String ) -> Maybe String
leftOut ( name, reason ) =
    Just ("// left out " ++ nameIn name ++ " | " ++ reason)



-- ONE DEFINITION


partOf : Program -> Definition -> Part
partOf program definition =
    let
        { ints, others } =
            Expressions.variables definition.quantified

        { world } =
            program

        known =
            world.known

        within =
            { program | world = { world | known = { known | ints = ints } } }

        conditions =
            conditionsOf program definition.name

        promises =
            conditions |> List.filter (.kind >> (==) Ensures) |> List.length

        rules =
            promises
                + (if Set.member (typeName definition.name) program.rules then
                    1

                   else
                    0
                  )

        told =
            functionOf within (typeParameters others) conditions definition
                |> Result.andThen
                    (\text ->
                        if Set.isEmpty ints || rules + text.duties == 0 then
                            Ok text

                        else
                            Err "its rules are for every number or comparable value, and only Int is written out"
                    )
    in
    { name = definition.name, rules = rules, told = told }


typeParameters : List Int -> String
typeParameters numbers =
    if List.isEmpty numbers then
        ""

    else
        "<" ++ String.join ", " (numbers |> List.map (\number -> "a" ++ String.fromInt number)) ++ ">"


functionOf : Program -> String -> List Condition -> Definition -> Result String Told
functionOf program given conditions ({ name, body } as definition) =
    let
        (Expr kind _ form) =
            body

        ( parameters, inner, result ) =
            case form of
                Lambda all (Expr innerKind site innerForm) ->
                    ( all, Expr innerKind site innerForm, innerKind )

                _ ->
                    ( [], body, kind )

        names =
            parameters |> List.map (\parameter -> ( parameter.local, Expressions.localName parameter )) |> Dict.fromList

        typed one =
            Proof.Dafny.Types.textOf program.world.known one

        conditionsFor wanted about =
            conditions
                |> List.filter (.kind >> (==) wanted)
                |> List.sortBy .number
                |> List.map (conditionText program.world about)
                |> List.foldr (Result.map2 (::)) (Ok [])

        arguments =
            List.map Expressions.localName parameters
    in
    Result.map5
        (\kinds resultText needs gives made ->
            assembled program
                definition
                { given = given
                , parameters = List.map2 (\argument text -> argument ++ ": " ++ text) arguments kinds
                , arguments = arguments
                , result = resultText
                , needs = needs
                , gives = gives
                , goesDown = goingDown program name parameters
                , steps = stepsIn program needs gives made
                , types = parameters |> List.map .kind |> (::) result |> List.map Proof.Dafny.Types.typesIn
                }
                made
        )
        (parameters |> List.map (.kind >> typed) |> List.foldr (Result.map2 (::)) (Ok []))
        (typed result)
        (conditionsFor Requires arguments)
        (conditionsFor Ensures (arguments ++ [ "result" ]))
        (Expressions.expression program.world names inner)


{-| A condition is a function of the arguments, and of the result after them.
-}
conditionText : World -> List String -> Condition -> Result String Told
conditionText world arguments { predicate } =
    case predicate of
        Expr _ _ (Lambda parameters body) ->
            if List.length parameters == List.length arguments then
                let
                    names =
                        List.map2 (\parameter argument -> ( parameter.local, argument )) parameters arguments
                in
                Expressions.expression world (Dict.fromList names) body

            else
                Err "a condition of something else than its arguments"

        _ ->
            Err "a condition that is no function"


{-| The argument that gets smaller, and then the others: a condition may call the function with a smaller one of those.
-}
goingDown : Program -> GlobalName -> List Parameter -> List String
goingDown { walks } name parameters =
    case Dict.get (typeName name) walks of
        Just at ->
            let
                isData { kind } =
                    case kind of
                        Function _ _ ->
                            False

                        _ ->
                            True
            in
            List.take 1 (List.drop at parameters)
                ++ List.take at parameters
                ++ List.drop (at + 1) parameters
                |> List.filter isData
                |> List.map Expressions.localName

        Nothing ->
            []


{-| How often Dafny opens a function that calls itself. It is twice for what the conditions call, as in the prover here,
and once more than a written list has items for what the called functions require of it.
-}
stepsIn : Program -> List Told -> List Told -> Told -> List ( String, Int )
stepsIn program needs gives body =
    let
        callsIn =
            List.concatMap (.uses >> Set.toList)

        recursive name =
            case Dict.get name program.world.definitions of
                Just { quantified } ->
                    List.isEmpty quantified && Dict.member name program.walks

                Nothing ->
                    False

        longest =
            Set.toList body.uses |> List.map (lengthOfList program) |> List.maximum |> Maybe.withDefault 0

        ofCalled =
            if longest < 2 then
                []

            else
                Set.toList body.uses
                    |> List.concatMap (requiredBy program)
                    |> List.concatMap (.predicate >> calledIn)
                    |> List.map (\name -> ( name, longest + 1 ))
    in
    List.map (\name -> ( name, 2 )) (callsIn (needs ++ gives))
        ++ ofCalled
        |> List.filter (Tuple.first >> recursive)
        |> Dict.fromList
        |> Dict.toList
        |> List.map (Tuple.mapFirst nameIn)


requiredBy : Program -> TypeName -> List Condition
requiredBy { conditions } name =
    Dict.get name conditions |> Maybe.withDefault [] |> List.filter (.kind >> (==) Requires)


{-| How many items a definition without arguments has, when it is a written list.
-}
lengthOfList : Program -> TypeName -> Int
lengthOfList { world } name =
    case Dict.get name world.definitions |> Maybe.map .body of
        Just (Expr _ _ (ListOf items)) ->
            List.length items

        _ ->
            0


calledIn : Expr -> List TypeName
calledIn =
    let
        called form =
            case form of
                Global name _ ->
                    Just (typeName name)

                _ ->
                    Nothing
    in
    foundIn called


{-| The types of which an expression makes values by name.
-}
madeIn : Expr -> List TypeName
madeIn =
    let
        made form =
            case form of
                Constructor { owner } _ ->
                    Just (typeName owner)

                _ ->
                    Nothing
    in
    foundIn made


foundIn : (Form -> Maybe found) -> Expr -> List found
foundIn of_ (Expr _ _ form) =
    (of_ form |> Maybe.map List.singleton |> Maybe.withDefault [])
        ++ List.concatMap (foundIn of_) (Core.children form)


type alias Heading =
    { given : String
    , parameters : List String
    , arguments : List String
    , result : String
    , needs : List Told
    , gives : List Told
    , goesDown : List String
    , steps : List ( String, Int )
    , types : List (Set TypeName)
    }


assembled : Program -> Definition -> Heading -> Told -> Told
assembled { world, rules } definition heading body =
    let
        name =
            Proof.Dafny.Types.nameOf definition.name

        isPartial =
            Set.member name world.partial

        isRule =
            Set.member (typeName definition.name) rules

        parameters =
            heading.given ++ "(" ++ String.join ", " heading.parameters ++ ")"

        call suffix =
            name ++ suffix ++ heading.given ++ "(" ++ String.join ", " heading.arguments ++ ")"

        needs =
            heading.needs |> List.map (\{ text } -> "  requires " ++ text)

        -- A function asks of each call that it ends, and whether it does can depend on what a smaller call gives.
        goesDown rank =
            if List.isEmpty heading.goesDown then
                []

            else
                [ "  decreases " ++ String.join ", " (heading.goesDown ++ optional isPartial [ rank ]) ]

        ends =
            [ "ghost predicate " ++ name ++ "_ends" ++ parameters ]
                ++ needs
                ++ goesDown "0"
                ++ [ "{ " ++ body.fits ++ " }" ]

        function =
            [ "ghost function " ++ String.concat (List.map fuel heading.steps) ++ name ++ parameters
            , "  : (result: " ++ heading.result ++ ")"
            ]
                ++ needs
                ++ optional isPartial [ "  requires " ++ call "_ends" ]
                ++ (heading.gives |> List.map (\{ text } -> "  ensures " ++ text))
                ++ goesDown "1"
                ++ [ "{ " ++ body.text ++ " }" ]

        fuel ( other, steps ) =
            "{:fuel " ++ other ++ ", " ++ String.fromInt steps ++ "} "

        rule =
            ("lemma " ++ name ++ "_holds" ++ parameters) :: needs ++ [ "  ensures " ++ call "", "{ }" ]

        parts =
            body :: heading.needs ++ heading.gives
    in
    { text = optional isPartial ends ++ function ++ optional isRule rule ++ [ "" ] |> String.join "\n"
    , fits = "true"
    , duties = parts |> List.map .duties |> List.sum
    , uses = parts |> List.map .uses |> List.foldl Set.union Set.empty
    , types = List.map .types parts ++ heading.types |> List.foldl Set.union Set.empty
    }


optional : Bool -> List item -> List item
optional isWanted items =
    if isWanted then
        items

    else
        []
