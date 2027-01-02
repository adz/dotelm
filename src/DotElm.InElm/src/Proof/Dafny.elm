module Proof.Dafny exposing (Asked, written)

{-| The rules of a project as a program for Dafny, which has a prover of its own. What can't be written out is left
out, and so is all that needs it, each with the reason.

A function keeps its parameters, its body and its conditions. So a proof by Dafny rests on this translation, and on
nothing that the prover here works out. An `Int` is a whole number with the limits of 64 bits, and Dafny itself asks
whether each result fits.

-}

import Checked exposing (Constraint(..), GlobalName, Rule(..), Signature, Type(..), TypeName, typeName)
import Core exposing (Binding(..), Condition, Definition, Expr(..), Form(..), Group(..), Module, Parameter)
import Dict exposing (Dict)
import Proof.Dafny.Expressions as Expressions exposing (World)
import Proof.Dafny.Held as Held exposing (Name(..))
import Proof.Dafny.Types exposing (Equality(..), Known, Told, nodeOf)
import Proof.Faultless
import Proof.Induction
import Proof.Opened.PlainLists
import Set exposing (Set)
import Syntax exposing (ConditionKind(..))
import Types


{-| What is asked of a project again, after Dafny said what it has against it. A function in `partial`, as Dafny names
it, may fault, as `add first second = first + second` does: it is only called where it is shown not to. Without that
Dafny refuses the function itself. `without` has the promises that Dafny doesn't prove, such as `List_reverse/2`, so
that the others are judged alone. `unread` has functions that Dafny can't read.
-}
type alias Asked =
    { partial : Set String, without : Set String, unread : Set String }


{-| A definition as Dafny has it, or why it has none. `rules` has how many there are to prove in it. What
Dafny says of them doesn't count when there is something `against` that.
-}
type alias Part =
    { name : TypeName, rules : Int, told : Result String Told, against : Maybe String }


type alias Program =
    { world : World
    , asked : Asked
    , conditions : Dict TypeName (List Condition)
    , walks : Dict TypeName Int
    , rules : Set TypeName
    , signatures : Dict TypeName Signature
    , exposed : Set TypeName

    -- For each function and type that an `invariant` uses, the types with such an `invariant`.
    , under : Dict TypeName (Set TypeName)
    }


{-| The functions in `rules` have to be true for all their arguments.

A line in front of each part has its name, how many rules it has and what it calls. That a call meets what the other
function requires is one too, as in the answers of the prover here. At the end is what was left out.

-}
written : Set TypeName -> Asked -> List Module -> String
written rules asked modules =
    let
        program =
            programOf rules asked modules

        parts =
            Dict.values program.world.definitions
                |> List.filter (hasRules program)
                |> List.map (.name >> typeName)
                |> reached program Dict.empty

        refused =
            refusals parts Dict.empty

        kept =
            Dict.filter (\name _ -> not (Dict.member name refused)) parts |> Dict.values

        declared =
            kept |> List.filterMap (.told >> Result.toMaybe) |> List.map .declares |> List.foldl Dict.union Dict.empty
    in
    (Expressions.prelude :: Dict.values declared)
        ++ List.filterMap shown kept
        ++ List.map leftOut (Dict.toList refused |> List.filter (Tuple.first >> isType >> not))
        ++ List.filterMap (\{ name, against } -> Maybe.map (Tuple.pair name >> leftOut) against) kept
        |> String.join "\n"


programOf : Set TypeName -> Asked -> List Module -> Program
programOf rules asked modules =
    let
        invariants =
            List.concatMap .invariants modules

        definitions =
            modules
                |> List.concatMap (.definitions >> List.concatMap Tuple.second)
                |> List.map Proof.Opened.PlainLists.plain
                |> (++) (List.map .definition invariants)
                |> List.map (\definition -> ( typeName definition.name, definition ))
                |> Dict.fromList

        ruled =
            List.foldr
                (\{ target, definition } found ->
                    case target of
                        Named name _ ->
                            Dict.update (typeName name) (Maybe.withDefault [] >> (::) definition.name >> Just) found

                        _ ->
                            found
                )
                Dict.empty
                invariants

        known =
            modules |> List.concatMap .types |> Proof.Dafny.Types.knownOf ruled

        allConditions =
            modules |> List.concatMap .conditions |> List.filter (isStill asked)

        signatures =
            modules |> List.map .signatures |> List.foldl Dict.union Dict.empty

        under =
            rulesUsing definitions signatures known

        withTests world =
            let
                tests =
                    Dict.values definitions |> List.filter isTest |> testsIn { world = world, under = under }
            in
            { world | known = { known | tests = tests } }
    in
    { world =
        withTests
            { definitions = definitions
            , known = known
            , partial =
                definitions
                    |> Dict.values
                    |> List.map .name
                    |> List.filter Proof.Faultless.isLibrary
                    |> List.map typeName
                    |> List.concatMap (\name -> [ nameIn name, nameIn (Proof.Dafny.Types.forTexts name) ])
                    |> List.foldl Set.remove asked.partial
            , asking =
                allConditions
                    |> List.filter (.kind >> (==) Requires)
                    |> List.map (.function >> typeName)
                    |> Set.fromList
            , comparing = comparing definitions Set.empty
            , externals = modules |> List.map .externals |> List.foldl Dict.union Dict.empty
            , types = known.types
            , signatures = signatures
            , isPlain =
                Dict.isEmpty signatures && List.all (.partRules >> List.all List.isEmpty) (Dict.values known.types)
            , own = Nothing
            }
    , asked = asked
    , conditions = List.foldr gather Dict.empty allConditions
    , walks = Proof.Induction.walks definitions |> Dict.map (\_ { argument } -> argument)
    , rules = rules
    , signatures = signatures
    , exposed =
        modules
            |> List.concatMap
                (\{ home, exports } ->
                    Set.toList exports |> List.map (\name -> typeName { home = home, name = name })
                )
            |> Set.fromList
    , under = under
    }


isTest : Definition -> Bool
isTest { name } =
    String.contains ".invariant" name.name


{-| The rules of types for a value with the name `it`. One for every type has type variables of its own, and stays a
call.
-}
testsIn : { world : World, under : Dict TypeName (Set TypeName) } -> List Definition -> Dict TypeName Told
testsIn ({ world } as given) rules =
    let
        rulesTaken name =
            Dict.get (typeName name) world.signatures
                |> Maybe.andThen (.takes >> List.head)
                |> Maybe.withDefault []

        told { name, quantified, body } =
            case ( quantified, body ) of
                ( [], Expr _ _ (Lambda [ { local } ] inner) ) ->
                    Expressions.expression { world | known = knownFor given (typeName name) }
                        (Dict.singleton local (Value "it" (rulesTaken name)))
                        []
                        inner
                        |> Result.toMaybe
                        |> Maybe.map (Tuple.pair (typeName name))

                _ ->
                    Nothing
    in
    List.filterMap told rules |> Dict.fromList


{-| A promise is taken out when Dafny doesn't prove it. One that the signature makes by naming a type is in the type.
-}
isStill : Asked -> Condition -> Bool
isStill { without } { function, kind, number, isFromName } =
    not isFromName
        && (kind /= Ensures || not (Set.member (promiseName function number) without))


promiseName : GlobalName -> Int -> String
promiseName function number =
    Proof.Dafny.Types.nameOf function ++ "/" ++ String.fromInt number


{-| A call has to meet what the other function requires, also in a function that promises nothing. So does a new value
with the rules of its type.
-}
hasRules : Program -> Definition -> Bool
hasRules program { name, body } =
    let
        key =
            typeName name

        isNamed { world } other =
            Set.member other world.asking || Dict.member other program.signatures
    in
    Set.member key program.rules
        || List.any (.kind >> (==) Ensures) (conditionsOf program name)
        || Dict.member key program.signatures
        || (Set.member key program.exposed
                && not (List.isEmpty (resultOf body |> Proof.Dafny.Types.ruledIn program.world.known))
           )
        || List.any (isNamed program) (calledIn body)
        || List.any (makesRuled program.world.known) (madeIn body)


makesRuled : Known -> TypeName -> Bool
makesRuled { types, ruled } name =
    Dict.member name ruled
        || (Dict.get name types
                |> Maybe.map (.partRules >> List.any (List.isEmpty >> not))
                |> Maybe.withDefault False
           )


takenBy : Expr -> List Type
takenBy (Expr _ _ form) =
    case form of
        Lambda parameters _ ->
            List.map .kind parameters

        _ ->
            []


{-| What a function gives when it has all the arguments that it takes.
-}
resultOf : Expr -> Type
resultOf (Expr kind _ form) =
    case form of
        Lambda _ body ->
            kindOf body

        _ ->
            kind


kindOf : Expr -> Type
kindOf (Expr kind _ _) =
    kind


{-| The functions that ask whether two values of a type that they don't know are equal.
-}
comparing : Dict TypeName Definition -> Set TypeName -> Set TypeName
comparing definitions found =
    let
        compares isOpen (Expr kind _ form) =
            case form of
                External view _ ->
                    when (List.member view [ "Elm.Kernel.Utils.equal", "Elm.Kernel.Utils.notEqual" ] && isOpen kind)

                Global name types ->
                    when (Set.member (typeName name) found && List.any isOpen types)

                _ ->
                    Nothing

        isComparing_ { quantified, body } =
            let
                open =
                    openIn body (List.map .id quantified |> Set.fromList)

                isOpen =
                    Proof.Dafny.Types.variablesIn >> Set.intersect open >> Set.isEmpty >> not
            in
            not (List.isEmpty quantified) && not (List.isEmpty (foundAt (compares isOpen) body))

        next =
            definitions |> Dict.filter (\_ -> isComparing_) |> Dict.keys |> Set.fromList
    in
    if next == found then
        found

    else
        comparing definitions next


when : Bool -> Maybe ()
when isSo =
    if isSo then
        Just ()

    else
        Nothing


{-| These type variables, and those of a function in a `let` that is used with one of them.
-}
openIn : Expr -> Set Int -> Set Int
openIn body open =
    let
        ofLet (Expr _ _ form) =
            case form of
                Let (Group _ bindings) _ ->
                    Just (bindings |> List.map (\(Binding local _ quantified _) -> ( local, List.map .id quantified )))

                _ ->
                    Nothing

        lets =
            foundAt ofLet body |> List.concat |> Dict.fromList

        isOpen kind =
            not (Set.isEmpty (Set.intersect open (Proof.Dafny.Types.variablesIn kind)))

        ofUse (Expr _ _ form) =
            case form of
                Local local types ->
                    Dict.get local lets
                        |> Maybe.withDefault []
                        |> List.map2 Tuple.pair types
                        |> List.filter (Tuple.first >> isOpen)
                        |> List.map Tuple.second
                        |> Just

                _ ->
                    Nothing

        next =
            foundAt ofUse body |> List.concat |> List.foldl Set.insert open
    in
    if next == open then
        open

    else
        openIn body next


{-| In what an `invariant` uses, its own type has to be the one with every value: Dafny can't have a type that depends
on itself.
-}
rulesUsing : Dict TypeName Definition -> Dict TypeName Signature -> Known -> Dict TypeName (Set TypeName)
rulesUsing definitions signatures known =
    let
        named =
            Dict.values signatures
                |> List.concatMap (\{ takes, gives } -> List.concat (gives :: takes))
                |> (++) (Dict.values known.types |> List.concatMap (.partRules >> List.concat))
                |> List.concatMap heldBy
                |> Dict.fromList

        tests =
            Dict.union (Dict.map (\_ found -> found) known.ruled) named

        from name given found =
            given
                |> List.map typeName
                |> (++) [ nodeOf (globalOf name) ]
                |> usedBy definitions signatures known Set.empty
                |> Set.foldl (\part -> Dict.update part (Maybe.withDefault Set.empty >> Set.insert name >> Just)) found
    in
    Dict.foldl from Dict.empty tests


globalOf : TypeName -> GlobalName
globalOf ( ( package, home ), name ) =
    { home = { package = package, name = home }, name = name }


heldBy : Rule -> List ( TypeName, List GlobalName )
heldBy rule =
    case rule of
        Holds name count ->
            [ ( typeName name, Proof.Dafny.Types.testsOf name count ) ]

        InField _ inner ->
            heldBy inner

        InItem _ inner ->
            heldBy inner

        InArgument _ inner ->
            heldBy inner

        InInput inner ->
            heldBy inner

        InOutput inner ->
            heldBy inner

        Inside _ ->
            []

        Given _ ->
            []


{-| These and all functions and types that they can get to.
-}
usedBy : Dict TypeName Definition -> Dict TypeName Signature -> Known -> Set TypeName -> List TypeName -> Set TypeName
usedBy definitions signatures known found names =
    case names of
        [] ->
            found

        name :: rest ->
            if Set.member name found then
                usedBy definitions signatures known found rest

            else
                let
                    nodes kinds =
                        Proof.Dafny.Types.reachable known kinds
                            |> Set.toList
                            |> List.map (globalOf >> nodeOf)

                    tests rules =
                        List.concatMap heldBy rules |> List.concatMap Tuple.second |> List.map typeName

                    ofFunction =
                        case Dict.get name definitions of
                            Just { body } ->
                                calledIn body ++ nodes (kindsIn body)

                            Nothing ->
                                []

                    ofSignature =
                        case Dict.get name signatures of
                            Just { takes, gives } ->
                                tests (List.concat (gives :: takes))

                            Nothing ->
                                []

                    ofType =
                        Dict.get (withoutMark name) known.types
                            |> Maybe.map
                                (\{ cases, partRules } ->
                                    tests (List.concat partRules) ++ nodes (List.concatMap Tuple.second cases)
                                )
                            |> Maybe.withDefault []
                in
                usedBy definitions
                    signatures
                    known
                    (Set.insert name found)
                    (ofFunction
                        ++ ofSignature
                        ++ (if isType name then
                                ofType

                            else
                                []
                           )
                        ++ rest
                    )


kindsIn : Expr -> List Type
kindsIn (Expr kind _ form) =
    kind :: List.concatMap kindsIn (Core.children form)


isType : TypeName -> Bool
isType ( _, name ) =
    String.startsWith "type " name


isForTexts : TypeName -> Bool
isForTexts ( _, name ) =
    String.startsWith "text " name


{-| The type or the function of such a name.
-}
withoutMark : TypeName -> TypeName
withoutMark ( home, name ) =
    ( home, String.dropLeft 5 name )


gather : Condition -> Dict TypeName (List Condition) -> Dict TypeName (List Condition)
gather condition found =
    Dict.update (typeName condition.function) (Maybe.withDefault [] >> (::) condition >> Just) found


conditionsOf : Program -> GlobalName -> List Condition
conditionsOf { conditions } name =
    Dict.get (typeName name) conditions |> Maybe.withDefault []


{-| These definitions and all functions and types that they need.
-}
reached : Program -> Dict TypeName Part -> List TypeName -> Dict TypeName Part
reached program found names =
    case names of
        [] ->
            found

        name :: rest ->
            if Dict.member name found then
                reached program found rest

            else
                let
                    part =
                        if isType name then
                            typePart program name

                        else if isForTexts name then
                            Dict.get (withoutMark name) program.world.definitions |> Maybe.map (partOf program True)

                        else
                            Dict.get name program.world.definitions |> Maybe.map (partOf program False)

                    uses =
                        part
                            |> Maybe.andThen (.told >> Result.toMaybe)
                            |> Maybe.map (.uses >> Set.toList)
                            |> Maybe.withDefault []
                in
                case part of
                    Just one ->
                        reached program (Dict.insert name one found) (uses ++ rest)

                    Nothing ->
                        reached program found rest


{-| What is left out because it can't be written, and then what needs that.
-}
refusals : Dict TypeName Part -> Dict TypeName String -> Dict TypeName String
refusals parts found =
    let
        because name =
            if isType name then
                Dict.get name found

            else
                Just ("it needs " ++ elmName name)

        reasonOf name part =
            case part.told of
                Err reason ->
                    Just reason

                Ok { uses } ->
                    Set.remove name uses
                        |> Set.toList
                        |> List.filter (\other -> Dict.member other found)
                        |> List.head
                        |> Maybe.andThen because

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


elmName : TypeName -> String
elmName ( ( _, home ), name ) =
    String.join "." (home ++ [ String.replace "text " "" name ])


shown : Part -> Maybe String
shown { name, rules, told, against } =
    case told of
        Ok { text, uses, duties } ->
            if isType name then
                Just text

            else
                [ "// part " ++ nameIn name
                , if against == Nothing then
                    String.fromInt (rules + duties)

                  else
                    "0"
                , Set.toList uses |> List.filter (isType >> not) |> List.map nameIn |> String.join " "
                ]
                    |> String.join " | "
                    |> (\line -> Just (line ++ "\n" ++ text))

        Err _ ->
            Nothing


nameIn : TypeName -> String
nameIn name =
    if isForTexts name then
        Proof.Dafny.Types.nameOf (globalOf (withoutMark name)) ++ "'Text"

    else
        Proof.Dafny.Types.nameOf (globalOf name)


leftOut : ( TypeName, String ) -> String
leftOut ( name, reason ) =
    "// left out " ++ nameIn name ++ " | " ++ reason



-- ONE DEFINITION


typePart : Program -> TypeName -> Maybe Part
typePart program name =
    Dict.get (withoutMark name) program.world.known.types
        |> Maybe.map
            (\definition ->
                { name = nodeOf definition.name
                , rules = 0
                , told =
                    case Dict.get (withoutMark name) program.world.known.refused of
                        Just reason ->
                            Err reason

                        Nothing ->
                            Proof.Dafny.Types.declaration (knownFor program name) definition
                , against = Nothing
                }
            )


knownFor : { program | world : World, under : Dict TypeName (Set TypeName) } -> TypeName -> Known
knownFor { world, under } name =
    let
        known =
            world.known
    in
    { known | loose = Dict.get name under |> Maybe.withDefault Set.empty }


{-| Of a function for every comparable value there can be one for texts, and one for `Int`.
-}
partOf : Program -> Bool -> Definition -> Part
partOf program isOfTexts definition =
    let
        name =
            typeName definition.name

        kind =
            if isOfTexts then
                "Text"

            else
                "Int"

        key =
            if isOfTexts then
                Proof.Dafny.Types.forTexts name

            else
                name

        { limited, others } =
            Expressions.variables definition.quantified

        -- As the prover here, which says that it is about whole numbers.
        isOfNumbers =
            definition.quantified |> List.all (\{ constraint } -> List.member constraint [ Unconstrained, Number ])

        { world } =
            program

        known =
            knownFor program name

        within =
            let
                standing =
                    limited |> List.map (\id -> ( id, kind )) |> Dict.fromList
            in
            { program | world = { world | own = Just name, known = { known | limited = standing } } }

        conditions =
            conditionsOf program definition.name

        promises =
            conditions |> List.filter (.kind >> (==) Ensures) |> List.length

        ofType =
            (Dict.get name program.signatures |> Maybe.map (.gives >> List.length) |> Maybe.withDefault 0)
                + (if Set.member name program.exposed then
                    resultOf definition.body |> Proof.Dafny.Types.ruledIn known |> List.length

                   else
                    0
                  )

        rules =
            promises
                + ofType
                + (if Set.member name program.rules then
                    1

                   else
                    0
                  )

        told =
            if Set.member (nameIn key) program.asked.unread then
                Err "Dafny doesn't find out its types"

            else if Set.member (nameIn key) program.asked.partial && Proof.Faultless.isLibrary definition.name then
                opaque within (nameIn key) (typeParameters others) definition

            else
                functionOf within (nameIn key) (typeParameters others) conditions definition
                    |> Result.andThen
                        (\text ->
                            if isOfNumbers || rules + text.duties == 0 then
                                Ok text

                            else
                                Err "its rules are for every comparable value"
                        )
    in
    { name = key
    , rules = rules
    , told = told
    , against =
        if rules == 0 then
            Nothing

        else if not (List.isEmpty others) && isComparing world conditions definition then
            -- It would be wrong for functions and for some numbers.
            Just "its rules compare values of any type, and not each of those equals itself"

        else
            takenBy definition.body
                |> List.filterMap (Proof.Dafny.Types.runs known)
                |> List.head
                |> Maybe.map (\one -> "nothing is known of the " ++ one ++ " that it is given, which can fault")
    }


isComparing : World -> List Condition -> Definition -> Bool
isComparing world conditions { name } =
    let
        -- As a function of its own, each condition would be one of these or not.
        asDefinition { predicate } =
            { name = name
            , quantified =
                Proof.Dafny.Types.variablesIn (kindOf predicate)
                    |> Set.toList
                    |> List.map (\id -> { id = id, constraint = Checked.Unconstrained, recordOnly = False })
            , body = predicate
            }
    in
    Set.member (typeName name) world.comparing
        || List.any
            (\condition ->
                comparing (Dict.insert (typeName name) (asDefinition condition) world.definitions) world.comparing
                    |> Set.member (typeName name)
            )
            conditions


typeParameters : List Int -> String
typeParameters numbers =
    if List.isEmpty numbers then
        ""

    else
        "<" ++ String.join ", " (numbers |> List.map (\number -> "a" ++ String.fromInt number)) ++ ">"


functionOf : Program -> String -> String -> List Condition -> Definition -> Result String Told
functionOf program ownName given conditions ({ name, body } as definition) =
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
            List.map2 (\parameter rules -> ( parameter.local, Value (Expressions.localName parameter) rules ))
                parameters
                takes
                |> Dict.fromList

        rulesOfResult =
            if List.length signature.takes > List.length parameters then
                Held.headOf program.world (Expr kind 0 (Global name []))
                    |> Maybe.map (\head -> Held.resultAfter (List.length parameters) head Dict.empty)
                    |> Maybe.withDefault []

            else
                signature.gives

        known =
            program.world.known

        signature =
            Dict.get (typeName name) program.signatures |> Maybe.withDefault { takes = [], gives = [] }

        takes =
            signature.takes ++ List.repeat (List.length parameters - List.length signature.takes) []

        -- Only what other modules can get has to keep the rules of a type that hides its cases.
        knownOfResult =
            if Set.member (typeName name) program.exposed then
                known

            else
                { known | loose = Dict.keys known.ruled |> Set.fromList |> Set.union known.loose }

        conditionsFor wanted about =
            conditions
                |> List.filter (.kind >> (==) wanted)
                |> List.sortBy .number
                |> List.map
                    (\condition ->
                        conditionText program.world about condition |> Result.map (numbered condition.number)
                    )
                |> List.foldr (Result.map2 (::)) (Ok [])

        arguments =
            List.map Expressions.localName parameters
    in
    Result.map5
        (\kinds resultText needs gives made ->
            assembled program
                definition
                { name = ownName
                , given = given
                , parameters = List.map2 (\argument text -> argument ++ ": " ++ text.text) arguments kinds
                , arguments = arguments
                , result = resultText.text
                , needs = needs
                , gives = gives
                , goesDown = goingDown program name parameters
                , data = parameters |> List.filter (.kind >> canGrow known) |> List.map Expressions.localName
                , steps = stepsIn program needs gives made
                , kinds = resultText :: kinds
                }
                made
        )
        (List.map2 (\rules parameter -> Proof.Dafny.Types.textWith known rules parameter.kind) takes parameters
            |> List.foldr (Result.map2 (::)) (Ok [])
        )
        (Proof.Dafny.Types.textWith knownOfResult rulesOfResult result)
        (conditionsFor Requires (List.map2 Value arguments takes))
        (conditionsFor Ensures (List.map2 Value arguments takes ++ [ Value "result" rulesOfResult ]))
        (Expressions.expression program.world names rulesOfResult inner)


{-| A function of a library that never faults, as its reviewer found, where Dafny doesn't see that. So Dafny is only
told that it gives the same each time.
-}
opaque : Program -> String -> String -> Definition -> Result String Told
opaque { world } ownName given { body } =
    let
        ( parameters, result ) =
            case body of
                Expr _ _ (Lambda all inner) ->
                    ( all, kindOf inner )

                _ ->
                    ( [], kindOf body )

        heading texts =
            case texts of
                resultText :: kinds ->
                    String.concat
                        [ "ghost function "
                        , ownName
                        , given
                        , "("
                        , List.map2 (\one kind -> Expressions.localName one ++ ": " ++ kind) parameters kinds
                            |> String.join ", "
                        , "): "
                        , resultText
                        , "\n"
                        ]

                [] ->
                    ""
    in
    (result :: List.map .kind parameters)
        |> List.map (Proof.Dafny.Types.textOf world.known)
        |> List.foldr (Result.map2 (::)) (Ok [])
        |> Result.map (Proof.Dafny.Types.joined heading)


{-| A list, or a type of the program with cases.
-}
canGrow : Known -> Type -> Bool
canGrow known kind =
    case kind of
        Named name _ ->
            (name.name == "List" && name.home.name == [ "List" ])
                || (Dict.get (typeName name) known.types
                        |> Maybe.map (Proof.Dafny.Types.isHidden >> not)
                        |> Maybe.withDefault False
                   )

        _ ->
            False


{-| A condition is a function of the arguments, and of the result after them.
-}
conditionText : World -> List Name -> Condition -> Result String Told
conditionText world arguments { predicate } =
    case predicate of
        Expr _ _ (Lambda parameters body) ->
            if List.length parameters == List.length arguments then
                let
                    names =
                        List.map2 (\parameter argument -> ( parameter.local, argument )) parameters arguments
                in
                Expressions.expression world (Dict.fromList names) [] body

            else
                Err "a condition of something else than its arguments"

        _ ->
            Err "a condition that is no function"


{-| The number of a condition is in front of it, so that what Dafny says of it can be told from the line. A condition
must not fault either, as `result == now + delay` can. Dafny asks for that before it knows the result, so it is a part
of the condition.
-}
numbered : Int -> Told -> Told
numbered number told =
    { told | text = "/* " ++ String.fromInt number ++ " */ " ++ Proof.Dafny.Types.both told.fits told.text }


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

        isRecursive name =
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
        |> List.filter (Tuple.first >> isRecursive)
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
foundIn of_ =
    foundAt (\(Expr _ _ form) -> of_ form)


foundAt : (Expr -> Maybe found) -> Expr -> List found
foundAt of_ ((Expr _ _ form) as expr) =
    (of_ expr |> Maybe.map List.singleton |> Maybe.withDefault [])
        ++ List.concatMap (foundAt of_) (Core.children form)


type alias Heading =
    { name : String
    , given : String
    , parameters : List String
    , arguments : List String
    , result : String
    , needs : List Told
    , gives : List Told
    , goesDown : List String
    , data : List String
    , steps : List ( String, Int )
    , kinds : List Told
    }


assembled : Program -> Definition -> Heading -> Told -> Told
assembled { world, rules } definition heading body =
    let
        name =
            heading.name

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
            ("lemma " ++ induction ++ name ++ "_holds" ++ parameters)
                :: needs
                ++ [ "  ensures " ++ Proof.Dafny.Types.both body.fits body.text, "{ }" ]

        -- Dafny finds no list to go through by itself where a fold does that.
        induction =
            if List.isEmpty heading.data then
                ""

            else
                "{:induction " ++ String.join ", " heading.data ++ "} "

        parts =
            body :: heading.needs ++ heading.gives ++ heading.kinds
    in
    { text = optional isPartial ends ++ function ++ optional isRule rule ++ [ "" ] |> String.join "\n"
    , fits = "true"
    , duties = parts |> List.map .duties |> List.sum
    , uses = parts |> List.map .uses |> List.foldl Set.union Set.empty
    , declares = parts |> List.map .declares |> List.foldl Dict.union Dict.empty
    }


optional : Bool -> List item -> List item
optional isWanted items =
    if isWanted then
        items

    else
        []
