module Proof.Dafny.Types exposing
    ( Equality(..)
    , Known
    , Told
    , both
    , declaration
    , equalityOf
    , everyOf
    , fieldName
    , forTexts
    , isHidden
    , joined
    , knownOf
    , nameOf
    , nodeOf
    , onlyGives
    , plain
    , reachable
    , readable
    , recordData
    , ruledIn
    , runs
    , takenIn
    , testsOf
    , textOf
    , textWith
    , variablesIn
    )

{-| Types as Dafny has them. What Dafny knows of a type has to be true in Elm too. So a type that only the compiler or
.NET knows is one of which Dafny knows nothing, and for a type whose `==` is not simply "the same value" nothing is
known of `==` either.

A type with an `invariant` is written out twice: `Percent'` has every value, and `Percent` those that keep the rules.
The name of a record with an `invariant` is a type like the second. Dafny itself follows such a type through lists,
functions and everything else that holds values of it.

-}

import Checked exposing (GlobalName, Rule(..), Type(..), TypeName, typeName)
import Core exposing (Case, TypeDefinition)
import Dict exposing (Dict)
import Set exposing (Set)


{-| `fits` is what has to be true so that working it out never faults. `uses` has the functions and types of the program
that it needs, and `declares` what else has to be there for it, by name. `duties` is how many calls have to meet what a
function requires.
-}
type alias Told =
    { text : String, fits : String, uses : Set TypeName, declares : Dict String String, duties : Int }


{-| The types of the program, and why some can't be written. `ruled` has those with an `invariant` of their own. In
what such an `invariant` itself uses, the type can't be the one that keeps it: those are in `loose`. `limited` are the
type variables that only numbers or comparable values can have, with the type that each stands for here. `tests` are
the rules of types written for a value with the name `it`: of an argument with such a type Dafny doesn't look into a
function that is its rule.
-}
type alias Known =
    { types : Dict TypeName TypeDefinition
    , refused : Dict TypeName String
    , ruled : Dict TypeName (List GlobalName)
    , tests : Dict TypeName Told
    , loose : Set TypeName
    , limited : Dict Int String
    , unequal : Set TypeName
    , functional : Set TypeName
    }



-- TEXTS


plain : String -> Told
plain text =
    { text = text, fits = "true", uses = Set.empty, declares = Dict.empty, duties = 0 }


both : String -> String -> String
both first second =
    if first == "true" then
        second

    else if second == "true" then
        first

    else
        "(" ++ first ++ " && " ++ second ++ ")"


{-| What is made of several, which are all worked out.
-}
joined : (List String -> String) -> List Told -> Told
joined make parts =
    { text = make (List.map .text parts)
    , fits = parts |> List.map .fits |> List.foldr both "true"
    , uses = parts |> List.map .uses |> List.foldl Set.union Set.empty
    , declares = parts |> List.map .declares |> List.foldl Dict.union Dict.empty
    , duties = parts |> List.map .duties |> List.sum
    }


all : List (Result String value) -> Result String (List value)
all =
    List.foldr (Result.map2 (::)) (Ok [])



-- NAMES


{-| A name with its module, which no other has. Dafny allows letters, digits, `_` and `'`.
-}
nameOf : GlobalName -> String
nameOf { home, name } =
    String.join "_" (home.name ++ [ readable name ])


readable : String -> String
readable name =
    if String.all (\letter -> Char.isAlphaNum letter && Char.toCode letter < 128) name then
        name

    else
        let
            written letter =
                if letter == '_' then
                    "__"

                else if Char.isAlphaNum letter && Char.toCode letter < 128 then
                    String.fromChar letter

                else
                    "'" ++ String.fromInt (Char.toCode letter) ++ "'"
        in
        String.toList name |> List.map written |> String.concat


{-| A function for every comparable value, written out for texts. Without this it is the one for `Int`.
-}
forTexts : TypeName -> TypeName
forTexts ( home, name ) =
    ( home, "text " ++ name )


{-| A type among the functions that are written out.
-}
nodeOf : GlobalName -> TypeName
nodeOf { home, name } =
    typeName { home = home, name = "type " ++ name }



-- WHAT IS KNOWN


{-| `ruled` has the types with an `invariant` of their own.
-}
knownOf : Dict TypeName (List GlobalName) -> List TypeDefinition -> Known
knownOf ruled definitions =
    let
        types =
            definitions |> List.map (\definition -> ( typeName definition.name, definition )) |> Dict.fromList

        partsOf { cases } =
            List.concatMap Tuple.second cases

        isUnknown definition =
            isHidden definition && not (isBuiltIn definition.name)

        functional =
            spread types (partsOf >> List.any hasFunction) Set.empty

        known =
            { types = types
            , refused = Dict.empty
            , ruled = ruled
            , tests = Dict.empty
            , loose = Set.empty
            , limited = Dict.empty
            , unequal =
                spread types (\one -> isUnknown one || List.any hasOwnEquality (partsOf one)) Set.empty
            , functional = functional
            }

        withValue =
            inhabited types Set.empty

        reasonAgainst name definition =
            if isHidden definition then
                Nothing

            else if not (Set.member name withValue) then
                Just (definition.name.name ++ " is not written out, because no first value of it is found")

            else if List.any (throughFunctions types name) (partsOf definition) then
                Just (definition.name.name ++ " is not written out, because it holds functions of itself")

            else
                Nothing
    in
    { known
        | refused =
            types
                |> Dict.map reasonAgainst
                |> Dict.toList
                |> List.filterMap (\( name, reason ) -> reason |> Maybe.map (Tuple.pair name))
                |> Dict.fromList
    }


{-| Those for which this holds, and then those that have such a type in them.
-}
spread : Dict TypeName TypeDefinition -> (TypeDefinition -> Bool) -> Set TypeName -> Set TypeName
spread types holds found =
    let
        hasFound { cases } =
            cases
                |> List.concatMap Tuple.second
                |> List.any (namesIn >> List.any (\name -> Set.member name found))

        next =
            types |> Dict.filter (\_ definition -> holds definition || hasFound definition) |> Dict.keys |> Set.fromList
    in
    if next == found then
        found

    else
        spread types holds (Set.union found next)


{-| Dafny wants to see a first value of each type: each of these would need another one before it.
-}
inhabited : Dict TypeName TypeDefinition -> Set TypeName -> Set TypeName
inhabited types found =
    let
        hasValue kind =
            case kind of
                Named name arguments ->
                    isBuiltIn name
                        || not (Dict.member (typeName name) types)
                        || (Set.member (typeName name) found && (isEmptyAlready name || List.all hasValue arguments))

                Tuple items ->
                    List.all hasValue items

                Record fields _ ->
                    List.all hasValue (Dict.values fields)

                _ ->
                    True

        -- As `Nothing`, which needs no value of what a `Maybe` holds.
        isEmptyAlready name =
            Dict.get (typeName name) types
                |> Maybe.map (.cases >> List.any (Tuple.second >> List.isEmpty))
                |> Maybe.withDefault False

        isMade definition =
            isHidden definition || List.any (Tuple.second >> List.all hasValue) definition.cases

        next =
            types |> Dict.filter (\_ definition -> isMade definition) |> Dict.keys |> Set.fromList
    in
    if next == found then
        found

    else
        inhabited types next


throughFunctions : Dict TypeName TypeDefinition -> TypeName -> Type -> Bool
throughFunctions types name kind =
    case kind of
        Function _ _ ->
            Set.member name (reachedFrom types (namesIn kind) Set.empty)

        Named _ items ->
            List.any (throughFunctions types name) items

        Tuple items ->
            List.any (throughFunctions types name) items

        Record fields _ ->
            List.any (throughFunctions types name) (Dict.values fields)

        _ ->
            False


{-| The name of a type in here that runs what it holds, such as a decoder. To Dafny a function that it is given never
faults, and it can't see one in there.
-}
runs : Known -> Type -> Maybe String
runs known kind =
    let
        isRunning name =
            case Dict.get name known.types of
                Just definition ->
                    isHidden definition && not (List.isEmpty definition.parameters || isContainer definition.name)

                Nothing ->
                    False
    in
    reachable known [ kind ] |> Set.toList |> List.filter isRunning |> List.head |> Maybe.map Tuple.second


isContainer : GlobalName -> Bool
isContainer { home, name } =
    String.startsWith "elm/core@" home.package && List.member name [ "Dict", "Set", "Array", "JsArray", "List" ]


{-| These types, and those of which they are made.
-}
reachable : Known -> List Type -> Set TypeName
reachable { types } kinds =
    reachedFrom types (List.concatMap namesIn kinds) Set.empty


reachedFrom : Dict TypeName TypeDefinition -> List TypeName -> Set TypeName -> Set TypeName
reachedFrom types names found =
    case names of
        [] ->
            found

        name :: rest ->
            if Set.member name found then
                reachedFrom types rest found

            else
                let
                    parts =
                        Dict.get name types
                            |> Maybe.map (.cases >> List.concatMap Tuple.second >> List.concatMap namesIn)
                            |> Maybe.withDefault []
                in
                reachedFrom types (parts ++ rest) (Set.insert name found)


namesIn : Type -> List TypeName
namesIn =
    globalNamesIn >> List.map typeName


globalNamesIn : Type -> List GlobalName
globalNamesIn kind =
    case kind of
        Named name arguments ->
            name :: List.concatMap globalNamesIn arguments

        Function argument result ->
            globalNamesIn argument ++ globalNamesIn result

        Tuple items ->
            List.concatMap globalNamesIn items

        Record fields _ ->
            List.concatMap globalNamesIn (Dict.values fields)

        _ ->
            []


isLibrary : GlobalName -> Bool
isLibrary { home } =
    String.startsWith "elm/" home.package || String.startsWith "elm-explorations/" home.package


{-| One that .NET or the compiler provides has no cases, or one that stands for nothing: with that in Dafny, all its
values would be equal. Dafny is told nothing of it.
-}
isHidden : { kind | name : GlobalName, cases : List ( Case, List Type ) } -> Bool
isHidden { name, cases } =
    let
        isVariable kind =
            case kind of
                Variable _ ->
                    True

                _ ->
                    False

        standsForNothing =
            case cases of
                [ ( only, parts ) ] ->
                    only.name == name.name && List.all isVariable parts

                _ ->
                    List.isEmpty cases
    in
    List.isEmpty cases || (isLibrary name && (standsForNothing || name.name == "Never"))


{-| Dafny has its own of these, or the prelude does.
-}
isBuiltIn : GlobalName -> Bool
isBuiltIn { home, name } =
    String.startsWith "elm/core@" home.package
        && List.member ( home.name, name )
            [ ( [ "Basics" ], "Int" )
            , ( [ "Basics" ], "Bool" )
            , ( [ "List" ], "List" )
            , ( [ "String" ], "String" )
            , ( [ "Char" ], "Char" )
            ]



-- EQUALITY


type Equality
    = Same
    | Unknown
    | Fault


{-| What `==` says of two values. It faults for functions. Of `Float`, where not every number equals itself, of
elm/core's containers, which can have the same items in two ways, and of all that Dafny is told nothing of, nothing is
known.
-}
equalityOf : Known -> Type -> Equality
equalityOf known kind =
    let
        names =
            namesIn kind

        isIn set =
            List.any (\name -> Set.member name set) names
    in
    if hasFunction kind || isIn known.functional then
        Fault

    else if hasOwnEquality kind || isIn known.unequal || List.any (isElsewhere known) (globalNamesIn kind) then
        Unknown

    else
        Same


{-| A type that no module of the program declares, as one of a library's own.
-}
isElsewhere : Known -> GlobalName -> Bool
isElsewhere { types } name =
    not (isBuiltIn name || Dict.member (typeName name) types)


hasFunction : Type -> Bool
hasFunction kind =
    case kind of
        Function _ _ ->
            True

        Named _ items ->
            List.any hasFunction items

        Tuple items ->
            List.any hasFunction items

        Record fields _ ->
            List.any hasFunction (Dict.values fields)

        _ ->
            False


hasOwnEquality : Type -> Bool
hasOwnEquality kind =
    case kind of
        Named { home, name } items ->
            (String.startsWith "elm/core@" home.package && List.member name [ "Float", "Dict", "Set", "Array" ])
                || List.any hasOwnEquality items

        Tuple items ->
            List.any hasOwnEquality items

        Record fields _ ->
            List.any hasOwnEquality (Dict.values fields)

        _ ->
            False



-- TYPES


{-| The types with an `invariant` of their own in this one.
-}
ruledIn : Known -> Type -> List TypeName
ruledIn known kind =
    namesIn kind |> List.filter (\name -> Dict.member name known.ruled)


variablesIn : Type -> Set Int
variablesIn kind =
    let
        ofAll =
            List.map variablesIn >> List.foldl Set.union Set.empty
    in
    case kind of
        Variable number ->
            Set.singleton number

        Named _ items ->
            ofAll items

        Function from to ->
            ofAll [ from, to ]

        Tuple items ->
            ofAll items

        Record fields rest ->
            ofAll (Dict.values fields ++ (rest |> Maybe.map (Variable >> List.singleton) |> Maybe.withDefault []))

        _ ->
            Set.empty


{-| The type variables of what functions take.
-}
takenIn : Type -> List Int
takenIn kind =
    case kind of
        Function from to ->
            Set.toList (variablesIn from) ++ takenIn to

        Named _ items ->
            List.concatMap takenIn items

        Tuple items ->
            List.concatMap takenIn items

        Record fields _ ->
            List.concatMap takenIn (Dict.values fields)

        _ ->
            []


{-| The type of all values, also those that break an `invariant` of its own.
-}
everyOf : Known -> GlobalName -> String
everyOf known name =
    if Dict.member (typeName name) known.ruled then
        nameOf name ++ "'"

    else
        nameOf name


textOf : Known -> Type -> Result String Told
textOf known =
    textWith known []


{-| A type under the names that a signature has for it: `rules` says where one with an `invariant` is.
-}
textWith : Known -> List Rule -> Type -> Result String Told
textWith known rules kind =
    let
        under wanted =
            rules |> List.filterMap wanted

        held =
            rules
                |> List.filterMap
                    (\rule ->
                        case rule of
                            Holds name count ->
                                if Set.member (typeName name) known.loose then
                                    Nothing

                                else
                                    Just ( name, count )

                            _ ->
                                Nothing
                    )

        item index rule =
            case rule of
                InItem at inner ->
                    justWhen (at == index) inner

                _ ->
                    Nothing

        argument index rule =
            case rule of
                InArgument at inner ->
                    justWhen (at == index) inner

                _ ->
                    Nothing

        field label rule =
            case rule of
                InField at inner ->
                    justWhen (at == label) inner

                _ ->
                    Nothing

        input rule =
            case rule of
                InInput inner ->
                    Just inner

                _ ->
                    Nothing

        output rule =
            case rule of
                InOutput inner ->
                    Just inner

                _ ->
                    Nothing

        each place kinds =
            kinds |> List.indexedMap (\index one -> textWith known (under (place index)) one) |> all

        base =
            case kind of
                Variable number ->
                    Dict.get number known.limited
                        |> Maybe.withDefault ("a" ++ String.fromInt number)
                        |> plain
                        |> Ok

                Function from to ->
                    Result.map2 (arrow (from == Unit))
                        (textWith known (under input) from)
                        (textWith known (under output) to)

                Unit ->
                    Ok (plain "()")

                Tuple items ->
                    each item items |> Result.map (joined (\texts -> "(" ++ String.join ", " texts ++ ")"))

                Record fields Nothing ->
                    Dict.toList fields
                        |> List.map (\( label, one ) -> textWith known (under (field label)) one)
                        |> all
                        |> Result.map (recordText (Dict.keys fields))

                Record _ (Just _) ->
                    Err "a function for every record with some fields is not written out yet"

                Poison _ ->
                    Err "its type is not known"

                Named name arguments ->
                    if isProgram name && List.any isNamed (under (argument 0)) then
                        Err "what a program is given at its start comes from outside, where nothing checks a rule"

                    else
                        each argument arguments |> Result.andThen (named known name)
    in
    if List.isEmpty held then
        base

    else
        let
            strict =
                { known | loose = Set.empty }

            needed kept =
                if Set.isEmpty known.loose || Result.map .text (textWith strict inside kind) == Ok kept.text then
                    strict

                else
                    known

            -- What it is without the names of the whole.
            inside =
                List.filter (isOfWhole >> not) rules
        in
        Result.map (\kept -> keeping (needed kept) held kept) base


isProgram : GlobalName -> Bool
isProgram name =
    name.name == "Program" && isLibrary name


isOfWhole : Rule -> Bool
isOfWhole rule =
    case rule of
        Holds _ _ ->
            True

        _ ->
            False


{-| Whether it is about something at all, and not about a value that isn't there.
-}
isNamed : Rule -> Bool
isNamed rule =
    case rule of
        Given _ ->
            False

        InField _ inner ->
            isNamed inner

        InItem _ inner ->
            isNamed inner

        InArgument _ inner ->
            isNamed inner

        InInput inner ->
            isNamed inner

        InOutput inner ->
            isNamed inner

        _ ->
            True


{-| To Dafny, `()` in front of an arrow is no argument at all.
-}
arrow : Bool -> Told -> Told -> Told
arrow isOfUnit from to =
    joined
        (\_ ->
            if isOfUnit then
                "((()) -> " ++ to.text ++ ")"

            else
                "(" ++ from.text ++ " -> " ++ to.text ++ ")"
        )
        [ from, to ]


justWhen : Bool -> value -> Maybe value
justWhen isSo value =
    if isSo then
        Just value

    else
        Nothing


{-| The values of a type that keep the rules of these names.
-}
keeping : Known -> List ( GlobalName, Int ) -> Told -> Told
keeping known names base =
    let
        name =
            (List.map (Tuple.first >> nameOf) names ++ List.map looseName (Set.toList known.loose))
                |> String.join "'"

        looseName ( ( _, home ), one ) =
            "without_" ++ String.join "_" (home ++ [ readable one ])

        tests =
            List.concatMap (\( one, count ) -> testsOf one count) names
    in
    { base | text = name } |> keepingIn (subset known name "" base.text tests) name


{-| With this type among what is declared.
-}
keepingIn : Told -> String -> Told -> Told
keepingIn kind name told =
    { told
        | uses = Set.union kind.uses told.uses
        , declares = Dict.union kind.declares told.declares |> Dict.insert name kind.text
    }


{-| The functions that ask whether a value keeps the rules of a name.
-}
testsOf : GlobalName -> Int -> List GlobalName
testsOf { home, name } count =
    List.range 1 count
        |> List.map (\number -> "$rule/" ++ name ++ ".invariant" ++ String.fromInt number)
        |> List.map (\test -> { home = home, name = test })


subset : Known -> String -> String -> String -> List GlobalName -> Told
subset known name given base tests =
    let
        written test =
            case Dict.get (typeName test) known.tests of
                Just told ->
                    { told
                        | text = both told.fits told.text
                        , fits = "true"
                        , uses = Set.insert (typeName test) told.uses
                    }

                Nothing ->
                    let
                        called =
                            plain (nameOf test ++ "(it)")
                    in
                    { called | uses = Set.singleton (typeName test) }
    in
    List.map written tests
        |> joined
            (\texts ->
                String.concat
                    [ "type ", name, given, " = it: ", base, " | ", String.join " && " texts, " witness *" ]
            )


{-| A record is written as one of Dafny's own data with a parameter for the type of each field.
-}
recordData : List String -> Told
recordData labels =
    let
        name =
            String.join "'" ("Record" :: List.map readable labels)

        given =
            labels |> List.indexedMap (\index _ -> "f" ++ String.fromInt index)

        fields =
            List.map2 (\label kind -> fieldName label ++ ": " ++ kind) labels given

        told =
            plain name
    in
    { told
        | declares =
            Dict.singleton name
                (String.concat
                    [ "datatype "
                    , name
                    , between (List.map ((++) "+") given)
                    , " = "
                    , name
                    , "("
                    , String.join ", " fields
                    , ")"
                    ]
                )
    }


fieldName : String -> String
fieldName label =
    readable label ++ "'"


recordText : List String -> List Told -> Told
recordText labels kinds =
    let
        data =
            recordData labels
    in
    joined
        (\texts ->
            case texts of
                name :: given ->
                    name ++ between given

                [] ->
                    ""
        )
        (data :: kinds)


between : List String -> String
between texts =
    if List.isEmpty texts then
        ""

    else
        "<" ++ String.join ", " texts ++ ">"


named : Known -> GlobalName -> List Told -> Result String Told
named known name arguments =
    let
        written =
            if isBuiltIn name then
                case name.name of
                    "Bool" ->
                        "bool"

                    "String" ->
                        "Text"

                    other ->
                        other

            else if Set.member (typeName name) known.loose then
                nameOf name ++ "'"

            else
                nameOf name

        whole =
            joined (\texts -> written ++ between texts) arguments
    in
    if isBuiltIn name then
        Ok whole

    else
        case ( Dict.get (typeName name) known.refused, Dict.member (typeName name) known.types ) of
            ( Just reason, _ ) ->
                Err reason

            ( Nothing, True ) ->
                Ok { whole | uses = Set.insert (nodeOf name) whole.uses }

            ( Nothing, False ) ->
                if isLibrary name then
                    Ok
                        { whole
                            | declares =
                                Dict.insert (nameOf name) (hidden name (List.length arguments)) whole.declares
                        }

                else
                    Err (name.name ++ " is not written out yet")


{-| A type of which Dafny is told nothing but that it is there.
-}
hidden : GlobalName -> Int -> String
hidden name count =
    let
        sign =
            if onlyGives name then
                "+a"

            else
                "!a"
    in
    "type " ++ nameOf name ++ between (List.range 1 count |> List.map (\number -> sign ++ String.fromInt number))


{-| A `Program` takes its flags, and a `Router` messages: one for a `Line` is none for every record.
-}
onlyGives : GlobalName -> Bool
onlyGives { name } =
    List.member name [ "List", "Cmd", "Sub", "Task", "Decoder", "Array", "JsArray", "Generator" ]


{-| A part of a case has the name of the case and its number, such as `Node_0`.
-}
declaration : Known -> TypeDefinition -> Result String Told
declaration known ({ name, parameters, cases, partRules } as definition) =
    let
        variables =
            List.map (\{ id } -> "a" ++ String.fromInt id) parameters

        taken =
            List.concatMap Tuple.second cases |> List.concatMap takenIn |> Set.fromList

        given mark =
            between (List.map ((++) mark) variables)

        -- Dafny has to know of a parameter that functions inside take.
        declaredWith =
            parameters
                |> List.map
                    (\{ id } ->
                        if Set.member id taken then
                            "!a" ++ String.fromInt id

                        else
                            "+a" ++ String.fromInt id
                    )
                |> between

        part constructor rules index kind =
            textWith known
                (rules
                    |> List.filterMap
                        (\rule ->
                            case rule of
                                InItem at inner ->
                                    justWhen (at == index) inner

                                _ ->
                                    Nothing
                        )
                )
                kind
                |> Result.map
                    (\told -> { told | text = constructor ++ "_" ++ String.fromInt index ++ ": " ++ told.text })

        written ( constructor, kinds ) rules =
            List.indexedMap (part constructor.name rules) kinds
                |> all
                |> Result.map
                    (joined
                        (\texts ->
                            if List.isEmpty texts then
                                constructor.name

                            else
                                constructor.name ++ "(" ++ String.join ", " texts ++ ")"
                        )
                    )

        everyRule =
            partRules ++ List.repeat (List.length cases - List.length partRules) []

        own =
            Dict.get (typeName name) known.ruled |> Maybe.withDefault []

        datatype mark =
            List.map2 written cases everyRule
                |> all
                |> Result.map
                    (joined
                        (\texts ->
                            String.concat
                                [ "datatype ", nameOf name, mark, declaredWith, " = ", String.join " | " texts ]
                        )
                    )
    in
    if isHidden definition then
        Ok (plain (hidden name (List.length parameters)))

    else if List.isEmpty own then
        datatype ""

    else
        datatype "'"
            |> Result.map
                (\told ->
                    joined (String.join "\n")
                        [ told, subset known (nameOf name) (given "") (nameOf name ++ "'" ++ given "") own ]
                )
