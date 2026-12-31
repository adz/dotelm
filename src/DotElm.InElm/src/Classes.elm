module Classes exposing (Request, write)

{-| Writes a program of plain methods as the text of a .NET assembly.

Each class starts with `.class`, its attributes as .NET's number, how many types it is generic in, and its name. What
follows belongs to it: `.extends`, `.implements`, `.needs` with what a type it is generic in has to be, `.field`, and
`.method` with its attributes, how it is compiled, how many types it is generic in and its name. After a method come the
types that it takes and returns, and its instructions, as `Instructions` has them. `.property` makes the method before
it the one that reads a property, and `.required` the one that sets the last property, which whoever makes an object
has to do. Such a method returns `init`: nothing, and only a new object has it called. `.source` is the file that the
lines of the methods after it are in.

-}

import Array exposing (Array)
import Checked exposing (Constraint(..), GlobalName, ModuleId, Scheme, Type(..), TypeName, VariableInfo, typeName)
import Core exposing (Parameter, RecordAlias)
import Dict exposing (Dict)
import Flat exposing (Method)
import Flattening exposing (Layout)
import Instructions exposing (Home, Outside)
import Marks
import Naming exposing (Names, generic, homeName, recordName, typeText)
import Reached exposing (Reached)
import Set exposing (Set)
import Syntax exposing (Range)


{-| `roots` are what .NET code can use, and `aliases` the names that it may use for records. Of the `hidden` types it
gets values from Elm only. `main` is the program's value, with the type variables of its definition.
-}
type alias Request =
    { roots : List GlobalName
    , aliases : List RecordAlias
    , hidden : Set TypeName
    , main : Maybe ( GlobalName, List VariableInfo )
    }


type alias Env =
    { outside : Outside
    , schemes : Dict String Scheme
    , program : Flattening.Program
    , methods : Dict Int Method
    , sites : Dict ( String, List String ) (Array Range)
    , homes : Dict ( String, List String ) Home
    , roots : Set TypeName
    , hidden : Set TypeName
    , known : Naming.Known
    }


{-| Otherwise, what the program needs and nothing outside provides, or not with the types that Elm says.
-}
write :
    Request
    -> Outside
    -> Dict String Scheme
    -> Dict ( String, List String ) Home
    -> Flattening.Program
    -> Result (List String) String
write request outside schemes homes program =
    let
        isOutside name =
            Dict.member name outside.classes || isBasic name

        reached =
            Reached.inside
                isOutside
                (Naming.inClass outside.classes program.types Dict.empty [])
                program.types
                program.methods

        env =
            { outside = outside
            , schemes = schemes
            , program = program
            , methods = program.methods |> List.map (\called -> ( called.id, called )) |> Dict.fromList
            , sites = homes |> Dict.map (\_ { sites } -> Array.fromList sites)
            , homes = homes
            , roots = request.roots |> List.map typeName |> Set.fromList
            , hidden = request.hidden
            , known = reached.known
            }

        types =
            Set.toList reached.types |> List.filterMap (\name -> Dict.get name program.types)

        -- One that the rest of the program has no classes for is in nothing that .NET code can call.
        aliases =
            request.aliases |> List.filter (\{ fields } -> Reached.has isOutside reached (Record fields Nothing))

        problems =
            Dict.keys reached.uses
                |> List.filterMap (\view -> Dict.get view schemes |> Instructions.problem outside program.types view)
    in
    if List.isEmpty problems then
        Ok (assembly request env reached types aliases)

    else
        Err problems


assembly : Request -> Env -> Reached -> List Layout -> List RecordAlias -> String
assembly request env reached types aliases =
    [ Dict.toList reached.known
        |> List.map (\( text, number ) -> ".type " ++ number ++ " " ++ text)
    , Set.toList reached.labels |> List.concatMap label
    , Set.toList reached.records |> List.concatMap record
    , Instructions.write (methodText env) env.outside env.schemes env.homes env.known env.program
        |> homeClasses env (List.map (.info >> .name) types ++ List.map .name aliases)
    , types |> List.concatMap (custom env)
    , aliases |> List.concatMap (alias env)
    , Set.toList reached.closures
        |> List.filterMap (\id -> Dict.get id env.methods)
        |> List.concatMap (closure env 0)
    , env.program.methods
        |> List.filter (\called -> isStored called && not (List.isEmpty called.keys))
        |> List.concatMap (storage env)
    , image env request reached
    ]
        |> List.concat
        |> String.join "\n"


isBasic : TypeName -> Bool
isBasic ( ( package, _ ), name ) =
    String.startsWith "elm/core@" package && List.member name [ "Int", "Float", "Bool", "Char", "String", "List" ]


isStored : Method -> Bool
isStored called =
    called.isTop && List.isEmpty called.parameters


hasAccessor : Method -> Bool
hasAccessor called =
    isStored called && (called.delayed || not (List.isEmpty called.keys))


inClass : Env -> List Type -> Names
inClass env =
    Naming.inClass env.outside.classes env.program.types env.known


inMethod : Env -> List Type -> Names
inMethod env =
    Naming.inMethod env.outside.classes env.program.types env.known



-- PARTS


class : Int -> Int -> String -> String
class attributes count name =
    ".class " ++ String.fromInt attributes ++ " " ++ String.fromInt count ++ " " ++ name


field : Int -> String -> String -> String
field attributes kind name =
    ".field " ++ String.fromInt attributes ++ " " ++ kind ++ " " ++ name


{-| `compiled` is .NET's number for how it is compiled: 8 is never inlined, and 256 is inlined where possible.
-}
type alias Signature =
    { attributes : Int, compiled : Int, count : Int, name : String, takes : List String, returns : String }


method : Signature -> List String -> List String
method { attributes, compiled, count, name, takes, returns } code =
    (".method "
        ++ (List.map String.fromInt [ attributes, compiled, count ] |> String.join " ")
        ++ " "
        ++ name
    )
        :: (".takes " ++ String.join ";" takes)
        :: (".returns " ++ returns)
        :: code


{-| A method that a class has in place of the one of the class it extends.
-}
overriding : String -> List String -> String -> List String -> List String
overriding name takes returns =
    method { attributes = 198, compiled = 0, count = 0, name = name, takes = takes, returns = returns }


constructor : Int -> List String -> List String -> List String
constructor attributes takes =
    method { attributes = attributes, compiled = 0, count = 0, name = ".ctor", takes = takes, returns = "void" }


{-| Fields, and the constructor that sets them in their order after what `first` does.
-}
fieldsOf : { fields : Int, constructor : Int } -> String -> List ( String, String ) -> List String -> List String
fieldsOf attributes self fields first =
    let
        set index ( name, _ ) =
            [ "ldarg 0", "ldarg " ++ String.fromInt (index + 1), "stfld " ++ self ++ "::" ++ name ]
    in
    List.map (\( name, kind ) -> field attributes.fields kind name) fields
        ++ constructor attributes.constructor
            (List.map Tuple.second fields)
            (".locals " :: first ++ (List.indexedMap set fields |> List.concat) ++ [ "ret" ])


{-| A static field that holds the only value there is of a class.
-}
only : Int -> String -> String -> List String
only attributes self name =
    field attributes self name
        :: method { attributes = 6161, compiled = 0, count = 0, name = ".cctor", takes = [], returns = "void" }
            [ ".locals ", "newobj " ++ self, "stsfld " ++ self ++ "::" ++ name, "ret" ]


{-| Whether another value has the same in all fields.
-}
same : String -> List ( String, String ) -> List String
same self fields =
    let
        compared ( name, kind ) =
            [ "ldarg 2"
            , "ldarg 0"
            , "ldfld " ++ self ++ "::" ++ name
            , "ldloc 0"
            , "ldfld " ++ self ++ "::" ++ name
            , "call DotElm.Equality::Add<" ++ kind ++ ">"
            , "brfalse >0"
            ]
    in
    [ ".locals " ++ self, "ldarg 1", "isinst " ++ self, "stloc 0", "ldloc 0", "brfalse >0" ]
        ++ List.concatMap compared fields
        ++ [ "ldc.i4 1", "ret", "0:", "ldc.i4 0", "ret" ]
        |> overriding "Same" [ "DotElm.ElmValue", "DotElm.Equality" ] "bool"


show : List String -> List String
show code =
    overriding "Show" [ "DotElm.Display" ] "void" (".locals " :: code ++ [ "ret" ])


shownText : String -> List String
shownText text =
    [ "ldarg 1", "ldstr " ++ text, "call DotElm.Display::Text" ]


{-| What each type has to be that a class or method is generic in: an open record has some labels.
-}
needs : Names -> List Type -> List String
needs names keys =
    let
        need index kind =
            case kind of
                Record fields (Just _) ->
                    Dict.keys fields
                        |> List.map
                            (\name -> ".needs " ++ String.fromInt index ++ " " ++ Naming.labelText names kind name)

                _ ->
                    []
    in
    keys |> List.indexedMap need |> List.concat


own : List a -> List String
own keys =
    keys |> List.indexedMap (\index _ -> "!" ++ String.fromInt index)



-- RECORDS


{-| The interface of every record with this label: how to read it, and how to make a copy with another value.

Every record has its own, so these never run. They have code because .NET's own writer would else leave them out of the
table of source lines.

-}
label : String -> List String
label name =
    let
        never =
            [ ".locals ", "ldnull", "throw" ]

        part called takes returns =
            method { attributes = 454, compiled = 0, count = 0, name = called, takes = takes, returns = returns } never
    in
    class 161 2 ("Has_" ++ name) :: part ("get_" ++ name) [] "!0" ++ part ("with_" ++ name) [ "!0" ] "!1"


record : List String -> List String
record names =
    let
        types =
            own names

        self =
            recordName names ++ generic types

        fields =
            List.map2 Tuple.pair names types

        contract ( name, kind ) =
            "Has_" ++ name ++ "<" ++ kind ++ "," ++ self ++ ">"

        shared ( name, kind ) =
            readRecordField self name ++ [ "call DotElm.Marks::Shared<" ++ kind ++ ">", "pop" ]

        shown index ( name, kind ) =
            [ "ldarg 1"
            , if index == 0 then
                "ldc.i4 1"

              else
                "ldc.i4 0"
            , "ldstr " ++ name
            ]
                ++ readRecordField self name
                ++ [ "call DotElm.Display::Field<" ++ kind ++ ">" ]
    in
    [ class 1048833 (List.length names) (recordName names), ".extends DotElm.ElmPart" ]
        ++ List.map (\one -> ".implements " ++ contract one) fields
        ++ fieldsOf { fields = 6, constructor = 6150 } self fields [ "ldarg 0", "call DotElm.ElmPart::.ctor" ]
        ++ (if List.isEmpty names then
                []

            else
                [ ".names " ++ String.join " " names ]
           )
        ++ same self fields
        ++ overriding "ShareParts" [] "void" (".locals " :: List.concatMap shared fields ++ [ "ret" ])
        ++ show
            (if List.isEmpty names then
                shownText "{}"

             else
                (List.indexedMap shown fields |> List.concat) ++ shownText " }"
            )
        ++ recordProperties self contract fields


readRecordField : String -> String -> List String
readRecordField self name =
    [ "ldarg 0", "ldfld " ++ self ++ "::" ++ name ]


recordProperties : String -> (( String, String ) -> String) -> List ( String, String ) -> List String
recordProperties self contract fields =
    let
        -- Wide records would repeat the same field loads in every setter. Keep small setters direct.
        sharesCopy =
            List.length fields >= 32

        copy =
            if sharesCopy then
                method
                    { attributes = 129, compiled = 0, count = 0, name = "Copy", takes = [], returns = self }
                    (".locals "
                        :: List.concatMap (Tuple.first >> readRecordField self) fields
                        ++ [ "newobj " ++ self, "ret" ]
                    )

            else
                []

        having (( name, kind ) as entry) =
            let
                part called takes returns code =
                    method
                        { attributes = 486, compiled = 0, count = 0, name = called, takes = takes, returns = returns }
                        (".locals " :: code)
                        ++ [ ".overrides " ++ contract entry ++ "::" ++ called ]
            in
            part ("get_" ++ name) [] kind (readRecordField self name ++ [ "ret" ])
                ++ part ("with_" ++ name) [ kind ] self (recordUpdate sharesCopy self name fields)
    in
    copy ++ List.concatMap having fields


recordUpdate : Bool -> String -> String -> List ( String, String ) -> List String
recordUpdate sharesCopy self name fields =
    if sharesCopy then
        [ "ldarg 0", "call " ++ self ++ "::Copy", "dup", "ldarg 1", "stfld " ++ self ++ "::" ++ name, "ret" ]

    else
        fields
            |> List.concatMap
                (\( other, _ ) ->
                    if other == name then
                        [ "ldarg 1" ]

                    else
                        readRecordField self other
                )
            |> (\loads -> loads ++ [ "newobj " ++ self, "ret" ])


{-| A type alias as .NET code sees it: a class whose properties are set by their names. It becomes the record where one
is wanted, and is made of one, so equal records stay one class in the program.
-}
alias : Env -> RecordAlias -> List String
alias env { name, parameters, fields } =
    let
        keys =
            parameters |> List.map (.id >> Variable)

        names =
            inClass env keys

        self =
            Naming.className names name ++ generic (own keys)

        whole =
            recordName (Dict.keys fields) ++ generic (Dict.values fields |> List.map (typeText names))

        kept fieldName =
            self ++ "::" ++ fieldName ++ ".own"

        part called takes returns =
            method
                { attributes = 2182, compiled = 0, count = 0, name = called, takes = takes, returns = returns }

        property ( fieldName, fieldType ) =
            let
                kind =
                    typeText names fieldType
            in
            field 1 kind (fieldName ++ ".own")
                :: part ("get_" ++ fieldName) [] kind (".locals " :: read fieldName ++ [ "ret" ])
                ++ (".property " ++ fieldName)
                :: part ("set_" ++ fieldName)
                    [ kind ]
                    "init"
                    [ ".names value", ".locals ", "ldarg 0", "ldarg 1", "stfld " ++ kept fieldName, "ret" ]
                ++ [ ".required " ]

        convert takes returns code =
            method
                { attributes = 2198
                , compiled = 0
                , count = 0
                , name = "op_Implicit"
                , takes = [ takes ]
                , returns = returns
                }
                (".names record" :: ".locals " :: code ++ [ "ret" ])

        read fieldName =
            [ "ldarg 0", "ldfld " ++ kept fieldName ]

        copied fieldName =
            [ "dup", "ldarg 0", "ldfld " ++ whole ++ "::" ++ fieldName, "stfld " ++ kept fieldName ]
    in
    [ class 1048834 (List.length keys) (Naming.className names name) ]
        ++ (Dict.toList fields |> List.concatMap property)
        ++ constructor 6150 [] [ ".locals ", "ldarg 0", "call object::.ctor", "ret" ]
        ++ convert self whole ((Dict.keys fields |> List.concatMap read) ++ [ "newobj " ++ whole ])
        ++ convert whole self (("newobj " ++ self) :: (Dict.keys fields |> List.concatMap copied))



-- CUSTOM TYPES


custom : Env -> Layout -> List String
custom env layout =
    let
        info =
            layout.info

        names =
            inClass env layout.keys

        name =
            Naming.className names info.name

        self =
            name ++ generic (own layout.keys)

        contents =
            Dict.get (typeName info.name) env.program.contents |> Maybe.andThen (\id -> Dict.get id env.methods)
    in
    [ class 1048706 (List.length layout.keys) name, ".extends DotElm.ElmUnion" ]
        ++ needs names layout.keys
        ++ constructor 6147 [ "int32" ] [ ".locals ", "ldarg 0", "ldarg 1", "call DotElm.ElmUnion::.ctor", "ret" ]
        ++ (contents |> Maybe.map (listed names self layout) |> Maybe.withDefault [])
        ++ List.concatMap (oneCase env names self layout (contents == Nothing)) info.cases


oneCase : Env -> Names -> String -> Layout -> Bool -> ( Core.Case, List Type ) -> List String
oneCase env names parent layout isShown ( case_, kinds ) =
    let
        called =
            Naming.className names layout.info.name ++ "/" ++ case_.name

        self =
            called ++ generic (own layout.keys)

        isHidden =
            Set.member (typeName layout.info.name) env.hidden

        fields =
            kinds |> List.indexedMap (\index kind -> ( "Item" ++ String.fromInt index, typeText names kind ))

        shown ( item, kind ) =
            [ "ldarg 1", "ldarg 0", "ldfld " ++ self ++ "::" ++ item, "call DotElm.Display::Argument<" ++ kind ++ ">" ]
    in
    [ class 1048834 (List.length layout.keys) called, ".extends " ++ parent ]
        ++ needs names layout.keys
        ++ fieldsOf
            -- `Marks` finds values that nobody else can see, and those are changed.
            { fields =
                if List.any .isMarked env.program.methods then
                    6

                else
                    38
            , constructor =
                if isHidden then
                    6147

                else
                    6150
            }
            self
            fields
            [ "ldarg 0", "ldc.i4 " ++ String.fromInt case_.index, "call " ++ parent ++ "::.ctor" ]
        ++ (if List.isEmpty kinds then
                only
                    (if isHidden then
                        51

                     else
                        54
                    )
                    self
                    "Value"

            else
                []
           )
        ++ (if isShown then
                same self fields
                    ++ show (shownText case_.name ++ List.concatMap shown fields)
                    ++ (if List.isEmpty kinds then
                            overriding "get_IsWordy" [] "bool" [ ".locals ", "ldc.i4 0", "ret" ]

                        else
                            []
                       )

            else
                []
           )


{-| A collection is equal, and shown, by what its own function lists.
-}
listed : Names -> String -> Layout -> Method -> List String
listed names self layout listing =
    let
        given =
            case List.map .kind listing.parameters of
                [ Named _ items ] ->
                    List.map2 Tuple.pair items layout.info.parameters
                        |> List.filterMap
                            (\( item, parameter ) ->
                                case item of
                                    Variable id ->
                                        Just ( id, Variable parameter.id )

                                    _ ->
                                        Nothing
                            )
                        |> Dict.fromList

                _ ->
                    Dict.empty

        text =
            Flat.substitute given >> typeText names

        lists =
            "call @" ++ String.fromInt listing.id ++ generic (List.map text listing.keys)

        result =
            text listing.result
    in
    overriding "Same"
        [ "DotElm.ElmValue", "DotElm.Equality" ]
        "bool"
        [ ".locals "
        , "ldarg 2"
        , "ldarg 0"
        , lists
        , "ldarg 1"
        , "castclass " ++ self
        , lists
        , "call DotElm.Equality::Add<" ++ result ++ ">"
        , "ret"
        ]
        ++ show
            [ "ldarg 1"
            , "ldstr " ++ layout.info.name.name
            , "ldarg 0"
            , lists
            , "call DotElm.Display::Contents<" ++ result ++ ">"
            ]



-- FUNCTION VALUES


{-| A class for a method as a function value. One with more arguments than a function class can take gives another that
holds the first few.
-}
closure : Env -> Int -> Method -> List String
closure env level called =
    let
        names =
            inClass env called.keys

        name =
            closureName called level

        self =
            name ++ generic (own called.keys)

        kindOf : Parameter -> String
        kindOf =
            .kind >> typeText names

        held =
            called.captures
                ++ List.take (level * 5) called.parameters
                |> List.indexedMap (\index item -> ( "held" ++ String.fromInt index, kindOf item ))

        waiting =
            List.drop (level * 5) called.parameters

        taken =
            List.take 5 waiting

        rest =
            List.drop 5 waiting

        result =
            rest |> List.foldr (\item to -> Function item.kind to) called.result |> typeText names

        parent =
            functionClass (List.length taken) ++ generic (List.map kindOf taken ++ [ result ])

        given isKept index item =
            ("ldarg " ++ String.fromInt (index + 1))
                :: (if isKept then
                        [ "call DotElm.Marks::Shared<" ++ kindOf item ++ ">" ]

                    else
                        []
                   )

        goesOn =
            if List.isEmpty rest then
                "call @" ++ String.fromInt called.id ++ generic (own called.keys)

            else
                "newobj " ++ closureName called (level + 1) ++ generic (own called.keys)

        -- Whoever uses `Call` may keep what it gives. `Give` is for a caller that keeps nothing of it.
        calling way isKept =
            overriding way
                (List.map kindOf taken)
                result
                (".locals "
                    :: pointAt env called
                    ++ List.concatMap (\( item, _ ) -> [ "ldarg 0", "ldfld " ++ self ++ "::" ++ item ]) held
                    ++ List.concat (List.indexedMap (given isKept) taken)
                    ++ [ goesOn, "ret" ]
                )
                ++ [ namesOf taken ]
    in
    [ class 1048832 (List.length called.keys) name, ".extends " ++ parent, ".source " ++ pathOf env called.home ]
        ++ needs names called.keys
        ++ fieldsOf { fields = 38, constructor = 6150 } self held [ "ldarg 0", "call " ++ parent ++ "::.ctor" ]
        ++ (if List.isEmpty held then
                only 54 self "Instance"

            else
                []
           )
        ++ calling "Call" called.isMarked
        ++ (if called.isMarked && List.isEmpty rest then
                calling "Give" False

            else
                []
           )
        ++ (if List.isEmpty rest then
                []

            else
                closure env (level + 1) called
           )


closureName : Method -> Int -> String
closureName { id } level =
    if level == 0 then
        "^" ++ String.fromInt id

    else
        "^" ++ String.fromInt id ++ "." ++ String.fromInt level


functionClass : Int -> String
functionClass count =
    if count == 1 then
        "DotElm.Fn"

    else
        "DotElm.Fn" ++ String.fromInt count


namesOf : List Parameter -> String
namesOf parameters =
    ".names " ++ (parameters |> List.map .name |> String.join " ")


sitesOf : Env -> Method -> Array Range
sitesOf env { home } =
    Dict.get ( home.package, home.name ) env.sites |> Maybe.withDefault Array.empty


pointAt : Env -> Method -> List String
pointAt env called =
    Instructions.siteOf called.body
        |> Instructions.pointAt (sitesOf env called)
        |> Maybe.map List.singleton
        |> Maybe.withDefault []



-- MODULES


{-| A class for each module, with its functions and values. The types with a name are inside it, so a module of only
types has one too.
-}
homeClasses : Env -> List GlobalName -> List ( ( String, String ), String ) -> List String
homeClasses env types written =
    let
        homes =
            types
                |> List.map (\{ home } -> ( ( homeName home, pathOf env home ), [] ))
                |> Dict.fromList
    in
    written
        |> List.foldr (\( home, text ) -> Dict.update home (Maybe.withDefault [] >> (::) text >> Just)) homes
        |> Dict.toList
        |> List.concatMap (\( ( name, path ), texts ) -> class 1048961 0 name :: (".source " ++ path) :: texts)


{-| The class that a method goes to, and its text there.
-}
methodText : Env -> Method -> Instructions.Written -> ( ( String, String ), String )
methodText env called written =
    ( ( homeName called.home, pathOf env called.home ), methodParts env called written |> String.join "\n" )


methodParts : Env -> Method -> Instructions.Written -> List String
methodParts env called { fields, code } =
    let
        id =
            String.fromInt called.id

        isPublic =
            called.isTop && Set.member (typeName { home = called.home, name = called.name }) env.roots

        name =
            if isPublic then
                called.name ++ ".own"

            else
                called.name

        names =
            inMethod env called.keys

        result =
            typeText names called.result

        about =
            needs names called.keys ++ [ namesOf (called.captures ++ called.parameters) ]

        define short compiled text lines =
            method
                { attributes = 147
                , compiled = compiled
                , count = List.length called.keys
                , name = text
                , takes = List.map (.kind >> typeText names) (called.captures ++ called.parameters)
                , returns = result
                }
                ((".id " ++ short) :: about ++ lines)
    in
    List.map (\( once, kind ) -> field 19 kind once) fields
        ++ (if isStored called then
                (if List.isEmpty called.keys then
                    [ field 19 result name, ".id $" ++ id ]

                 else
                    []
                )
                    ++ define ("@" ++ id) 8 (called.name ++ ".make") code
                    ++ (if List.isEmpty called.keys && called.delayed then
                            field 19 "int32" (called.name ++ ".state")
                                :: define ("@" ++ id ++ ".get") 0 (called.name ++ ".get") (accessor env called)

                        else if hasAccessor called then
                            define ("@" ++ id ++ ".get") 0 name (accessor env called)

                        else
                            []
                       )

            else if called.isTop || called.guarded then
                define ("@" ++ id) 0 name code

            else
                define ("@" ++ id) 256 name code
           )
        ++ (if isPublic then
                published env called

            else
                []
           )


{-| A value that is worked out when first asked for. Of one with one type, only `Start` asks for the first time, on one
thread, so finding the work begun means that the value needs itself.
-}
accessor : Env -> Method -> List String
accessor env called =
    let
        types =
            called.keys |> List.indexedMap (\index _ -> "!!" ++ String.fromInt index) |> generic

        id =
            String.fromInt called.id

        ( state, kept ) =
            if List.isEmpty called.keys then
                ( homeName called.home ++ "::" ++ called.name ++ ".state", "$" ++ id )

            else
                ( "^" ++ id ++ types ++ "::State", "^" ++ id ++ types ++ "::Value" )

        set value =
            [ "ldc.i4 " ++ value, "volatile.", "stsfld " ++ state ]

        begun =
            if List.isEmpty called.keys then
                [ "ldsfld " ++ state, "brfalse >1" ]
                    ++ (Instructions.siteOf called.body
                            |> Instructions.placeText (pathOf env called.home) (sitesOf env called) called
                       )
                    ++ [ "call DotElm.Faults::NeedsItself", "throw", "1:" ]
                    ++ set "1"

            else
                []
    in
    [ ".locals ", "volatile.", "ldsfld " ++ state, "ldc.i4 2", "beq >0" ]
        ++ begun
        ++ [ "call @" ++ id ++ types, "stsfld " ++ kept ]
        ++ set "2"
        ++ [ "0:", "ldsfld " ++ kept, "ret" ]


pathOf : Env -> ModuleId -> String
pathOf env home =
    Dict.get ( home.package, home.name ) env.homes |> Maybe.map .path |> Maybe.withDefault ""


{-| Where a value is kept that is another one for each type.
-}
storage : Env -> Method -> List String
storage env called =
    let
        names =
            inClass env called.keys
    in
    class 1048960 (List.length called.keys) ("^" ++ String.fromInt called.id)
        :: needs names called.keys
        ++ [ field 22 "int32" "State", field 22 (typeText names called.result) "Value" ]


{-| What .NET code outside the program uses: a method or property that starts the program first if nothing has.
-}
published : Env -> Method -> List String
published env called =
    let
        names =
            inMethod env called.keys

        types =
            called.keys |> List.indexedMap (\index _ -> "!!" ++ String.fromInt index) |> generic

        id =
            String.fromInt called.id

        isProperty =
            isStored called && List.isEmpty called.keys

        ( attributes, name ) =
            if isProperty then
                ( 2198, "get_" ++ called.name )

            else
                ( 150, called.name )

        gives =
            if hasAccessor called then
                [ "call @" ++ id ++ ".get" ++ types ]

            else if isStored called then
                [ "ldsfld $" ++ id ]

            else
                (List.indexedMap taken called.parameters |> List.concat) ++ [ "call @" ++ id ++ types ]

        taken index { kind } =
            ("ldarg " ++ String.fromInt index)
                :: (if called.isMarked && Marks.isMarkable kind then
                        -- The caller may use it again.
                        [ "call DotElm.Marks::Shared<" ++ typeText names kind ++ ">" ]

                    else
                        []
                   )
    in
    method
        { attributes = attributes
        , compiled = 0
        , count = List.length called.keys
        , name = name
        , takes = List.map (.kind >> typeText names) called.parameters
        , returns = typeText names called.result
        }
        (needs names called.keys
            ++ [ namesOf called.parameters, ".locals " ]
            ++ pointAt env called
            ++ [ "volatile."
               , "ldsfld Image::state"
               , "brtrue >0"
               , "newobj Image"
               , "callvirt DotElm.ElmImage::Start"
               , "0:"
               ]
            ++ gives
            ++ [ "ret" ]
        )
        ++ (if isProperty then
                [ ".property " ++ called.name ]

            else
                []
           )



-- THE PROGRAM


{-| What a host knows of a program: how to start it, what it needs, and its `main`.
-}
image : Env -> Request -> Reached -> List String
image env request reached =
    let
        gets id =
            case Dict.get id env.methods of
                Just called ->
                    if hasAccessor called then
                        [ "call @" ++ String.fromInt id ++ ".get", "pop" ]

                    else
                        [ "call @" ++ String.fromInt id, "stsfld $" ++ String.fromInt id ]

                Nothing ->
                    []
    in
    [ class 1048833 0 "Image", ".extends DotElm.ElmImage", field 19 "int32" "state" ]
        ++ constructor 6150 [] [ ".locals ", "ldarg 0", "call DotElm.ElmImage::.ctor", "ret" ]
        ++ overriding "Start"
            []
            "void"
            [ ".locals ", "ldarg 0", "ldsflda Image::state", "call DotElm.Host::Start", "ret" ]
        ++ overriding "Fill" [] "void" (".locals " :: List.concatMap gets env.program.values ++ [ "ret" ])
        ++ overriding "get_Needs" [] "DotElm.Need[]" (".locals " :: services env reached ++ [ "ret" ])
        ++ overriding "get_Main" [] "object" (".locals " :: main env request ++ [ "ret" ])


services : Env -> Reached -> List String
services env reached =
    let
        needed =
            Dict.toList reached.uses
                |> List.concatMap
                    (\( view, use ) ->
                        Dict.get view env.outside.functions
                            |> Maybe.map .needs
                            |> Maybe.withDefault []
                            |> List.map (\service -> ( view, service, use ))
                    )

        one index ( view, service, use ) =
            [ "dup"
            , "ldc.i4 " ++ String.fromInt index
            , "ldtoken " ++ service
            , "call System.Type::GetTypeFromHandle"
            , "ldstr " ++ (String.split " " view |> List.reverse |> List.head |> Maybe.withDefault view)
            , "ldstr " ++ pathOf env use.home ++ " " ++ homeName use.home ++ "." ++ use.owner
            , "ldc.i8 "
                ++ Instructions.packed
                    (Dict.get ( use.home.package, use.home.name ) env.sites |> Maybe.withDefault Array.empty)
                    use.site
            , "newobj DotElm.Need"
            , "stelem DotElm.Need"
            ]
    in
    [ "ldc.i4 " ++ String.fromInt (List.length needed), "newarr DotElm.Need" ]
        ++ (needed |> List.indexedMap one |> List.concat)


{-| A type that nothing decides, such as the error of a task that cannot fail, can be anything.
-}
main : Env -> Request -> List String
main env request =
    let
        found ( name, variables ) =
            env.program.methods
                |> List.filter (\called -> called.isTop && called.home == name.home && called.name == name.name)
                |> List.head
                |> Maybe.map (Tuple.pair variables)
    in
    case request.main |> Maybe.andThen found of
        Just ( variables, called ) ->
            let
                names =
                    inMethod env []

                basic name =
                    Named { home = { package = "elm/core@1.0.5", name = [ "Basics" ] }, name = name } []

                anything key =
                    case key of
                        Variable variableId ->
                            case List.filter (.id >> (==) variableId) variables |> List.map .constraint of
                                [ Number ] ->
                                    ( variableId, basic "Int" )

                                [ Comparable ] ->
                                    ( variableId, basic "Int" )

                                [ Appendable ] ->
                                    ( variableId, basic "String" )

                                [ CompAppend ] ->
                                    ( variableId, basic "String" )

                                _ ->
                                    ( variableId, Unit )

                        _ ->
                            ( -1, Unit )

                given =
                    called.keys |> List.map anything |> Dict.fromList

                result =
                    Flat.substitute given called.result |> typeText names

                id =
                    String.fromInt called.id
            in
            (if hasAccessor called then
                "call @" ++ id ++ ".get" ++ generic (List.map (Flat.substitute given >> typeText names) called.keys)

             else
                "ldsfld $" ++ id
            )
                :: (if List.member result [ "int64", "float64", "bool", "System.Text.Rune", "DotElm.Unit" ] then
                        [ "box " ++ result ]

                    else
                        []
                   )

        Nothing ->
            [ "ldnull" ]
