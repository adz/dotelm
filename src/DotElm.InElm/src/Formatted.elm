module Formatted exposing (answer, docPages, withoutImports)

{-| Formats files, and checks that each one still means the same.
-}

import Catalog exposing (Catalog)
import Commented
import ForeignSyntax
import Layout
import Lexing exposing (Comment(..), CommentKind(..))
import Messages
import Numbers
import Offered
import Parsing
import Project exposing (Written)
import Set exposing (Set)
import Syntax exposing (..)
import Told


{-| The answers that need no libraries: formatting, conversion, notices and
the messages of a grammar.
-}
answer :
    List String
    -> List String
    -> List ( String, String )
    -> Maybe (Result (List String) String)
answer options words files =
    case words of
        [ "formatted" ] ->
            Just (files |> List.map formatted |> formatLines |> Ok)

        [ "messages" ] ->
            Just (files |> List.map messages |> formatLines |> Ok)

        "converted" :: direction ->
            Just (convertedAnswer options direction files)

        [ "notices" ] ->
            Just
                (Ok
                    (String.join "\n"
                        (Commented.noticesUnder (List.member "--last-import-counts" options) files)
                    )
                )

        _ ->
            Nothing


convertedAnswer :
    List String
    -> List String
    -> List ( String, String )
    -> Result (List String) String
convertedAnswer options direction files =
    let
        asks flag =
            List.member flag options
                || List.member flag direction
                || List.member (String.dropLeft 2 flag) direction
    in
    case ( asks "--to-comments", asks "--from-comments" ) of
        ( True, False ) ->
            Commented.converted True files

        ( False, True ) ->
            Commented.converted False files

        _ ->
            Err [ "dotelm convert (--to-comments | --from-comments) (--project DIR | FILE ... | --stdin)" ]


formatLine : String -> String -> String -> String
formatLine path kind payload =
    String.join "\t" [ "file", Told.escaped path, kind, Told.escaped payload ]


formatLines : List String -> String
formatLines lines =
    case lines of
        [] ->
            ""

        _ ->
            String.join "\n" lines ++ "\n"


{-| A file is left as it is when the new text would lose a comment or mean something else.
-}
formatted : ( String, String ) -> String
formatted ( path, written ) =
    let
        report =
            Parsing.parse written
    in
    if List.isEmpty report.errors then
        let
            ( text, made ) =
                settled 3 written report
        in
        if List.isEmpty made.errors && meansSame written report text made then
            formatLine path "text" text

        else if List.length report.comments /= List.length made.comments then
            formatLine path "left" "a comment is at a place where it would be lost"

        else
            formatLine path "left" "it would mean something else"

    else
        formatLine path "problem" (Commented.errorText Nothing report.errors)


{-| The Elm module that a grammar of messages makes, as `dotelm format` leaves it, or what is wrong and on which line.
-}
messages : ( String, String ) -> String
messages ( source, grammar ) =
    case Messages.made source grammar of
        Ok ( name, text ) ->
            formatLine name "text" (settled 3 text (Parsing.parse text) |> Tuple.first)

        Err problem ->
            formatLine source "problem" $"{problem.line}: {problem.text}"


{-| The code that a library wrote for a type, laid out, without its imports.
-}
withoutImports : String -> String
withoutImports code =
    settled 3 code (Parsing.parse code)
        |> Tuple.first
        |> String.lines
        |> List.filter (\line -> not (String.startsWith "import " line || String.startsWith "module " line))
        |> String.join "\n"
        |> String.trim


{-| Lays out its own result again until nothing changes, so that formatting a file twice is the same as once.
-}
settled : Int -> String -> Parsing.Report -> ( String, Parsing.Report )
settled remaining written report =
    let
        text =
            Layout.laidOut written report
    in
    if text == written then
        ( written, report )

    else
        let
            made =
                Parsing.parse text
        in
        if remaining <= 1 || not (List.isEmpty made.errors) then
            ( text, made )

        else
            settled (remaining - 1) text made


meansSame : String -> Parsing.Report -> String -> Parsing.Report -> Bool
meansSame beforeText before afterText after =
    meansTree beforeText before == meansTree afterText after


meansTree : String -> Parsing.Report -> String
meansTree source report =
    String.concat
        [ meansHeader report.header
        , meansImports report.imports
        , meansList (meansLocated (ForeignSyntax.importText >> meansAtom)) report.foreignImports
        , meansList (meansLocated meansDeclaration) report.declarations
        , meansCommentKinds report.comments
        , meansLineComments report.comments
        , meansDocuments source report
        ]


meansAtom : String -> String
meansAtom value =
    String.fromInt (String.length value) ++ ":" ++ value


meansMaybe : (item -> String) -> Maybe item -> String
meansMaybe one value =
    case value of
        Just item ->
            "j" ++ one item

        Nothing ->
            "n"


meansList : (item -> String) -> List item -> String
meansList one items =
    "l" ++ String.fromInt (List.length items) ++ ":" ++ String.concat (List.map one items)


meansLocated : (item -> String) -> Located item -> String
meansLocated one (At _ value) =
    one value


meansName : Name -> String
meansName (At _ value) =
    meansAtom value


meansQualifiedName : QualifiedName -> String
meansQualifiedName (At _ parts) =
    meansList meansAtom parts


meansHeader : Maybe (Located Header) -> String
meansHeader header =
    case header of
        Nothing ->
            "h0"

        Just (At _ (Header kind (At _ name) (At _ exposingValue))) ->
            "h1" ++ meansHeaderKind kind ++ meansList meansAtom name ++ meansExposing exposingValue


meansHeaderKind : ModuleKind -> String
meansHeaderKind kind =
    case kind of
        Ordinary ->
            "co"

        Port ->
            "cp"

        Foreign ->
            "cf"

        Effect entries ->
            "ce"
                ++ meansList
                    (\(At _ (ManagerEntry (At _ first) (At _ second))) -> meansAtom first ++ meansAtom second)
                    entries


meansExposing : Exposing -> String
meansExposing exposingValue =
    case exposingValue of
        ExposeAll ->
            "xa"

        Explicit items ->
            "xe" ++ meansList (meansLocated meansExposed) (List.sortBy exposedKeyOf items)


exposedKeyOf : Located Exposed -> String
exposedKeyOf (At _ exposedItem) =
    meansExposedKey exposedItem


meansExposedKey : Exposed -> String
meansExposedKey exposedItem =
    case exposedItem of
        ExposedValue (At _ name) ->
            "v:" ++ name

        ExposedType (At _ name) isOpen ->
            "t:"
                ++ name
                ++ (if isOpen then
                        "(..)"

                    else
                        ""
                   )

        ExposedOperator (At _ operator) ->
            "o:" ++ operator


meansExposed : Exposed -> String
meansExposed exposedItem =
    case exposedItem of
        ExposedValue name ->
            "v" ++ meansName name

        ExposedType name isOpen ->
            "t"
                ++ meansName name
                ++ (if isOpen then
                        "1"

                    else
                        "0"
                   )

        ExposedOperator name ->
            "o" ++ meansName name


meansImports : List (Located Import) -> String
meansImports imports =
    let
        flat =
            List.map
                (\(At _ (Import name alias exposingValue)) ->
                    ( meansQualifiedName name, otherName name alias, exposingValue )
                )
                imports

        grouped =
            groupImports (List.sortBy (\( key, _, _ ) -> key) flat)
    in
    meansList meansImportGroup grouped


{-| `import List as List` gives no other name.
-}
otherName : QualifiedName -> Maybe Name -> Maybe Name
otherName (At _ parts) alias =
    case alias of
        Just (At _ name) ->
            if name == String.join "." parts then
                Nothing

            else
                alias

        Nothing ->
            Nothing


groupImports :
    List ( String, Maybe Name, Maybe (Located Exposing) )
    -> List ( String, List ( Maybe Name, Maybe (Located Exposing) ) )
groupImports items =
    case items of
        [] ->
            []

        ( key, alias, exposure ) :: rest ->
            let
                ( same, later ) =
                    takeSameImports key rest []
            in
            ( key, ( alias, exposure ) :: same ) :: groupImports later


takeSameImports :
    String
    -> List ( String, Maybe Name, Maybe (Located Exposing) )
    -> List ( Maybe Name, Maybe (Located Exposing) )
    -> ( List ( Maybe Name, Maybe (Located Exposing) ), List ( String, Maybe Name, Maybe (Located Exposing) ) )
takeSameImports key items found =
    case items of
        ( itemKey, alias, exposure ) :: rest ->
            if itemKey == key then
                takeSameImports key rest (( alias, exposure ) :: found)

            else
                ( List.reverse found, items )

        [] ->
            ( List.reverse found, [] )


meansImportGroup : ( String, List ( Maybe Name, Maybe (Located Exposing) ) ) -> String
meansImportGroup ( key, entries ) =
    let
        aliases =
            List.filterMap Tuple.first entries

        exposures =
            List.filterMap Tuple.second entries
    in
    "i"
        ++ meansAtom key
        ++ meansMaybe meansName (List.head aliases)
        ++ meansImportSelection exposures


meansImportSelection : List (Located Exposing) -> String
meansImportSelection exposures =
    if List.any isExposeAll exposures then
        "xa"

    else
        let
            items =
                exposures
                    |> List.concatMap exposedItemsOf
                    |> distinctExposed
                    |> List.sortBy meansExposedKey
        in
        if List.isEmpty items then
            "n"

        else
            "xe" ++ meansList meansExposed items


isExposeAll : Located Exposing -> Bool
isExposeAll (At _ exposingValue) =
    case exposingValue of
        ExposeAll ->
            True

        Explicit _ ->
            False


exposedItemsOf : Located Exposing -> List Exposed
exposedItemsOf (At _ exposingValue) =
    case exposingValue of
        ExposeAll ->
            []

        Explicit items ->
            List.map exposedValueOf items


exposedValueOf : Located Exposed -> Exposed
exposedValueOf (At _ exposedItem) =
    exposedItem


distinctExposed : List Exposed -> List Exposed
distinctExposed items =
    let
        step exposedItem ( seen, kept ) =
            let
                key =
                    meansExposedKey exposedItem
            in
            if Set.member key seen then
                ( seen, kept )

            else
                ( Set.insert key seen, exposedItem :: kept )
    in
    List.foldl step ( Set.empty, [] ) items |> Tuple.second |> List.reverse


meansDeclaration : Declaration -> String
meansDeclaration declaration =
    case declaration of
        ValueDeclaration head body ->
            "dv" ++ meansBinding head ++ meansLocated meansExpression body

        ConditionedValue head conditions body ->
            "dc"
                ++ meansBinding head
                ++ meansList (meansLocated meansCondition) conditions
                ++ meansLocated meansExpression body

        ForeignValue name lines ->
            "df" ++ meansName name ++ meansList (meansLocated (ForeignSyntax.lineText >> meansAtom)) lines

        InvariantDeclaration name argument body ->
            "di" ++ meansName name ++ meansLocated meansPattern argument ++ meansLocated meansExpression body

        Deriving name modules ->
            "dd" ++ meansName name ++ meansList meansName modules

        TypeAnnotation name annotation ->
            "da" ++ meansName name ++ meansLocated meansType annotation

        TypeAlias name variables body ->
            "dt" ++ meansName name ++ meansList meansName variables ++ meansLocated meansType body

        CustomType name variables constructors ->
            "du"
                ++ meansName name
                ++ meansList meansName variables
                ++ meansList (meansLocated meansConstructor) constructors

        PortDeclaration name annotation ->
            "dp" ++ meansName name ++ meansLocated meansType annotation

        InfixDeclaration associativity precedence operator target ->
            "dx"
                ++ meansAssociativity associativity
                ++ meansAtom (String.fromInt precedence)
                ++ meansName operator
                ++ meansName target


meansAssociativity : Associativity -> String
meansAssociativity associativity =
    case associativity of
        LeftFirst ->
            "left"

        RightFirst ->
            "right"

        NoneFirst ->
            "none"


meansConstructor : Constructor -> String
meansConstructor (Constructor name arguments) =
    meansName name ++ meansList (meansLocated meansType) arguments


meansCondition : Condition -> String
meansCondition condition =
    case condition of
        Condition Requires body ->
            meansAtom "requires" ++ meansLocated meansExpression body

        Condition Ensures body ->
            meansAtom "ensures" ++ meansLocated meansExpression body

        Needs names ->
            meansAtom "needs" ++ meansList meansName names

        Returns pattern ->
            meansAtom "returns" ++ meansLocated meansPattern pattern

        Naming declarations ->
            meansAtom "let" ++ meansList (meansLocated meansDeclaration) declarations


meansBinding : BindingHead -> String
meansBinding head =
    case head of
        Syntax.Named name arguments ->
            "bn" ++ meansName name ++ meansList (meansLocated meansPattern) arguments

        Destructuring pattern ->
            "bd" ++ meansLocated meansPattern pattern


meansPattern : Pattern -> String
meansPattern pattern =
    case pattern of
        VariablePattern name ->
            "pv" ++ meansName name

        WildcardPattern ->
            "pw"

        NumberPattern value ->
            "pn" ++ meansAtom (meansNumber value)

        StringPattern value ->
            "ps" ++ meansAtom value

        CharacterPattern value ->
            "pc" ++ meansAtom value

        ConstructorPattern name arguments ->
            "pC" ++ meansQualifiedName name ++ meansList (meansLocated meansPattern) arguments

        UnitPattern ->
            "pu"

        TuplePattern items ->
            "pt" ++ meansList (meansLocated meansPattern) items

        ListPattern items ->
            "pl" ++ meansList (meansLocated meansPattern) items

        RecordPattern fields ->
            "pr" ++ meansList meansName fields

        ConsPattern head tail ->
            "p:" ++ meansLocated meansPattern head ++ meansLocated meansPattern tail

        AliasPattern inner alias ->
            "pa" ++ meansLocated meansPattern inner ++ meansName alias


meansType : TypeSyntax -> String
meansType syntax =
    case syntax of
        TypeVariable name ->
            "tv" ++ meansName name

        TypeName name ->
            "tn" ++ meansQualifiedName name

        TypeApplication head arguments ->
            "ta" ++ meansLocated meansType head ++ meansList (meansLocated meansType) arguments

        FunctionType argument result ->
            "tf" ++ meansLocated meansType argument ++ meansLocated meansType result

        UnitType ->
            "tu"

        TupleType items ->
            "tt" ++ meansList (meansLocated meansType) items

        RecordType extension fields ->
            "tr"
                ++ meansMaybe meansName extension
                ++ meansList
                    (\(At _ (TypeField fieldName fieldType)) -> meansName fieldName ++ meansLocated meansType fieldType)
                    fields


meansExpression : Expression -> String
meansExpression expression =
    case expression of
        Reference name ->
            "er" ++ meansQualifiedName name

        NumberLiteral value ->
            "en" ++ meansAtom (meansNumber value)

        StringLiteral value ->
            "es" ++ meansAtom value

        TextWith parts ->
            "eT" ++ meansList (meansLocated meansExpression) parts

        CharacterLiteral value ->
            "ec" ++ meansAtom value

        UnitExpression ->
            "eu"

        TupleExpression items ->
            "et" ++ meansList (meansLocated meansExpression) items

        ListExpression items ->
            "el" ++ meansList (meansLocated meansExpression) items

        RecordExpression fields ->
            "eo" ++ meansRecordFields fields

        RecordUpdate target fields ->
            "eO" ++ meansName target ++ meansRecordFields fields

        FieldAccess target label ->
            "ef" ++ meansLocated meansExpression target ++ meansName label

        Accessor label ->
            "ea" ++ meansName label

        OperatorFunction operator ->
            "ep" ++ meansName operator

        Application head arguments ->
            "eA" ++ meansLocated meansExpression head ++ meansList (meansLocated meansExpression) arguments

        OperatorChain head rest ->
            "eC" ++ meansLocated meansExpression head ++ meansChain rest

        Negation inner ->
            "eg" ++ meansLocated meansExpression inner

        IfExpression condition whenTrue whenFalse ->
            "ei" ++ meansIf condition whenTrue whenFalse

        Lambda arguments body ->
            "em" ++ meansList (meansLocated meansPattern) arguments ++ meansLocated meansExpression body

        LetExpression declarations body ->
            "eL" ++ meansList (meansLocated meansDeclaration) declarations ++ meansLocated meansExpression body

        CaseExpression subject branches ->
            "eS" ++ meansLocated meansExpression subject ++ meansBranches branches

        DoExpression steps last ->
            "eD" ++ meansList (meansLocated meansStep) steps ++ meansLocated meansExpression last


meansStep : DoStep -> String
meansStep step =
    case step of
        NamedStep name value ->
            "sn" ++ meansLocated meansPattern name ++ meansLocated meansExpression value

        PlainStep value ->
            "sp" ++ meansLocated meansExpression value

        LetStep declarations ->
            "sl" ++ meansList (meansLocated meansDeclaration) declarations


meansChain : List Operation -> String
meansChain rest =
    meansList
        (\(Operation operator argument) -> meansName operator ++ meansLocated meansExpression argument)
        rest


meansIf : Located Expression -> Located Expression -> Located Expression -> String
meansIf condition whenTrue whenFalse =
    meansLocated meansExpression condition
        ++ meansLocated meansExpression whenTrue
        ++ meansLocated meansExpression whenFalse


meansBranches : List (Located CaseBranch) -> String
meansBranches branches =
    meansList
        (\(At _ (CaseBranch pattern branchBody)) ->
            meansLocated meansPattern pattern ++ meansLocated meansExpression branchBody
        )
        branches


meansRecordField : RecordField -> String
meansRecordField (RecordField name value) =
    meansName name ++ meansLocated meansExpression value


meansRecordFields : List (Located RecordField) -> String
meansRecordFields fields =
    meansList (meansLocated meansRecordField) fields


meansNumber : String -> String
meansNumber digitsText =
    if Numbers.isWhole digitsText then
        "whole:" ++ removeLeadingZeros (Numbers.decimal digitsText)

    else
        meansFloat digitsText


removeLeadingZeros : String -> String
removeLeadingZeros text =
    case String.uncons text of
        Just ( '0', rest ) ->
            if rest == "" then
                "0"

            else
                removeLeadingZeros rest

        _ ->
            text


removeTrailingZeros : String -> ( String, Int )
removeTrailingZeros text =
    String.toList text |> List.reverse |> splitTrailingZeros 0


splitTrailingZeros : Int -> List Char -> ( String, Int )
splitTrailingZeros count reversed =
    case reversed of
        '0' :: rest ->
            if List.isEmpty rest then
                ( "0", count )

            else
                splitTrailingZeros (count + 1) rest

        _ ->
            ( reversed |> List.reverse |> String.fromList, count )


meansFloat : String -> String
meansFloat numberText =
    let
        ( mantissa, exponentText ) =
            splitMantissa numberText

        ( integerPart, fractionPart ) =
            case String.split "." mantissa of
                beforeDot :: afterDot :: _ ->
                    ( beforeDot, afterDot )

                [ only ] ->
                    ( only, "" )

                _ ->
                    ( mantissa, "" )

        exponentValue =
            String.toInt exponentText |> Maybe.withDefault 0

        digits =
            removeLeadingZeros (integerPart ++ fractionPart)

        rawExponent =
            exponentValue - String.length fractionPart
    in
    if digits == "0" then
        "flt:0:0"

    else
        let
            ( trimmed, extra ) =
                removeTrailingZeros digits
        in
        "flt:" ++ trimmed ++ ":" ++ String.fromInt (rawExponent + extra)


splitMantissa : String -> ( String, String )
splitMantissa numberText =
    case String.split "e" numberText of
        before :: after :: _ ->
            ( before, after )

        _ ->
            case String.split "E" numberText of
                before :: after :: _ ->
                    ( before, after )

                _ ->
                    ( numberText, "0" )


{-| How many there are of each kind. A comment between the first line of a module and its documentation goes below the
latter, so their order may differ.
-}
meansCommentKinds : List Comment -> String
meansCommentKinds comments =
    let
        count wanted =
            comments |> List.filter (\(Comment kind _ _ _ _ _ _ _) -> kind == wanted) |> List.length
    in
    [ LineComment, BlockComment, DocumentationComment ] |> List.map count |> meansList (String.fromInt >> meansAtom)


meansLineComments : List Comment -> String
meansLineComments comments =
    comments
        |> List.filterMap
            (\(Comment kind text _ _ _ _ _ _) ->
                case kind of
                    LineComment ->
                        Just (meansAtom (trimRight text))

                    BlockComment ->
                        Nothing

                    DocumentationComment ->
                        Nothing
            )
        |> (\items -> "l" ++ String.fromInt (List.length items) ++ ":" ++ String.concat items)


trimRight : String -> String
trimRight text =
    let
        reversed =
            String.toList text |> List.reverse |> dropSpaces
    in
    String.fromList (List.reverse reversed)


dropSpaces : List Char -> List Char
dropSpaces letters =
    case letters of
        letter :: rest ->
            if meansIsWhitespace letter then
                dropSpaces rest

            else
                letters

        [] ->
            []


meansDocuments : String -> Parsing.Report -> String
meansDocuments source report =
    let
        ends =
            report.comments
                |> List.filter (\(Comment kind _ _ _ _ _ _ _) -> kind == DocumentationComment)
                |> List.map (\(Comment _ _ _ _ _ end _ _) -> end)
    in
    documentOwners source (report.declarations |> List.indexedMap Tuple.pair) ends []
        |> meansList (meansMaybe meansAtom)


{-| What each comment belongs to: the next declaration, when nothing is between them. Both lists are in the order of the
source, so that each is walked through once.
-}
documentOwners : String -> List ( Int, Located Declaration ) -> List Int -> List (Maybe String) -> List (Maybe String)
documentOwners source declarations ends found =
    case ( ends, declarations ) of
        ( [], _ ) ->
            List.reverse found

        ( _ :: later, [] ) ->
            documentOwners source [] later (Nothing :: found)

        ( end :: later, ( index, At (Range start _ _ _ _ _) declaration ) :: rest ) ->
            if start < end then
                documentOwners source rest ends found

            else if isBlankText (String.slice end start source) then
                documentOwners source declarations later (Just (declarationIdentity index declaration) :: found)

            else
                documentOwners source declarations later (Nothing :: found)


declarationIdentity : Int -> Declaration -> String
declarationIdentity index declaration =
    case declaration of
        ValueDeclaration (Syntax.Named (At _ name) _) _ ->
            "value:" ++ name

        ConditionedValue (Syntax.Named (At _ name) _) _ _ ->
            "value:" ++ name

        ForeignValue (At _ name) _ ->
            "value:" ++ name

        TypeAnnotation (At _ name) _ ->
            "value:" ++ name

        PortDeclaration (At _ name) _ ->
            "value:" ++ name

        TypeAlias (At _ name) _ _ ->
            "type:" ++ name

        CustomType (At _ name) _ _ ->
            "type:" ++ name

        InfixDeclaration _ _ (At _ operator) _ ->
            "operator:" ++ operator

        InvariantDeclaration _ _ _ ->
            "declaration:" ++ String.fromInt index

        Deriving _ _ ->
            "declaration:" ++ String.fromInt index

        ValueDeclaration _ _ ->
            "declaration:" ++ String.fromInt index

        ConditionedValue _ _ _ ->
            "declaration:" ++ String.fromInt index


isBlankText : String -> Bool
isBlankText text =
    String.all meansIsWhitespace text


meansIsWhitespace : Char -> Bool
meansIsWhitespace letter =
    let
        code =
            Char.toCode letter
    in
    (code >= 9 && code <= 13)
        || List.member code [ 32, 0x85, 0xA0, 0x1680, 0x2028, 0x2029, 0x202F, 0x205F, 0x3000 ]
        || (code >= 0x2000 && code <= 0x200A)


docPages : Catalog -> List Written -> String
docPages catalog written =
    Offered.pages catalog written
        |> List.concatMap pageLines
        |> formatLines


pageLines : Offered.Page -> List String
pageLines page =
    formatLine3 "page" page.name page.package page.about
        :: List.map
            (\entry -> formatLine3 "entry" entry.name entry.written entry.about)
            page.entries


formatLine3 : String -> String -> String -> String -> String
formatLine3 kind first second third =
    String.join "\t" [ kind, Told.escaped first, Told.escaped second, Told.escaped third ]
