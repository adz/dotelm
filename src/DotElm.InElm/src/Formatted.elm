module Formatted exposing (answer, docPages)

{-| What formatting needs from the compiler: protected texts before elm-format, restored texts after it,
and the same meaning check that guards a format.
-}

import Catalog exposing (Catalog)
import Commented
import Hiding
import Lexing exposing (Comment(..), CommentKind(..))
import Numbers
import Offered
import Parsing
import Project exposing (Written)
import Set exposing (Set)
import Syntax exposing (..)
import Told


{-| The answers that need no libraries: formatting, conversion and notices.
-}
answer :
    List String
    -> List String
    -> List ( String, String )
    -> Maybe (Result (List String) String)
answer options words files =
    case words of
        [ "commented" ] ->
            Just (formatBefore files)

        [ "ruled" ] ->
            Just (formatAfter files)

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


wouldChange : String
wouldChange =
    "elm-format would change what it means; original left unchanged"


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


formatBefore : List ( String, String ) -> Result (List String) String
formatBefore files =
    files |> List.map beforeFile |> formatLines |> Ok


beforeFile : ( String, String ) -> String
beforeFile ( path, written ) =
    let
        { text } =
            Hiding.hide written
    in
    case Commented.classify text of
        Commented.ForeignModule ->
            formatLine path "skipped" "foreign module"

        Commented.CommentInExposing ->
            formatLine path "skipped" "comment inside exposing (..)"

        Commented.ParseFailed errors ->
            formatLine path "problem" (Commented.errorText Nothing errors)

        Commented.ProofConditions report ->
            formatLine path "ready" (Commented.protect text report).text

        Commented.Ready _ ->
            formatLine path "ready" text


pairFiles : List item -> List ( item, item )
pairFiles items =
    case items of
        first :: second :: rest ->
            ( first, second ) :: pairFiles rest

        _ ->
            []


formatAfter : List ( String, String ) -> Result (List String) String
formatAfter files =
    files |> pairFiles |> List.map afterPair |> formatLines |> Ok


afterPair : ( ( String, String ), ( String, String ) ) -> String
afterPair ( ( path, original ), ( _, formatted ) ) =
    let
        report =
            Parsing.parse original
    in
    if not (List.isEmpty report.errors) then
        formatLine path "left" wouldChange

    else
        afterRestored path original report formatted


afterRestored : String -> String -> Parsing.Report -> String -> String
afterRestored path original report formatted =
    let
        hidden =
            Hiding.hide original

        shown restored =
            case restored |> Result.andThen (Hiding.show hidden.texts) of
                Err reason ->
                    formatLine path "left" reason

                Ok text ->
                    afterChecked path original report text
    in
    case Commented.classify hidden.text of
        Commented.ProofConditions plain ->
            shown (formatted |> Commented.restore (Commented.protect hidden.text plain).blocks)

        Commented.Ready _ ->
            shown (Ok formatted)

        Commented.ForeignModule ->
            formatLine path "left" "foreign module"

        Commented.CommentInExposing ->
            formatLine path "left" "comment inside exposing (..)"

        Commented.ParseFailed _ ->
            formatLine path "left" wouldChange


afterChecked : String -> String -> Parsing.Report -> String -> String
afterChecked path original beforeReport restored =
    let
        afterReport =
            Parsing.parse restored
    in
    if List.isEmpty afterReport.errors && meansSame original beforeReport restored afterReport then
        formatLine path "text" restored

    else
        formatLine path "left" wouldChange



-- THE SAME MEANING


meansSame : String -> Parsing.Report -> String -> Parsing.Report -> Bool
meansSame beforeText before afterText after =
    meansTree beforeText before == meansTree afterText after


meansTree : String -> Parsing.Report -> String
meansTree source report =
    String.concat
        [ meansHeader report.header
        , meansImports report.imports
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
                    ( meansQualifiedName name, alias, exposingValue )
                )
                imports

        grouped =
            groupImports (List.sortBy (\( key, _, _ ) -> key) flat)
    in
    meansList meansImportGroup grouped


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

        InvariantDeclaration name argument body ->
            "di" ++ meansName name ++ meansLocated meansPattern argument ++ meansLocated meansExpression body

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


meansCommentKinds : List Comment -> String
meansCommentKinds comments =
    meansList
        (\(Comment kind _ _ _ _ _ _ _) ->
            case kind of
                LineComment ->
                    "line"

                BlockComment ->
                    "block"

                DocumentationComment ->
                    "doc"
        )
        comments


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
    report.comments
        |> List.filterMap
            (\(Comment kind _ _ _ _ endOffset _ _) ->
                case kind of
                    DocumentationComment ->
                        Just (meansMaybe meansAtom (documentOwner source report.declarations endOffset))

                    LineComment ->
                        Nothing

                    BlockComment ->
                        Nothing
            )
        |> (\items -> "l" ++ String.fromInt (List.length items) ++ ":" ++ String.concat items)


documentOwner : String -> List (Located Declaration) -> Int -> Maybe String
documentOwner source declarations commentEnd =
    declarations
        |> List.indexedMap Tuple.pair
        |> List.filterMap
            (\( index, At (Range start _ _ _ _ _) declaration ) ->
                if start >= commentEnd && isBlankText (String.slice commentEnd start source) then
                    Just (declarationIdentity index declaration)

                else
                    Nothing
            )
        |> List.head


declarationIdentity : Int -> Declaration -> String
declarationIdentity index declaration =
    case declaration of
        ValueDeclaration (Syntax.Named (At _ name) _) _ ->
            "value:" ++ name

        ConditionedValue (Syntax.Named (At _ name) _) _ _ ->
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
