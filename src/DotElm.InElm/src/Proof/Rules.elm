module Proof.Rules exposing (Prepared, hasRules, prepare, prepareWith)

{-| Type rules become ordinary Boolean core obligations. Their counterexamples use the same replay as laws.
-}

import Checked exposing (GlobalName, ModuleId, Type(..), TypeName, VariableInfo, typeName)
import Core
    exposing
        ( Binding(..)
        , Branch(..)
        , Case
        , Condition
        , Constant(..)
        , Definition
        , Expr(..)
        , Form(..)
        , Group(..)
        , Module
        , Parameter
        , Place(..)
        , Step(..)
        , Test(..)
        , Tree(..)
        , TypeDefinition
        )
import Dict exposing (Dict)
import Proof.Model as Model exposing (Modules, Rule, typeKey)
import Set exposing (Set)
import Types


type alias Prepared =
    { modules : Modules
    , forced : Set TypeName
    , consistency : Dict TypeName Type
    , obligations : Dict TypeName ( Type, Bool )
    , rules : List Rule
    , problems : List Model.Problem
    , delegates : Dict TypeName (Set TypeName)
    , crossCalls : Set TypeName
    , assumptions : Dict TypeName Expr
    }


{-| `added` has the new definitions of each module, the last one first, and `replaced` the new version of old ones. They
only get into the modules at the end: going through a module again for each of its rules takes too long.
-}
type alias State =
    { modules : Modules
    , added : Dict ( String, List String ) (List Definition)
    , replaced : Dict TypeName Definition
    , forced : Set TypeName
    , consistency : Dict TypeName Type
    , obligations : Dict TypeName ( Type, Bool )
    , delegates : Dict TypeName (Set TypeName)
    , crossCalls : Set TypeName
    , assumptions : Dict TypeName Expr
    , nextLocal : Int
    }


type alias Setup =
    { originals : Modules
    , definitions : Dict TypeName Definition
    , types : Dict TypeName TypeDefinition
    , grouped : Dict String (List Rule)
    , targets : List ( Type, List Rule )
    , preconditions : Dict TypeName Expr
    , rules : List Rule
    , ruleNames : Set TypeName
    , isCheck : ModuleId -> Bool
    }


type alias TargetJob =
    { owner : Module
    , definition : Definition
    , site : Int
    , result : Type
    , escapes : List Expr
    , dataParameters : List Parameter
    , parameters : List Parameter
    , resultValue : Expr
    , dataLocals : Set Int
    , cross : Set TypeName
    }


hasRules : Modules -> Bool
hasRules modules =
    Dict.values modules |> List.any (\owner -> not (List.isEmpty owner.invariants))


freshLocal : State -> ( Int, State )
freshLocal state =
    let
        number =
            state.nextLocal + 1
    in
    ( number, { state | nextLocal = number } )


typeOf : Expr -> Type
typeOf (Expr kind _ _) =
    kind


siteOf : Expr -> Int
siteOf (Expr _ site _) =
    site


formOf : Expr -> Form
formOf (Expr _ _ form) =
    form


coreName : String -> String -> GlobalName
coreName moduleName name =
    { home = { package = "elm/core@1.0.5", name = [ moduleName ] }, name = name }


intType : Type
intType =
    Named (coreName "Basics" "Int") []


boolType : Type
boolType =
    Named (coreName "Basics" "Bool") []


isCoreListName : GlobalName -> Bool
isCoreListName name =
    String.startsWith "elm/core@" name.home.package
        && name.home.name
        == [ "List" ]
        && name.name
        == "List"


falseExpression : Int -> Expr
falseExpression site =
    expression site boolType (Constant (Bool False))


expression : Int -> Type -> Form -> Expr
expression site kind form =
    Expr kind site form


truth : Int -> Expr
truth site =
    expression site boolType (Constant (Bool True))


conjunction : Int -> List Expr -> Expr
conjunction site items =
    List.foldr
        (\condition rest ->
            expression site boolType (If condition rest (falseExpression site))
        )
        (truth site)
        items


mapState : (item -> State -> ( made, State )) -> List item -> State -> ( List made, State )
mapState step items state =
    case items of
        [] ->
            ( [], state )

        item :: rest ->
            let
                ( one, next ) =
                    step item state

                ( more, end ) =
                    mapState step rest next
            in
            ( one :: more, end )


moduleKey : ModuleId -> ( String, List String )
moduleKey home =
    ( home.package, home.name )


nameModule : TypeName -> ( String, List String )
nameModule key =
    let
        ( ( package, moduleName ), _ ) =
            key
    in
    ( package, moduleName )


nameFromKey : TypeName -> GlobalName
nameFromKey key =
    let
        ( ( package, moduleName ), valueName ) =
            key
    in
    { home = { package = package, name = moduleName }, name = valueName }


compareListWith : (a -> a -> Order) -> List a -> List a -> Order
compareListWith compareOne left right =
    case ( left, right ) of
        ( [], [] ) ->
            EQ

        ( [], _ :: _ ) ->
            LT

        ( _ :: _, [] ) ->
            GT

        ( leftItem :: leftRest, rightItem :: rightRest ) ->
            thenCompare (compareOne leftItem rightItem) (compareListWith compareOne leftRest rightRest)


thenCompare : Order -> Order -> Order
thenCompare first second =
    if first == EQ then
        second

    else
        first


typeRank : Type -> Int
typeRank kind =
    case kind of
        Variable _ ->
            0

        Named _ _ ->
            1

        Function _ _ ->
            2

        Checked.Unit ->
            3

        Checked.Tuple _ ->
            4

        Checked.Record _ _ ->
            5

        Poison _ ->
            6


compareTail : Maybe Int -> Maybe Int -> Order
compareTail left right =
    case ( left, right ) of
        ( Nothing, Nothing ) ->
            EQ

        ( Nothing, Just _ ) ->
            LT

        ( Just _, Nothing ) ->
            GT

        ( Just leftNumber, Just rightNumber ) ->
            compare leftNumber rightNumber


compareFields : Dict String Type -> Dict String Type -> Order
compareFields left right =
    compareFieldLists (Dict.toList left) (Dict.toList right)


compareFieldLists : List ( String, Type ) -> List ( String, Type ) -> Order
compareFieldLists left right =
    case ( left, right ) of
        ( [], [] ) ->
            EQ

        ( [], _ :: _ ) ->
            LT

        ( _ :: _, [] ) ->
            GT

        ( ( leftName, leftType ) :: leftRest, ( rightName, rightType ) :: rightRest ) ->
            thenCompare (compare leftName rightName)
                (thenCompare (compareTypes leftType rightType)
                    (compareFieldLists leftRest rightRest)
                )


compareTypes : Type -> Type -> Order
compareTypes left right =
    let
        rankOrder =
            compare (typeRank left) (typeRank right)
    in
    if rankOrder /= EQ then
        rankOrder

    else
        case ( left, right ) of
            ( Variable leftNumber, Variable rightNumber ) ->
                compare leftNumber rightNumber

            ( Named leftName leftArguments, Named rightName rightArguments ) ->
                thenCompare (compare (typeName leftName) (typeName rightName))
                    (compareListWith compareTypes leftArguments rightArguments)

            ( Function leftFrom leftTo, Function rightFrom rightTo ) ->
                thenCompare (compareTypes leftFrom rightFrom) (compareTypes leftTo rightTo)

            ( Checked.Unit, Checked.Unit ) ->
                EQ

            ( Checked.Tuple leftItems, Checked.Tuple rightItems ) ->
                compareListWith compareTypes leftItems rightItems

            ( Checked.Record leftFields leftTail, Checked.Record rightFields rightTail ) ->
                thenCompare (compareFields leftFields rightFields) (compareTail leftTail rightTail)

            ( Poison leftNames, Poison rightNames ) ->
                compareListWith compare leftNames rightNames

            _ ->
                EQ


instantiate : List VariableInfo -> List Type -> Type -> Type
instantiate variables arguments kind =
    if List.isEmpty variables then
        kind

    else
        let
            replacements =
                zipPairs variables arguments
                    |> List.map (\( variable, argument ) -> ( variable.id, argument ))
                    |> Dict.fromList
        in
        Types.substitute
            (\number ->
                Dict.get number replacements |> Maybe.withDefault (Variable number)
            )
            kind


zipPairs : List a -> List b -> List ( a, b )
zipPairs first second =
    case ( first, second ) of
        ( left :: leftRest, right :: rightRest ) ->
            ( left, right ) :: zipPairs leftRest rightRest

        _ ->
            []


required : Dict TypeName Expr -> Definition -> List Expr -> List Expr
required preconditions definition values =
    case Dict.get (typeName definition.name) preconditions of
        Just condition ->
            [ expression (siteOf definition.body) boolType (Apply condition values) ]

        Nothing ->
            []


callRule : Int -> Rule -> Expr -> Expr
callRule site rule value =
    let
        definition =
            rule.definition
    in
    expression site
        boolType
        (Apply
            (expression site (typeOf definition.body) (Global definition.name []))
            [ value ]
        )


isFunctionType : Type -> Bool
isFunctionType kind =
    case kind of
        Function _ _ ->
            True

        _ ->
            False


containsType :
    Dict TypeName TypeDefinition
    -> Dict String (List Rule)
    -> Maybe Type
    -> Set String
    -> Type
    -> Bool
containsType types grouped wanted active kind =
    let
        key =
            typeKey kind

        wantedHere =
            case wanted of
                Nothing ->
                    True

                Just target ->
                    typeKey target == key
    in
    if Dict.member key grouped && wantedHere then
        True

    else if Set.member key active then
        False

    else
        let
            nextActive =
                Set.insert key active
        in
        case kind of
            Function left right ->
                containsType types grouped wanted nextActive left
                    || containsType types grouped wanted nextActive right

            Checked.Tuple items ->
                List.any (containsType types grouped wanted nextActive) items

            Checked.Record fields _ ->
                Dict.values fields |> List.any (containsType types grouped wanted nextActive)

            Named name given ->
                containsNamed types grouped wanted nextActive name given

            Variable _ ->
                False

            Checked.Unit ->
                False

            Poison _ ->
                False


containsNamed :
    Dict TypeName TypeDefinition
    -> Dict String (List Rule)
    -> Maybe Type
    -> Set String
    -> GlobalName
    -> List Type
    -> Bool
containsNamed types grouped wanted active name given =
    case Dict.get (typeName name) types of
        Just definition ->
            definition.cases
                |> List.any
                    (\( _, fields ) ->
                        List.any
                            (\field ->
                                containsType types
                                    grouped
                                    wanted
                                    active
                                    (instantiate definition.parameters given field)
                            )
                            fields
                    )

        Nothing ->
            List.any (containsType types grouped wanted active) given


incompleteType :
    Dict TypeName TypeDefinition
    -> Dict String (List Rule)
    -> Set String
    -> Type
    -> Bool
incompleteType types grouped active kind =
    let
        key =
            typeKey kind
    in
    if Set.member key active then
        True

    else
        let
            nextActive =
                Set.insert key active
        in
        case kind of
            Function _ _ ->
                True

            Checked.Tuple items ->
                List.any (incompleteType types grouped nextActive) items

            Checked.Record fields _ ->
                Dict.values fields |> List.any (incompleteType types grouped nextActive)

            Named name given ->
                incompleteNamed types grouped nextActive key name given

            Variable _ ->
                False

            Checked.Unit ->
                False

            Poison _ ->
                False


incompleteNamed :
    Dict TypeName TypeDefinition
    -> Dict String (List Rule)
    -> Set String
    -> String
    -> GlobalName
    -> List Type
    -> Bool
incompleteNamed types grouped active key name given =
    if isCoreListName name then
        True

    else if Dict.member key grouped then
        False

    else
        case Dict.get (typeName name) types of
            Just definition ->
                definition.cases
                    |> List.any
                        (\( _, fields ) ->
                            List.any
                                (\field ->
                                    incompleteType types
                                        grouped
                                        active
                                        (instantiate definition.parameters given field)
                                )
                                fields
                        )

            Nothing ->
                List.any (incompleteType types grouped active) given


subsetOf : Set comparable -> Set comparable -> Bool
subsetOf smaller larger =
    Set.isEmpty (Set.diff smaller larger)


freeLocals : Expr -> Set Int
freeLocals (Expr _ _ form) =
    case form of
        Local local _ ->
            Set.singleton local

        _ ->
            Core.children form |> List.map freeLocals |> List.foldl Set.union Set.empty


handedOff : Setup -> Expr -> List Expr
handedOff setup item =
    case formOf item of
        Lambda _ body ->
            handedOffGo setup body

        _ ->
            handedOffGo setup item


handedOffGo : Setup -> Expr -> List Expr
handedOffGo setup item =
    let
        isGrouped value =
            Dict.member (typeKey (typeOf value)) setup.grouped
    in
    case formOf item of
        Apply head arguments ->
            let
                here =
                    case formOf head of
                        Global _ _ ->
                            []

                        External _ _ ->
                            []

                        Constructor _ _ ->
                            []

                        _ ->
                            List.filter isGrouped arguments
            in
            here ++ List.concatMap (handedOffGo setup) (Core.children (formOf item))

        _ ->
            List.concatMap (handedOffGo setup) (Core.children (formOf item))


directRuleCalls : Setup -> Int -> Maybe TypeName -> Expr -> List Expr
directRuleCalls setup site selected value =
    let
        key =
            typeKey (typeOf value)
    in
    case Dict.get key setup.grouped of
        Just ruleGroup ->
            ruleGroup
                |> List.filter
                    (\rule ->
                        case selected of
                            Nothing ->
                                True

                            Just wanted ->
                                typeName rule.definition.name == wanted
                    )
                |> List.map (\rule -> callRule site rule value)

        Nothing ->
            []


validate :
    Setup
    -> Int
    -> Maybe TypeName
    -> Set String
    -> Int
    -> Expr
    -> State
    -> ( Expr, State )
validate setup site selected active remaining value state =
    let
        valueKind =
            typeOf value

        key =
            typeKey valueKind

        direct =
            directRuleCalls setup site selected value
    in
    if not (List.isEmpty direct) then
        ( conjunction site direct, state )

    else if
        key
            == typeKey intType
            || key
            == typeKey boolType
            || Set.member key active
            || remaining
            == 0
    then
        ( truth site, state )

    else
        validateKind setup site selected active remaining value valueKind state


validateKind :
    Setup
    -> Int
    -> Maybe TypeName
    -> Set String
    -> Int
    -> Expr
    -> Type
    -> State
    -> ( Expr, State )
validateKind setup site selected active remaining value valueKind state =
    let
        nextActive =
            Set.insert (typeKey valueKind) active
    in
    case valueKind of
        Checked.Tuple items ->
            let
                steps =
                    List.indexedMap (\index kind -> ( kind, Item index )) items
            in
            validateSteps setup site selected nextActive remaining value steps state

        Checked.Record fields Nothing ->
            let
                steps =
                    fields |> Dict.toList |> List.map (\( label, kind ) -> ( kind, Label label ))
            in
            validateSteps setup site selected nextActive remaining value steps state

        Named name given ->
            if isCoreListName name then
                validateList setup site selected remaining value valueKind given state

            else
                validateNamed setup site selected nextActive remaining value valueKind name given state

        _ ->
            ( truth site, state )


validateSteps :
    Setup
    -> Int
    -> Maybe TypeName
    -> Set String
    -> Int
    -> Expr
    -> List ( Type, Step )
    -> State
    -> ( Expr, State )
validateSteps setup site selected active remaining value steps state =
    let
        ( checks, final ) =
            mapState
                (\( kind, step ) current ->
                    validate setup
                        site
                        selected
                        active
                        remaining
                        (expression site kind (Part value step))
                        current
                )
                steps
                state
    in
    ( conjunction site checks, final )


validateList :
    Setup
    -> Int
    -> Maybe TypeName
    -> Int
    -> Expr
    -> Type
    -> List Type
    -> State
    -> ( Expr, State )
validateList setup site selected remaining value valueKind given state =
    case given of
        [] ->
            ( truth site, state )

        element :: _ ->
            let
                ( headLocal, afterHead ) =
                    freshLocal state

                ( tailLocal, afterTail ) =
                    freshLocal afterHead

                headParameter =
                    { local = headLocal, name = "item", kind = element }

                tailParameter =
                    { local = tailLocal, name = "rest", kind = valueKind }

                ( check, final ) =
                    validateListChecks setup
                        site
                        selected
                        remaining
                        element
                        valueKind
                        headLocal
                        tailLocal
                        afterTail

                branches =
                    [ Branch [] (truth site)
                    , Branch [ headParameter, tailParameter ] check
                    ]
            in
            ( expression site boolType (Match value (listTree element valueKind) branches)
            , final
            )


validateListChecks :
    Setup
    -> Int
    -> Maybe TypeName
    -> Int
    -> Type
    -> Type
    -> Int
    -> Int
    -> State
    -> ( Expr, State )
validateListChecks setup site selected remaining element valueKind headLocal tailLocal state =
    let
        ( headCheck, afterHeadCheck ) =
            validate setup
                site
                selected
                Set.empty
                remaining
                (expression site element (Local headLocal []))
                state

        ( tailCheck, afterTailCheck ) =
            validate setup
                site
                selected
                Set.empty
                (remaining - 1)
                (expression site valueKind (Local tailLocal []))
                afterHeadCheck
    in
    ( conjunction site [ headCheck, tailCheck ], afterTailCheck )


listTree : Type -> Type -> Tree
listTree element valueKind =
    Switch SubjectPlace
        [ ( NilTest, Leaf 0 [] )
        , ( ConsTest
          , Leaf 1
                [ PartPlace SubjectPlace Head element
                , PartPlace SubjectPlace Tail valueKind
                ]
          )
        ]
        Nothing


validateNamed :
    Setup
    -> Int
    -> Maybe TypeName
    -> Set String
    -> Int
    -> Expr
    -> Type
    -> GlobalName
    -> List Type
    -> State
    -> ( Expr, State )
validateNamed setup site selected active remaining value valueKind name given state =
    case Dict.get (typeName name) setup.types of
        Just definition ->
            if
                not (List.isEmpty definition.cases)
                    && containsType setup.types setup.grouped Nothing Set.empty valueKind
            then
                let
                    indexedCases =
                        List.indexedMap Tuple.pair definition.cases

                    ( built, final ) =
                        mapState
                            (buildCase setup site selected active remaining definition given)
                            indexedCases
                            state

                    branches =
                        List.map Tuple.first built

                    tests =
                        List.map Tuple.second built
                in
                ( expression site
                    boolType
                    (Match value (Switch SubjectPlace tests Nothing) branches)
                , final
                )

            else
                ( truth site, state )

        Nothing ->
            ( truth site, state )


buildCase :
    Setup
    -> Int
    -> Maybe TypeName
    -> Set String
    -> Int
    -> TypeDefinition
    -> List Type
    -> ( Int, ( Case, List Type ) )
    -> State
    -> ( ( Branch, ( Test, Tree ) ), State )
buildCase setup site selected active remaining definition given indexedCase state =
    let
        ( index, ( constructor, fieldKinds ) ) =
            indexedCase

        fields =
            List.map (instantiate definition.parameters given) fieldKinds

        ( parameters, afterParameters ) =
            fieldParameters fields state

        ( checks, final ) =
            mapState
                (\parameter current ->
                    validate setup
                        site
                        selected
                        active
                        remaining
                        (expression site parameter.kind (Local parameter.local []))
                        current
                )
                parameters
                afterParameters

        body =
            conjunction site checks

        places =
            List.indexedMap
                (\position kind -> PartPlace SubjectPlace (Argument constructor position) kind)
                fields

        test =
            ( CaseTest constructor, Leaf index places )
    in
    ( ( Branch parameters body, test ), final )


fieldParameters : List Type -> State -> ( List Parameter, State )
fieldParameters kinds state =
    mapState
        (\kind current ->
            let
                ( local, after ) =
                    freshLocal current
            in
            ( { local = local, name = "field", kind = kind }, after )
        )
        kinds
        state


emitDefinition : ModuleId -> Definition -> State -> State
emitDefinition home definition state =
    let
        key =
            moduleKey home

        export owner =
            { owner | exports = Set.insert definition.name.name owner.exports }
    in
    if Dict.member key state.modules then
        appendDefinition home
            definition
            { state
                | modules = Dict.update key (Maybe.map export) state.modules
                , forced = Set.insert (typeName definition.name) state.forced
            }

    else
        state


appendDefinition : ModuleId -> Definition -> State -> State
appendDefinition home definition state =
    { state | added = Dict.update (moduleKey home) (Maybe.withDefault [] >> (::) definition >> Just) state.added }


replaceDefinition : Definition -> State -> State
replaceDefinition definition state =
    { state | replaced = Dict.insert (typeName definition.name) definition state.replaced }


{-| The modules with all that was replaced and added.
-}
settled : State -> Modules
settled { modules, added, replaced } =
    let
        newest definition =
            Dict.get (typeName definition.name) replaced |> Maybe.withDefault definition

        ofModule key owner =
            { owner
                | definitions =
                    List.map (Tuple.mapSecond (List.map newest)) owner.definitions
                        ++ (Dict.get key added
                                |> Maybe.withDefault []
                                |> List.reverse
                                |> List.map (\definition -> ( False, [ definition ] ))
                           )
            }
    in
    if Dict.isEmpty added && Dict.isEmpty replaced then
        modules

    else
        Dict.map ofModule modules


countBy : (item -> comparable) -> List item -> Dict comparable Int
countBy keyOfItem items =
    List.foldl
        (\item counts ->
            let
                key =
                    keyOfItem item
            in
            Dict.insert key (Dict.get key counts |> Maybe.withDefault 0 |> (+) 1) counts
        )
        Dict.empty
        items


labelRules : List Rule -> List Rule
labelRules rules =
    let
        shortCounts =
            countBy .label rules

        qualifiedOf rule =
            String.join "." (rule.definition.name.home.name ++ [ rule.definition.name.name ])

        qualifiedCounts =
            countBy qualifiedOf rules

        labelFor rule =
            let
                shortCount =
                    Dict.get rule.label shortCounts |> Maybe.withDefault 0

                qualified =
                    qualifiedOf rule
            in
            if shortCount == 1 then
                rule.label

            else if (Dict.get qualified qualifiedCounts |> Maybe.withDefault 0) == 1 then
                qualified

            else
                rule.definition.name.home.package ++ "::" ++ qualified
    in
    List.map (\rule -> { rule | label = labelFor rule }) rules


withInvariantsOf : Modules -> Modules
withInvariantsOf modules =
    Dict.map
        (\_ owner ->
            { owner
                | definitions =
                    owner.definitions
                        ++ [ ( False, List.map .definition owner.invariants ) ]
            }
        )
        modules


setupDefinitions : Modules -> Dict TypeName Definition
setupDefinitions withInvariants =
    withInvariants
        |> Dict.values
        |> List.concatMap (.definitions >> flattenDefinitions)
        |> List.map (\definition -> ( typeName definition.name, definition ))
        |> Dict.fromList


setupTypes : Modules -> Dict TypeName TypeDefinition
setupTypes withInvariants =
    withInvariants
        |> Dict.values
        |> List.concatMap .types
        |> List.map (\definition -> ( typeName definition.name, definition ))
        |> Dict.fromList


initialRulesOf : Modules -> List Rule
initialRulesOf withInvariants =
    withInvariants
        |> Dict.values
        |> List.concatMap
            (\owner ->
                List.map
                    (\invariant ->
                        { definition = invariant.definition
                        , target = invariant.target
                        , text = invariant.text
                        , label = invariant.definition.name.name
                        }
                    )
                    owner.invariants
            )


initialState : Modules -> State
initialState withInvariants =
    { modules = withInvariants
    , added = Dict.empty
    , replaced = Dict.empty
    , forced = Set.empty
    , consistency = Dict.empty
    , obligations = Dict.empty
    , delegates = Dict.empty
    , crossCalls = Set.empty
    , assumptions = Dict.empty
    , nextLocal = 1000000
    }


buildSetup :
    (ModuleId -> Bool)
    -> Dict TypeName Expr
    -> Modules
    -> ( Setup, State )
buildSetup isCheck preconditions modules =
    let
        withInvariants =
            withInvariantsOf modules

        rules =
            labelRules (initialRulesOf withInvariants)

        groupedList =
            groupRules rules

        grouped =
            groupedList
                |> List.map (\( target, listed ) -> ( typeKey target, listed ))
                |> Dict.fromList

        setup =
            { originals = withInvariants
            , definitions = setupDefinitions withInvariants
            , types = setupTypes withInvariants
            , grouped = grouped
            , targets = groupedList
            , preconditions = preconditions
            , rules = rules
            , ruleNames = Set.fromList (List.map (\rule -> typeName rule.definition.name) rules)
            , isCheck = isCheck
            }
    in
    ( setup, initialState withInvariants )


groupRules : List Rule -> List ( Type, List Rule )
groupRules rules =
    let
        add rule groups =
            let
                key =
                    typeKey rule.target
            in
            case groups of
                [] ->
                    [ ( key, [ rule ] ) ]

                ( foundKey, listed ) :: rest ->
                    if foundKey == key then
                        ( foundKey, rule :: listed ) :: rest

                    else
                        ( foundKey, listed ) :: add rule rest

        found =
            List.foldl add [] rules
    in
    found
        |> List.map
            (\( key, listed ) ->
                let
                    ordered =
                        List.reverse listed
                in
                ( ordered |> List.head |> Maybe.withDefault (List.head rules |> Maybe.withDefault emptyRule) |> .target
                , ordered
                )
            )
        |> List.sortWith (\( left, _ ) ( right, _ ) -> compareTypes left right)


emptyRule : Rule
emptyRule =
    { definition =
        { name = { home = { package = "", name = [] }, name = "" }
        , quantified = []
        , body = truth 0
        }
    , target = Poison []
    , text = ""
    , label = ""
    }


flattenDefinitions : List ( Bool, List Definition ) -> List Definition
flattenDefinitions groups =
    groups |> List.concatMap Tuple.second


addConsistency : Setup -> State -> State
addConsistency setup state =
    List.foldl (addConsistencyFor setup) state setup.targets


addConsistencyFor : Setup -> ( Type, List Rule ) -> State -> State
addConsistencyFor setup ( target, listed ) state =
    case listed of
        [] ->
            state

        firstRule :: _ ->
            let
                home =
                    firstRule.definition.name.home

                site =
                    siteOf firstRule.definition.body

                ( candidateLocal, afterCandidate ) =
                    freshLocal state

                parameter =
                    { local = candidateLocal, name = "candidate", kind = target }

                ( check, afterCheck ) =
                    validate setup
                        site
                        Nothing
                        Set.empty
                        3
                        (expression site target (Local candidateLocal []))
                        afterCandidate

                body =
                    expression site
                        boolType
                        (If check (falseExpression site) (truth site))

                name =
                    { home = home
                    , name = "$inhabited/" ++ firstRule.definition.name.name
                    }

                definition =
                    { name = name
                    , quantified = []
                    , body =
                        expression site
                            (Function target boolType)
                            (Lambda [ parameter ] body)
                    }

                afterEmit =
                    emitDefinition home definition afterCheck
            in
            { afterEmit
                | consistency =
                    Dict.insert (typeName name) target afterEmit.consistency
            }


addObligations : Setup -> State -> State
addObligations setup state =
    List.foldl (addOwnerObligations setup) state (Dict.values setup.originals)


addOwnerObligations : Setup -> Module -> State -> State
addOwnerObligations setup owner state =
    List.foldl (addGroupObligations setup owner) state owner.definitions


addGroupObligations : Setup -> Module -> ( Bool, List Definition ) -> State -> State
addGroupObligations setup owner ( _, members ) state =
    List.foldl (addDefinitionObligations setup owner) state members


addDefinitionObligations : Setup -> Module -> Definition -> State -> State
addDefinitionObligations setup owner definition state =
    if
        Set.member definition.name.name owner.exports
            && not (Set.member (typeName definition.name) setup.ruleNames)
    then
        let
            result =
                Tuple.second (Types.split (typeOf definition.body))

            ( parameters, body ) =
                case formOf definition.body of
                    Lambda params inner ->
                        ( params, inner )

                    _ ->
                        ( [], definition.body )

            escapes =
                handedOff setup body
        in
        if
            containsType setup.types setup.grouped Nothing Set.empty result
                || not (List.isEmpty escapes)
        then
            addFunctionObligations setup owner definition result parameters body escapes state

        else
            state

    else
        state


addFunctionObligations :
    Setup
    -> Module
    -> Definition
    -> Type
    -> List Parameter
    -> Expr
    -> List Expr
    -> State
    -> State
addFunctionObligations setup owner definition result parameters body escapes state =
    let
        cross =
            providersOf setup owner body

        site =
            siteOf definition.body

        dataParameters =
            List.filter (\parameter -> not (isFunctionType parameter.kind)) parameters

        values =
            List.map
                (\parameter -> expression site parameter.kind (Local parameter.local []))
                parameters

        resultValue =
            expression site
                result
                (Apply
                    (expression site (typeOf definition.body) (Global definition.name []))
                    values
                )

        dataLocals =
            Set.fromList (List.map .local dataParameters)

        job =
            { owner = owner
            , definition = definition
            , site = site
            , result = result
            , escapes = escapes
            , dataParameters = dataParameters
            , parameters = parameters
            , resultValue = resultValue
            , dataLocals = dataLocals
            , cross = cross
            }
    in
    List.foldl (addTargetObligations setup job) state setup.targets


providersOf : Setup -> Module -> Expr -> Set TypeName
providersOf setup owner body =
    let
        go active (Expr _ _ form) =
            case form of
                Global callee _ ->
                    let
                        key =
                            typeName callee
                    in
                    if Set.member key active then
                        []

                    else
                        case Dict.get key setup.definitions of
                            Just called ->
                                if moduleKey callee.home /= moduleKey owner.home then
                                    if
                                        containsType setup.types
                                            setup.grouped
                                            Nothing
                                            Set.empty
                                            (Tuple.second (Types.split (typeOf called.body)))
                                    then
                                        [ key ]

                                    else
                                        []

                                else
                                    go (Set.insert key active) called.body

                            Nothing ->
                                []

                _ ->
                    Core.children form
                        |> List.concatMap (go active)
    in
    go Set.empty body |> Set.fromList


addTargetObligations : Setup -> TargetJob -> ( Type, List Rule ) -> State -> State
addTargetObligations setup job ( target, listed ) state =
    let
        involves =
            containsType setup.types setup.grouped (Just target) Set.empty job.result

        escaped =
            List.filter
                (\item ->
                    typeKey (typeOf item)
                        == typeKey target
                        && subsetOf (freeLocals item) job.dataLocals
                )
                job.escapes

        outside =
            List.filter
                (\item ->
                    typeKey (typeOf item)
                        == typeKey target
                        && not (subsetOf (freeLocals item) job.dataLocals)
                )
                job.escapes
    in
    if involves || not (List.isEmpty escaped) || not (List.isEmpty outside) then
        List.foldl
            (addRuleObligation setup job target involves escaped outside)
            state
            listed

    else
        state


addRuleObligation : Setup -> TargetJob -> Type -> Bool -> List Expr -> List Expr -> Rule -> State -> State
addRuleObligation setup job target involves escaped outside rule state =
    let
        chosen =
            if involves then
                job.parameters

            else
                job.dataParameters

        ( chosenAssumptions, afterAssumptions ) =
            ruleAssumptions setup job.site job.definition chosen state

        ( check, afterChecks ) =
            ruleChecks setup job.site involves rule escaped job.resultValue afterAssumptions

        wrapped =
            expression job.site boolType (If chosenAssumptions check (truth job.site))

        kind =
            ruleKind chosen

        name =
            { home = job.owner.home
            , name = job.definition.name.name ++ "/" ++ rule.label
            }

        obligationDefinition =
            ruleObligationDefinition job.site
                involves
                job.definition
                chosen
                wrapped
                kind
                name

        assumptionBody =
            ruleAssumptionBody job.site chosen chosenAssumptions kind

        bounded =
            ruleBounded setup job.result involves chosen escaped outside

        afterEmit =
            emitDefinition job.owner.home obligationDefinition afterChecks

        afterAssumption =
            { afterEmit
                | assumptions =
                    Dict.insert (typeName name) assumptionBody afterEmit.assumptions
                , obligations =
                    Dict.insert (typeName name) ( target, bounded ) afterEmit.obligations
            }
    in
    storeCross job.cross name afterAssumption


ruleAssumptions : Setup -> Int -> Definition -> List Parameter -> State -> ( Expr, State )
ruleAssumptions setup site definition chosen state =
    let
        chosenValues =
            List.map
                (\parameter -> expression site parameter.kind (Local parameter.local []))
                chosen

        entry =
            required setup.preconditions definition chosenValues

        ( assumptionChecks, afterAssumptions ) =
            mapState
                (validate setup site Nothing Set.empty 3)
                chosenValues
                state
    in
    ( conjunction site (assumptionChecks ++ entry), afterAssumptions )


ruleChecks : Setup -> Int -> Bool -> Rule -> List Expr -> Expr -> State -> ( Expr, State )
ruleChecks setup site involves rule escaped resultValue state =
    let
        toCheck =
            (if involves then
                [ resultValue ]

             else
                []
            )
                ++ escaped

        selected =
            Just (typeName rule.definition.name)

        ( checkedExpressions, afterChecks ) =
            mapState
                (validate setup site selected Set.empty 3)
                toCheck
                state
    in
    ( conjunction site checkedExpressions, afterChecks )


ruleKind : List Parameter -> Type
ruleKind chosen =
    List.foldr (\parameter rest -> Function parameter.kind rest) boolType chosen


ruleObligationDefinition :
    Int
    -> Bool
    -> Definition
    -> List Parameter
    -> Expr
    -> Type
    -> GlobalName
    -> Definition
ruleObligationDefinition site involves definition chosen wrapped kind name =
    let
        obligationBody =
            if List.isEmpty chosen then
                wrapped

            else
                expression site kind (Lambda chosen wrapped)
    in
    { name = name
    , quantified =
        if involves then
            definition.quantified

        else
            []
    , body = obligationBody
    }


ruleAssumptionBody : Int -> List Parameter -> Expr -> Type -> Expr
ruleAssumptionBody site chosen chosenAssumptions kind =
    if List.isEmpty chosen then
        chosenAssumptions

    else
        expression site kind (Lambda chosen chosenAssumptions)


ruleBounded : Setup -> Type -> Bool -> List Parameter -> List Expr -> List Expr -> Bool
ruleBounded setup result involves chosen escaped outside =
    (((if involves then
        [ result ]

       else
        []
      )
        ++ List.map .kind chosen
        ++ List.map typeOf escaped
     )
        |> List.any (incompleteType setup.types setup.grouped Set.empty)
    )
        || not (List.isEmpty outside)


storeCross : Set TypeName -> GlobalName -> State -> State
storeCross cross name state =
    if Set.isEmpty cross then
        state

    else
        { state
            | crossCalls = Set.insert (typeName name) state.crossCalls
            , delegates = Dict.insert (typeName name) cross state.delegates
        }


addLawAssumptions : Setup -> Set TypeName -> State -> State
addLawAssumptions setup forcedProperties state =
    List.foldl (addLawOwner setup forcedProperties) state (Dict.values setup.originals)


addLawOwner : Setup -> Set TypeName -> Module -> State -> State
addLawOwner setup forcedProperties owner state =
    let
        isSelected =
            setup.isCheck owner.home

        isForced =
            Set.toList forcedProperties
                |> List.any (\key -> nameModule key == moduleKey owner.home)
    in
    if isSelected || isForced then
        List.foldl (addLawGroup setup forcedProperties owner isSelected) state owner.definitions

    else
        state


addLawGroup :
    Setup
    -> Set TypeName
    -> Module
    -> Bool
    -> ( Bool, List Definition )
    -> State
    -> State
addLawGroup setup forcedProperties owner isSelected ( _, members ) state =
    List.foldl
        (addLawDefinition setup forcedProperties owner isSelected)
        state
        members


addLawDefinition :
    Setup
    -> Set TypeName
    -> Module
    -> Bool
    -> Definition
    -> State
    -> State
addLawDefinition setup forcedProperties owner isSelected definition state =
    if
        (isSelected || Set.member (typeName definition.name) forcedProperties)
            && Set.member definition.name.name owner.exports
            && typeKey (Tuple.second (Types.split (typeOf definition.body)))
            == typeKey boolType
            && not (Set.member (typeName definition.name) setup.ruleNames)
    then
        case formOf definition.body of
            Lambda parameters body ->
                applyLawDefinition setup owner definition parameters body state

            _ ->
                state

    else
        state


applyLawDefinition : Setup -> Module -> Definition -> List Parameter -> Expr -> State -> State
applyLawDefinition setup owner definition parameters body state =
    let
        site =
            siteOf definition.body

        values =
            List.map
                (\parameter -> expression site parameter.kind (Local parameter.local []))
                parameters

        own =
            required setup.preconditions definition values

        ( checked, afterChecks ) =
            mapState
                (validate setup site Nothing Set.empty 3)
                values
                state

        assumed =
            checked ++ own |> List.filter (\condition -> condition /= truth site)

        assumptionBody =
            expression site
                (typeOf definition.body)
                (Lambda parameters (conjunction site assumed))

        afterAssumption =
            { afterChecks
                | assumptions =
                    Dict.insert (typeName definition.name) assumptionBody afterChecks.assumptions
            }

        wrapped =
            expression site boolType (If (conjunction site assumed) body (truth site))

        replacedBody =
            expression site (typeOf definition.body) (Lambda parameters wrapped)
    in
    -- A rule that assumes nothing needs no samples to show that this ever holds.
    if List.isEmpty assumed then
        afterChecks

    else
        replaceDefinition { definition | body = replacedBody } afterAssumption


renameAssumptions : State -> State
renameAssumptions state =
    let
        renameOne ( key, body ) ( made, current ) =
            let
                property =
                    nameFromKey key

                newName =
                    { property | name = "$eligible/" ++ property.name }

                definition =
                    { name = newName, quantified = [], body = body }

                afterAppend =
                    appendDefinition property.home definition current

                reference =
                    expression (siteOf body) (typeOf body) (Global newName [])

                madeNext =
                    ( key, reference ) :: made
            in
            ( madeNext, afterAppend )

        ( renamedReversed, final ) =
            List.foldl renameOne ( [], state ) (Dict.toList state.assumptions)

        renamed =
            Dict.fromList (List.reverse renamedReversed)
    in
    { final | assumptions = renamed }


prepare : (ModuleId -> Bool) -> Modules -> Prepared
prepare isCheck modules =
    prepareWith isCheck Set.empty Dict.empty modules


prepareWith :
    (ModuleId -> Bool)
    -> Set TypeName
    -> Dict TypeName Expr
    -> Modules
    -> Prepared
prepareWith isCheck forcedProperties preconditions modules =
    let
        ( setup, initial ) =
            buildSetup isCheck preconditions modules

        afterConsistency =
            addConsistency setup initial

        afterObligations =
            addObligations setup afterConsistency

        afterLaws =
            addLawAssumptions setup forcedProperties afterObligations

        final =
            renameAssumptions afterLaws
    in
    { modules = settled final
    , forced = final.forced
    , consistency = final.consistency
    , obligations = final.obligations
    , rules = setup.rules
    , problems = []
    , delegates = final.delegates
    , crossCalls = final.crossCalls
    , assumptions = final.assumptions
    }
