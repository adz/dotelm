module Proof.InputsTests exposing (all)

import Checked exposing (GlobalName, ModuleId, Type(..), typeName)
import Core exposing (Expr(..), TypeDefinition)
import Dict
import Proof.Inputs as Inputs
import Proof.Model as Model exposing (Form(..), Plan, Shape)
import Proof.Primitives as Primitives exposing (Operation(..))
import Proof.Samples as Samples
import Set


all : List ( String, Bool )
all =
    [ ( "primitives have the reviewed views and descriptions", primitivesReviewed )
    , ( "make numbers bits and texts in slot order", makeSlots )
    , ( "make lists use bounded selections", makeList )
    , ( "make reports unsupported types and shapes", makeErrors )
    , ( "sample unsized rounds follow the small edge values", sampleUnsizedRounds )
    , ( "sample sized rounds cycle variants and modes", sampleSizedRounds )
    , ( "sample reports the next seed", sampleSeed )
    , ( "show prints records, tuples, cases, lists and choices", showComposite )
    , ( "show prints functions as comparisons", showFunction )
    , ( "texts finds text slots in every shape", textsInShapes )
    , ( "globals names every called definition", globalsNamed )
    , ( "function results and rule outputs follow shape order", ruleOutputs )
    , ( "recursive types need sampled finite values", recursiveSampled )
    , ( "sampled readers name forms and write numbers", sampledReaders )
    , ( "sampled arguments and decode read the numbers", sampledArguments )
    ]


coreHome : List String -> ModuleId
coreHome moduleName =
    { package = "elm/core@1.0.5", name = moduleName }


stringType : Type
stringType =
    Named { home = coreHome [ "String" ], name = "String" } []


primitivesReviewed : Bool
primitivesReviewed =
    Dict.size Primitives.byView
        == 23
        && Set.size Primitives.views
        == 23
        && Dict.get "Elm.Kernel.Utils.lt" Primitives.byView
        == Just (Compare False False)
        && Dict.get "Elm.Kernel.Utils.gt" Primitives.byView
        == Just (Compare True False)
        && Dict.get "Elm.Kernel.Utils.le" Primitives.byView
        == Just (Compare True True)
        && Dict.get "Elm.Kernel.Utils.ge" Primitives.byView
        == Just (Compare False True)
        && Dict.get "Elm.Kernel.String.toInt" Primitives.byView
        == Just AnyResult
        && Primitives.describe Add
        == "exact on 64-bit Int; a result outside the Int range is a fault"
        && Primitives.describe (Compare False False)
        == "exact on Int, signed"
        && Primitives.describe SamplingOnly
        == "not modelled: a property that uses it is tested by running it, never proved"


makeSlots : Bool
makeSlots =
    Inputs.make Dict.empty [ Inputs.intType, Inputs.boolType, stringType ]
        == Ok
            { arguments =
                [ { kind = Inputs.intType, form = WholeSlot 0 }
                , { kind = Inputs.boolType, form = BitSlot 1 }
                , { kind = stringType, form = TextSlot 2 }
                ]
            , bits = [ False, True, False ]
            , isBounded = False
            , sizes = []
            }
        && Inputs.make Dict.empty [ Inputs.boolType, Inputs.intType ]
        == Ok
            { arguments =
                [ { kind = Inputs.boolType, form = BitSlot 0 }
                , { kind = Inputs.intType, form = WholeSlot 1 }
                ]
            , bits = [ True, False ]
            , isBounded = False
            , sizes = []
            }


makeList : Bool
makeList =
    case Inputs.make Dict.empty [ Inputs.listType ] of
        Err _ ->
            False

        Ok plan ->
            let
                nil =
                    { kind = Inputs.listType, form = NilShape }

                expectedForm =
                    SelectShape 0
                        nil
                        { kind = Inputs.listType
                        , form =
                            ConsShape
                                { kind = Inputs.intType, form = WholeSlot 1 }
                                { kind = Inputs.listType
                                , form =
                                    SelectShape 2
                                        nil
                                        { kind = Inputs.listType
                                        , form =
                                            ConsShape
                                                { kind = Inputs.intType, form = WholeSlot 3 }
                                                { kind = Inputs.listType
                                                , form =
                                                    SelectShape 4
                                                        nil
                                                        { kind = Inputs.listType
                                                        , form =
                                                            ConsShape
                                                                { kind = Inputs.intType, form = WholeSlot 5 }
                                                                nil
                                                        }
                                                }
                                        }
                                }
                        }
            in
            plan.bits
                == [ True, False, True, False, True, False ]
                && plan.isBounded
                && List.isEmpty plan.sizes
                && Inputs.show plan (Tuple.first (Inputs.sample plan 1 0))
                == "[1, 1, 1]"
                && (case plan.arguments of
                        [ argument ] ->
                            argument.form == expectedForm

                        _ ->
                            False
                   )


makeErrors : Bool
makeErrors =
    let
        unknown =
            { home = { package = "app", name = [ "Mod" ] }, name = "Thing" }
    in
    Inputs.make Dict.empty [ Named unknown [] ]
        == Err "input type Mod.Thing is not generated"
        && Inputs.make Dict.empty [ Variable 5 ]
        == Err "input type '5 needs a concrete, closed data annotation"
        && Inputs.make Dict.empty [ floatType ]
        == Err "recursive input: these are tried, not proved"
        && Inputs.make Dict.empty [ Function Inputs.intType Inputs.intType ]
        == Ok unitFunctionPlan
        && Inputs.make Dict.empty [ Function (Function Inputs.intType Inputs.intType) Inputs.intType ]
        == Err "function domains containing functions are not generated"
        && Inputs.make Dict.empty [ Tuple (List.repeat 256 Inputs.intType) ]
        == Err "input shape exceeds 256 parts"


floatType : Type
floatType =
    Named { home = coreHome [ "Basics" ], name = "Float" } []


unitFunctionPlan : Plan
unitFunctionPlan =
    { arguments =
        [ { kind = Function Inputs.intType Inputs.intType
          , form =
                FunctionShape
                    [ { kind = Inputs.intType, form = WholeSlot 0 } ]
                    { kind = Inputs.intType, form = WholeSlot 1 }
                    { kind = Inputs.intType, form = WholeSlot 2 }
          }
        ]
    , bits = [ False, False, False ]
    , isBounded = False
    , sizes = []
    }


sampleUnsizedRounds : Bool
sampleUnsizedRounds =
    case Inputs.make Dict.empty [ Inputs.intType, Inputs.boolType, stringType ] of
        Err _ ->
            False

        Ok plan ->
            [ ( 0, "0 True \"\"" )
            , ( 1, "1 False \"a\"" )
            , ( 2, "(-1) True \"b\"" )
            , ( 3, "(-9223372036854775808) False \"0\"" )
            , ( 7, "0 False \" \"" )
            , ( 8, "1 True \"a b\"" )
            ]
                |> List.all
                    (\( round, expected ) ->
                        let
                            ( values, nextSeed ) =
                                Inputs.sample plan round 77
                        in
                        Inputs.show plan values == expected && nextSeed == 77
                    )


chainName : GlobalName
chainName =
    { home = { package = "app", name = [ "Shapes" ] }, name = "Chain" }


chainType : Type
chainType =
    Named chainName []


endCase : { owner : GlobalName, index : Int, name : String, arity : Int }
endCase =
    { owner = chainName, index = 0, name = "End", arity = 0 }


linkCase : { owner : GlobalName, index : Int, name : String, arity : Int }
linkCase =
    { owner = chainName, index = 1, name = "Link", arity = 2 }


chainTypes : Dict.Dict ( ( String, List String ), String ) TypeDefinition
chainTypes =
    Dict.fromList
        [ ( typeName chainName
          , { name = chainName
            , parameters = []
            , parameterNames = []
            , partRules = []
            , cases =
                [ ( endCase, [] )
                , ( linkCase, [ Inputs.intType, chainType ] )
                ]
            }
          )
        ]


sampleSizedRounds : Bool
sampleSizedRounds =
    case Inputs.makeSampled Set.empty chainTypes Dict.empty [ chainType ] 2 of
        Err _ ->
            False

        Ok plan ->
            let
                expectedRounds =
                    [ ( 0, "End" )
                    , ( 1, "(Link 0 End)" )
                    , ( 2, "(Link 0 (Link 0 End))" )
                    , ( 3, "End" )
                    , ( 4, "(Link 1 End)" )
                    , ( 5, "(Link 1 (Link 1 End))" )
                    , ( 7, "(Link (-1) End)" )
                    , ( 8, "(Link (-1) (Link (-1) End))" )
                    , ( 10, "(Link 0 End)" )
                    ]
            in
            plan.bits
                == [ False, False, False ]
                && plan.isBounded
                && plan.sizes
                == [ 0, 1, 2 ]
                && List.all
                    (\( round, expected ) ->
                        Inputs.show plan (Tuple.first (Inputs.sample plan round 3)) == expected
                    )
                    expectedRounds


sampleSeed : Bool
sampleSeed =
    case Inputs.make Dict.empty [ Inputs.intType ] of
        Err _ ->
            False

        Ok plan ->
            let
                ( first, afterFirst ) =
                    Inputs.sample plan 9 0

                ( again, afterAgain ) =
                    Inputs.sample plan 9 0

                ( next, afterNext ) =
                    Inputs.sample plan 9 afterFirst
            in
            first
                == again
                && afterFirst
                == afterAgain
                && afterFirst
                /= 0
                && afterFirst
                > 0
                && afterFirst
                < 2147483647
                && next
                /= first
                && afterNext
                > 0
                && afterNext
                < 2147483647


showComposite : Bool
showComposite =
    let
        recordShape =
            { kind = Inputs.intType
            , form =
                RecordShape
                    [ ( "a", { kind = Inputs.intType, form = WholeSlot 0 } )
                    , ( "b", { kind = Inputs.boolType, form = BitSlot 1 } )
                    ]
            }

        tupleShape =
            { kind = Inputs.intType
            , form =
                TupleShape
                    [ { kind = Inputs.intType, form = WholeSlot 2 }
                    , { kind = Inputs.boolType, form = BitSlot 3 }
                    ]
            }

        pairCase =
            { owner = { home = { package = "app", name = [ "M" ] }, name = "Pair" }
            , index = 0
            , name = "Pair"
            , arity = 1
            }

        caseShape =
            { kind = Inputs.intType
            , form = CaseShape pairCase [] [ { kind = Inputs.intType, form = WholeSlot 4 } ]
            }

        listShape =
            { kind = Inputs.listType
            , form =
                ConsShape
                    { kind = Inputs.intType, form = WholeSlot 5 }
                    { kind = Inputs.listType, form = NilShape }
            }

        pickShape =
            { kind = Inputs.intType
            , form =
                PickShape 6
                    [ { kind = Inputs.intType, form = WholeSlot 7 }
                    , { kind = Inputs.intType, form = WholeSlot 8 }
                    ]
            }

        plan =
            { arguments = [ recordShape, tupleShape, caseShape, listShape, pickShape ]
            , bits = [ False, True, False, True, False, False, False, False, False ]
            , isBounded = False
            , sizes = []
            }
    in
    Inputs.show plan
        [ "-2", "1", "0", "1", "-5", "7", "1", "3", "9" ]
        == "{ a = (-2), b = True } (0, True) (Pair (-5)) [7] 9"
        && Inputs.texts plan
        == Set.empty


showFunction : Bool
showFunction =
    let
        functionShape =
            { kind = Function Inputs.intType Inputs.intType
            , form =
                FunctionShape
                    [ { kind = Inputs.intType, form = WholeSlot 2 } ]
                    { kind = Inputs.intType, form = WholeSlot 0 }
                    { kind = Inputs.intType, form = WholeSlot 1 }
            }

        plan =
            { arguments = [ functionShape ]
            , bits = [ False, False, False ]
            , isBounded = False
            , sizes = []
            }
    in
    Inputs.show plan [ "3", "4", "0" ]
        == "(\\arg1 -> if arg1 == 0 then 3 else 4)"


textsInShapes : Bool
textsInShapes =
    let
        textSlot5 =
            { kind = stringType, form = TextSlot 5 }

        textSlot3 =
            { kind = stringType, form = TextSlot 3 }

        plan =
            { arguments =
                [ { kind = Inputs.intType
                  , form =
                        RecordShape
                            [ ( "first", textSlot3 )
                            , ( "second"
                              , { kind = Inputs.intType
                                , form =
                                    FunctionShape
                                        []
                                        textSlot5
                                        { kind = Inputs.intType, form = WholeSlot 0 }
                                }
                              )
                            ]
                  }
                ]
            , bits = List.repeat 6 False
            , isBounded = False
            , sizes = []
            }
    in
    Inputs.texts plan == Set.fromList [ 3, 5 ]


globalsNamed : Bool
globalsNamed =
    let
        first =
            { home = { package = "app", name = [ "A" ] }, name = "one" }

        second =
            { home = { package = "app", name = [ "B" ] }, name = "two" }

        plan =
            { arguments =
                [ { kind = Inputs.intType, form = CallShape first [] }
                , { kind = Inputs.intType
                  , form =
                        RecordShape
                            [ ( "nested", { kind = Inputs.intType, form = CallShape second [] } ) ]
                  }
                ]
            , bits = []
            , isBounded = True
            , sizes = []
            }
    in
    Inputs.globals plan == Set.fromList [ typeName first, typeName second ]


ruleOutputs : Bool
ruleOutputs =
    let
        intShape =
            { kind = Inputs.intType, form = WholeSlot 0 }

        boolShape =
            { kind = Inputs.boolType, form = BitSlot 1 }

        functionShape =
            { kind = Function Inputs.intType Inputs.boolType
            , form = FunctionShape [] intShape boolShape
            }

        plan =
            { arguments =
                [ { kind = Inputs.intType, form = TupleShape [ intShape, boolShape ] }
                , functionShape
                ]
            , bits = [ False, True ]
            , isBounded = False
            , sizes = []
            }

        rules =
            Dict.fromList
                [ ( Model.typeKey Inputs.intType, [ "whole" ] )
                , ( Model.typeKey Inputs.boolType, [ "bit" ] )
                ]
    in
    Inputs.functionRuleOutputs rules plan
        == [ ( intShape, [ "whole" ] )
           , ( boolShape, [ "bit" ] )
           ]
        && List.map Model.typeKey (Inputs.functionResults plan)
        == [ Model.typeKey Inputs.intType ]


recursiveSampled : Bool
recursiveSampled =
    let
        cycleName =
            { home = { package = "app", name = [ "Shapes" ] }, name = "Cycle" }

        cycleType =
            Named cycleName []

        cycleCase =
            { owner = cycleName, index = 0, name = "Cycle", arity = 1 }

        cycleTypes =
            Dict.fromList
                [ ( typeName cycleName
                  , { name = cycleName
                    , parameters = []
                    , parameterNames = []
                    , partRules = []
                    , cases = [ ( cycleCase, [ cycleType ] ) ]
                    }
                  )
                ]

        missingName =
            { home = { package = "app", name = [ "Shapes" ] }, name = "Missing" }
    in
    Inputs.make cycleTypes [ cycleType ]
        == Err "recursive input type has no finite bound"
        && Inputs.makeSampled Set.empty cycleTypes Dict.empty [ cycleType ] 3
        == Err "recursive input type has no finite value"
        && Inputs.makeSampled Set.empty
            chainTypes
            Dict.empty
            [ Named missingName [] ]
            2
        == Err "input type Shapes.Missing is not generated"


sampledReaders : Bool
sampledReaders =
    case Inputs.makeSampled Set.empty chainTypes Dict.empty [ chainType ] 2 of
        Err _ ->
            False

        Ok plan ->
            let
                home =
                    { package = "app", name = [ "Reading" ] }

                compiled =
                    Samples.readers home [ plan ]

                names =
                    Samples.definitions compiled |> List.map (\definition -> definition.name.name)
            in
            names
                == [ "read0", "read1" ]
                && Samples.numbers (Samples.writing compiled plan) [ "2", "0", "0" ]
                == [ "1", "0", "1", "0", "0" ]
                && Samples.numbers (Samples.writing compiled plan) [ "1", "0", "0" ]
                == [ "1", "0", "0" ]


sampledArguments : Bool
sampledArguments =
    let
        home =
            { package = "app", name = [ "Reading" ] }

        input =
            Expr Inputs.listType 0 (Core.Local 0 [])

        firstTail =
            Expr Inputs.listType 0 (Core.Part input Core.Tail)

        secondTail =
            Expr Inputs.listType 0 (Core.Part firstTail Core.Tail)

        readWhole =
            Samples.decode input { kind = Inputs.intType, form = WholeSlot 2 }

        expectedWhole =
            Expr Inputs.intType 0 (Core.Part secondTail Core.Head)

        simplePlan =
            { arguments =
                [ { kind = Inputs.intType, form = WholeSlot 0 }
                , { kind = Inputs.boolType, form = BitSlot 1 }
                ]
            , bits = [ False, True ]
            , isBounded = False
            , sizes = []
            }

        compiled =
            Samples.readers home [ simplePlan ]

        made =
            Samples.arguments compiled
                simplePlan
                input
                (\values -> Expr Inputs.intType 0 (Core.Tuple values))
    in
    readWhole
        == expectedWhole
        && (case made of
                Expr _ _ (Core.Tuple items) ->
                    List.length items == 2

                _ ->
                    False
           )
