module Proof.TranslateTests exposing (all)

import Checked exposing (GlobalName, ModuleId, Type(..), typeName)
import Core
import Dict
import Proof.Inputs as Inputs
import Proof.Model as Model exposing (Context, Plan)
import Proof.Terms as Terms exposing (Term(..), Terms)
import Proof.Translate exposing (Question, question)
import Set


all : List ( String, Bool )
all =
    [ ( "a true property has false violation", trueProperty )
    , ( "an integer equals itself through an input", inputEquality )
    , ( "the smallest integer literal is accepted", minimumInteger )
    , ( "a literal outside signed 64 bits is unsupported", outOfRangeInteger )
    , ( "different float literals need a floating model", differentFloats )
    , ( "equal float spellings are one literal", equalFloatSpellings )
    , ( "a non-Bool condition is not modelled", nonBoolCondition )
    , ( "non-Int arithmetic is not modelled", nonIntArithmetic )
    , ( "equality on functions is not modelled", functionEquality )
    , ( "distinct opaque evaluations are unknown", opaqueEquality )
    , ( "a missing projection field is unsupported", missingProjection )
    , ( "an unreachable exhaustive match is unsupported", unreachableMatch )
    , ( "recursive inputs are sampled, not proved", recursiveInput )
    , ( "more than 4096 input bits are unsupported", tooManyBits )
    , ( "a function input is reported", functionInputReported )
    ]


rootName : GlobalName
rootName =
    { home = { package = "app", name = [ "Check" ] }, name = "p" }


coreName : List String -> String -> GlobalName
coreName moduleName className =
    { home = { package = "elm/core@1.0.5", name = moduleName }, name = className }


floatType : Type
floatType =
    Named (coreName [ "Basics" ] "Float") []


tokenName : GlobalName
tokenName =
    { home = { package = "app", name = [ "Token" ] }, name = "Token" }


tokenType : Type
tokenType =
    Named tokenName []


expression : Type -> Core.Form -> Core.Expr
expression kind form =
    Core.Expr kind 0 form


constant : Type -> Core.Constant -> Core.Expr
constant kind value =
    expression kind (Core.Constant value)


local : Type -> Int -> Core.Expr
local kind identity =
    expression kind (Core.Local identity [])


lambdaBool : Int -> Type -> Core.Expr -> Core.Expr
lambdaBool identity argumentKind body =
    expression (Function argumentKind Inputs.boolType)
        (Core.Lambda [ { local = identity, name = "value", kind = argumentKind } ] body)


externalApply : String -> Type -> List Core.Expr -> Type -> Core.Expr
externalApply view functionKind arguments resultKind =
    expression resultKind
        (Core.Apply
            (expression functionKind (Core.External view []))
            arguments
        )


equalityFunctionType : Type -> Type -> Type
equalityFunctionType left right =
    Function left (Function right Inputs.boolType)


ranges : Core.Definition -> Dict.Dict ( ( String, List String ), String ) Core.Definition
ranges root =
    Dict.singleton (typeName root.name) root


contextOf : Core.Definition -> Context
contextOf root =
    Model.contextOf (ranges root)


definition : Core.Expr -> Core.Definition
definition body =
    { name = rootName, quantified = [], body = body }


noArguments : Plan
noArguments =
    { arguments = [], bits = [], isBounded = False, sizes = [] }


reasonOf :
    Result ( GlobalName, Int, Model.Reason ) Question
    -> Maybe Model.Reason
reasonOf result =
    case result of
        Err ( _, _, reason ) ->
            Just reason

        Ok _ ->
            Nothing


violationOf :
    Result ( GlobalName, Int, Model.Reason ) Question
    -> Maybe Term
violationOf result =
    case result of
        Err _ ->
            Nothing

        Ok answer ->
            Just answer.violation


hasFunctionInputsOf :
    Result ( GlobalName, Int, Model.Reason ) Question
    -> Maybe Bool
hasFunctionInputsOf result =
    case result of
        Err _ ->
            Nothing

        Ok answer ->
            Just answer.hasFunctionInputs


literalBool : Bool -> Core.Expr
literalBool value =
    constant Inputs.boolType (Core.Bool value)


trueProperty : Bool
trueProperty =
    let
        root =
            definition (literalBool True)
    in
    violationOf (question (contextOf root) root noArguments) == Just No


inputEquality : Bool
inputEquality =
    let
        body =
            lambdaBool 7
                Inputs.intType
                (externalApply "Elm.Kernel.Utils.equal"
                    (equalityFunctionType Inputs.intType Inputs.intType)
                    [ local Inputs.intType 7, local Inputs.intType 7 ]
                    Inputs.boolType
                )

        root =
            definition body

        plan =
            { arguments = [ { kind = Inputs.intType, form = Model.WholeSlot 0 } ]
            , bits = [ False ]
            , isBounded = False
            , sizes = []
            }
    in
    violationOf (question (contextOf root) root plan) == Just No


minimumInteger : Bool
minimumInteger =
    let
        smallest =
            constant Inputs.intType (Core.Number "-9223372036854775808")

        body =
            externalApply "Elm.Kernel.Utils.equal"
                (equalityFunctionType Inputs.intType Inputs.intType)
                [ smallest, smallest ]
                Inputs.boolType

        root =
            definition body
    in
    violationOf (question (contextOf root) root noArguments) == Just No


outOfRangeInteger : Bool
outOfRangeInteger =
    let
        root =
            definition (constant Inputs.intType (Core.Number "9223372036854775808"))
    in
    reasonOf (question (contextOf root) root noArguments)
        == Just (Model.Unsupported "literal is outside signed 64-bit Int")


differentFloats : Bool
differentFloats =
    let
        body =
            externalApply "Elm.Kernel.Utils.equal"
                (equalityFunctionType floatType floatType)
                [ constant floatType (Core.Number "0.5"), constant floatType (Core.Number "0.6") ]
                Inputs.boolType

        root =
            definition body
    in
    reasonOf (question (contextOf root) root noArguments)
        == Just (Model.Unsupported "equality of different Float literals is not modelled")


equalFloatSpellings : Bool
equalFloatSpellings =
    let
        body =
            externalApply "Elm.Kernel.Utils.equal"
                (equalityFunctionType floatType floatType)
                [ constant floatType (Core.Number "0.5"), constant floatType (Core.Number "5e-1") ]
                Inputs.boolType

        root =
            definition body
    in
    violationOf (question (contextOf root) root noArguments) == Just No


nonBoolCondition : Bool
nonBoolCondition =
    let
        body =
            expression Inputs.boolType
                (Core.If
                    (constant Inputs.intType (Core.Number "1"))
                    (literalBool True)
                    (literalBool False)
                )

        root =
            definition body
    in
    reasonOf (question (contextOf root) root noArguments)
        == Just (Model.Unsupported "a non-Bool condition is not modelled")


nonIntArithmetic : Bool
nonIntArithmetic =
    let
        addType =
            Function Inputs.intType (Function Inputs.intType Inputs.intType)

        body =
            externalApply "Elm.Kernel.Basics.add"
                addType
                [ literalBool True, literalBool False ]
                Inputs.intType

        root =
            definition body
    in
    reasonOf (question (contextOf root) root noArguments)
        == Just (Model.Unsupported "non-Int arithmetic is not modelled")


functionEquality : Bool
functionEquality =
    let
        functionType =
            Function Inputs.intType Inputs.intType

        body =
            lambdaBool 0
                functionType
                (externalApply "Elm.Kernel.Utils.equal"
                    (equalityFunctionType functionType functionType)
                    [ local functionType 0, local functionType 0 ]
                    Inputs.boolType
                )

        root =
            definition body

        plan =
            { arguments =
                [ { kind = functionType
                  , form =
                        Model.FunctionShape
                            [ { kind = Inputs.intType, form = Model.WholeSlot 0 } ]
                            { kind = Inputs.intType, form = Model.WholeSlot 1 }
                            { kind = Inputs.intType, form = Model.WholeSlot 2 }
                  }
                ]
            , bits = [ False, False, False ]
            , isBounded = False
            , sizes = []
            }
    in
    reasonOf (question (contextOf root) root plan)
        == Just (Model.Unsupported "equality on functions is not modelled")


opaqueEquality : Bool
opaqueEquality =
    let
        lengthType =
            Function Inputs.intType tokenType

        lengthCall =
            externalApply "Elm.Kernel.String.length"
                lengthType
                [ constant Inputs.intType (Core.Number "1") ]
                tokenType

        body =
            externalApply "Elm.Kernel.Utils.equal"
                (equalityFunctionType tokenType tokenType)
                [ lengthCall, lengthCall ]
                Inputs.boolType

        root =
            definition body

        base =
            contextOf root

        context =
            { base
                | reviewed = Set.singleton "Elm.Kernel.String.length"
                , opaque = Set.singleton (typeName tokenName)
            }
    in
    reasonOf (question context root noArguments)
        == Just
            (Model.Unsupported "equality of different opaque evaluations is unknown; compare observable data instead")


missingProjection : Bool
missingProjection =
    let
        tupleType =
            Tuple [ Inputs.intType, Inputs.intType ]

        body =
            lambdaBool 0
                tupleType
                (expression Inputs.intType (Core.Part (local tupleType 0) (Core.Item 2)))

        root =
            definition body

        plan =
            { arguments =
                [ { kind = tupleType
                  , form =
                        Model.TupleShape
                            [ { kind = Inputs.intType, form = Model.WholeSlot 0 }
                            , { kind = Inputs.intType, form = Model.WholeSlot 1 }
                            ]
                  }
                ]
            , bits = [ False, False ]
            , isBounded = False
            , sizes = []
            }
    in
    reasonOf (question (contextOf root) root plan)
        == Just (Model.Unsupported "projection has no such field")


unreachableMatch : Bool
unreachableMatch =
    let
        unitExpression =
            constant Unit Core.Unit

        badExpression =
            expression Unit
                (Core.Match
                    (literalBool False)
                    (Core.Switch Core.SubjectPlace
                        [ ( Core.ConstantTest (Core.Bool True), Core.Leaf 0 [] ) ]
                        Nothing
                    )
                    [ Core.Branch [] unitExpression ]
                )

        body =
            expression Inputs.boolType
                (Core.Let
                    (Core.Group False
                        [ Core.Binding 12 "bad" [] badExpression ]
                    )
                    (literalBool True)
                )

        root =
            definition body
    in
    reasonOf (question (contextOf root) root noArguments)
        == Just (Model.Unsupported "an exhaustive match had no reachable case")


recursiveInput : Bool
recursiveInput =
    let
        root =
            definition (literalBool True)

        plan =
            { arguments =
                [ { kind = Inputs.intType
                  , form =
                        Model.PickShape 0
                            [ { kind = Inputs.intType, form = Model.WholeSlot 1 } ]
                  }
                ]
            , bits = [ True, False ]
            , isBounded = False
            , sizes = [ 1 ]
            }
    in
    reasonOf (question (contextOf root) root plan)
        == Just (Model.Unsupported "recursive inputs are sampled, not proved by induction")


tooManyBits : Bool
tooManyBits =
    let
        root =
            definition (literalBool True)

        plan =
            { arguments = []
            , bits = List.repeat 4097 False
            , isBounded = False
            , sizes = []
            }
    in
    reasonOf (question (contextOf root) root plan)
        == Just (Model.Unsupported "symbolic inputs exceed 4096 bits")


functionInputReported : Bool
functionInputReported =
    let
        functionType =
            Function Inputs.intType Inputs.intType

        body =
            lambdaBool 0 functionType (literalBool True)

        root =
            definition body

        plan =
            { arguments =
                [ { kind = functionType
                  , form =
                        Model.FunctionShape
                            [ { kind = Inputs.intType, form = Model.WholeSlot 0 } ]
                            { kind = Inputs.intType, form = Model.WholeSlot 1 }
                            { kind = Inputs.intType, form = Model.WholeSlot 2 }
                  }
                ]
            , bits = [ False, False, False ]
            , isBounded = False
            , sizes = []
            }
    in
    let
        result =
            question (contextOf root) root plan
    in
    violationOf result == Just No && hasFunctionInputsOf result == Just True
