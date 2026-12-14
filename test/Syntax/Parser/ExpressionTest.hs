{-# LANGUAGE OverloadedStrings #-}

module Syntax.Parser.ExpressionTest
    ( tests
    ) where

import Data.Foldable (traverse_)
import Data.List.NonEmpty (NonEmpty ((:|)))
import Data.Text (Text)
import Data.Text qualified as Text

import Text.Megaparsec (errorBundlePretty)

import Hedgehog (Property, PropertyT, annotate, failure, property, withTests, (===))
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.Hedgehog (testPropertyNamed)

import Cverity.Syntax.AST.Declaration.Initializer
    ( Designator (MemberDesignator)
    , Initializer (ExpressionInitializer)
    , InitializerList (InitializerList)
    )
import Cverity.Syntax.AST.Expression (Expression (..))
import Cverity.Syntax.AST.Expression.CompoundLiteral
    ( CompoundLiteral (CompoundLiteral)
    , CompoundStorage (ConstexprStorage, StaticStorage)
    )
import Cverity.Syntax.AST.Expression.GenericSelection
    ( GenericAssociation (TypeAssociation)
    , GenericAssociations (WithDefault, WithoutDefault)
    , GenericSelection (GenericSelection)
    )
import Cverity.Syntax.AST.Expression.Identifier (Identifier (Identifier))
import Cverity.Syntax.AST.Expression.Literal
    ( IntegerBase (Decimal)
    , IntegerLength (DefaultLength)
    , IntegerLiteral (IntegerConstant)
    , IntegerSuffix (IntegerSuffix)
    , Literal (BooleanLiteral, IntegerLiteral)
    )
import Cverity.Syntax.AST.Expression.MemberAccess (MemberAccess (DirectMember, PointerMember))
import Cverity.Syntax.AST.Expression.Operator
    ( AssignmentOperator (..)
    , BinaryOperator (..)
    , Operator (..)
    , UnaryOperator (..)
    , assignmentOperatorText
    , binaryOperatorText
    , unaryOperatorText
    )
import Cverity.Syntax.AST.TypeName (TypeName (TypeName))
import Cverity.Syntax.AST.TypeName.Qualifiers
    ( PointerLayer (PointerLayer)
    , TypeQualifier (ConstQualifier, VolatileQualifier)
    )
import Cverity.Syntax.AST.TypeName.Specifiers
    ( EnumSpecifier (EnumReference)
    , SpecifierQualifierList (SpecifierQualifierList)
    , StructOrUnionSpecifier (StructOrUnionReference)
    , TypeSpecifier (..)
    )
import Cverity.Syntax.AST.TypeName.TypeShapes
    ( ArrayBound (ExpressionBound, OmittedBound)
    , ArrayShape (ArrayShape)
    , FunctionParameters (FixedParameters)
    , FunctionShape (FunctionShape)
    , Parameter (Parameter)
    , ParameterShape (UnnamedParameter)
    , PointerShape (PointerShape)
    , TypeShape (Array, Function, Pointer, TypeNameSlot)
    )
import Cverity.Syntax.Parser (parse)
import Cverity.Syntax.Parser.Expression (expression)

unary :: UnaryOperator -> Expression -> Expression
unary operator operand = OperatorExpression (UnaryApplication operator operand)

binary :: BinaryOperator -> Expression -> Expression -> Expression
binary operator left right = OperatorExpression (BinaryApplication operator left right)

assignment :: AssignmentOperator -> Expression -> Expression -> Expression
assignment operator left right = OperatorExpression (AssignmentApplication operator left right)

decimal :: Integer -> Expression
decimal value = Literal (IntegerLiteral (IntegerConstant Decimal value (IntegerSuffix Nothing DefaultLength)))

checkExpression :: Text -> Expression -> PropertyT IO ()
checkExpression source expected = do
    annotate (show source)
    case parse expression "<expression>" source of
        Left err -> annotate (errorBundlePretty err) >> failure
        Right result -> result === expected

unaryOperators :: Property
unaryOperators = withTests 1 $ property $ do
    let checkPrefix operator = checkExpression (unaryOperatorText operator <> "1") (unary operator (decimal 1))
    let checkPostfix operator = checkExpression ("1" <> unaryOperatorText operator) (unary operator (decimal 1))
    traverse_
        checkPrefix
        [PreIncrement, PreDecrement, UnaryPlus, Negate, AddressOf, Dereference, LogicalNot, BitwiseNot]
    traverse_ checkPostfix [PostIncrement, PostDecrement]
    checkExpression "!-1++--" $
        unary
            LogicalNot
            (unary Negate (unary PostDecrement (unary PostIncrement (decimal 1))))

binaryAndAssignmentOperators :: Property
binaryAndAssignmentOperators = withTests 1 $ property $ do
    let check operator =
            checkExpression
                ("1" <> binaryOperatorText operator <> "2")
                (binary operator (decimal 1) (decimal 2))
    traverse_ check [minBound .. maxBound]
    let checkAssignment operator =
            checkExpression
                ("1" <> assignmentOperatorText operator <> "2")
                (assignment operator (decimal 1) (decimal 2))
    traverse_ checkAssignment [minBound .. maxBound]
    checkExpression "1+++2" (binary Add (unary PostIncrement (decimal 1)) (decimal 2))

precedenceAndAssociativity :: Property
precedenceAndAssociativity = withTests 1 $ property $ do
    let one = decimal 1
    let two = decimal 2
    let three = decimal 3
    checkExpression "1 + 2 * 3" (binary Add one (binary Multiply two three))
    checkExpression "(1 + 2) * 3" (binary Multiply (binary Add one two) three)
    checkExpression "1 - 2 - 3" (binary Subtract (binary Subtract one two) three)
    checkExpression
        "1 = 2 += 3, 4"
        (binary Comma (assignment Assign one (assignment AddAssign two three)) (decimal 4))

rejectExpression :: Text -> PropertyT IO ()
rejectExpression source = do
    annotate (show source)
    case parse expression "<expression>" source of
        Left _ -> return ()
        Right result -> annotate (show result) >> failure

identifierExpressions :: Property
identifierExpressions = withTests 1 $ property $ do
    let name = IdentifierExpression . Identifier
    checkExpression
        "x + 2 * y"
        (binary Add (name "x") (binary Multiply (decimal 2) (name "y")))
    checkExpression "*p++" (unary Dereference (unary PostIncrement (name "p")))
    rejectExpression "1name"

keywordBoundaries :: Property
keywordBoundaries = withTests 1 $ property $ do
    let name = IdentifierExpression . Identifier
    checkExpression "true" (Literal (BooleanLiteral True))
    checkExpression "trueValue" (name "trueValue")
    checkExpression "_Bool2 /* comment */" (name "_Bool2")
    traverse_ rejectExpression ["return", "_Bool"]

postfixOperators :: Property
postfixOperators = withTests 1 $ property $ do
    let name = IdentifierExpression . Identifier
    let call = OperatorExpression (CallApplication (name "f") [name "x", binary Comma (name "y") (name "z")])
    let index = OperatorExpression (SubscriptApplication call (binary Add (name "i") (decimal 1)))
    let field = OperatorExpression (MemberApplication DirectMember index (Identifier "field"))
    let pointerField = OperatorExpression (MemberApplication PointerMember field (Identifier "next"))
    checkExpression "f(x, (y, z))[i+1].field->next++" (unary PostIncrement pointerField)
    checkExpression "f()" (OperatorExpression (CallApplication (name "f") []))
    checkExpression "a<:i:>" (OperatorExpression (SubscriptApplication (name "a") (name "i")))
    traverse_ rejectExpression ["a[]", "a[i", "a.(x)", "a->", "a->return", "f(,x)", "f(x,)"]

expressionBoundaries :: Property
expressionBoundaries = withTests 1 $ property $ do
    let name = IdentifierExpression . Identifier
    let choice = OperatorExpression (ConditionalApplication (name "y") (binary Comma (name "a") (name "b")) (name "c"))
    let arguments = [assignment Assign (name "x") choice, name "z"]
    let callee = OperatorExpression (CallApplication (name "f") arguments)
    let index = binary Comma (name "i") (name "j")
    checkExpression "f(x = y ? a, b : c, z)[i, j]" (OperatorExpression (SubscriptApplication callee index))
    checkExpression
        "a, b, c"
        (binary Comma (binary Comma (name "a") (name "b")) (name "c"))

operatorSpellings :: Property
operatorSpellings = withTests 1 $ property $ do
    let name = IdentifierExpression . Identifier
    checkExpression "a>>=b" (assignment ShiftRightAssign (name "a") (name "b"))
    checkExpression "a>>b>=c" (binary GreaterThanOrEqual (binary ShiftRight (name "a") (name "b")) (name "c"))
    checkExpression
        "a--->b"
        (OperatorExpression (MemberApplication PointerMember (unary PostDecrement (name "a")) (Identifier "b")))
    traverse_ rejectExpression ["a...b", "a%>b", "a ? b:: c"]

conditionalOperators :: Property
conditionalOperators = withTests 1 $ property $ do
    let name = IdentifierExpression . Identifier
    let conditional condition consequent alternative = OperatorExpression (ConditionalApplication condition consequent alternative)
    checkExpression
        "a = b ? c, d : e ? f : g, h"
        ( binary
            Comma
            ( assignment
                Assign
                (name "a")
                (conditional (name "b") (binary Comma (name "c") (name "d")) (conditional (name "e") (name "f") (name "g")))
            )
            (name "h")
        )
    traverse_
        (\source -> checkExpression source (assignment Assign (binary Add (name "a") (name "b")) (name "c")))
        ["a + b = c", "(a + b) = c"]
    checkExpression "a ? b : c = d" (assignment Assign (conditional (name "a") (name "b") (name "c")) (name "d"))
    traverse_ rejectExpression ["a ? b", "a ?: b"]

sizeofExpressions :: Property
sizeofExpressions = withTests 1 $ property $ do
    let name = IdentifierExpression . Identifier
    let sizeof = OperatorExpression . SizeofExpressionApplication
    checkExpression
        "sizeof x * y"
        (binary Multiply (sizeof (name "x")) (name "y"))
    checkExpression
        "sizeof(x++)"
        (sizeof (unary PostIncrement (name "x")))
    checkExpression "sizeofValue" (name "sizeofValue")
    checkExpression "sizeof(p)" (sizeof (name "p"))
    checkExpression "sizeof *p" (sizeof (unary Dereference (name "p")))
    checkExpression "sizeof(x)++" (sizeof (unary PostIncrement (name "x")))
    checkExpression "(sizeof(x))++" (unary PostIncrement (sizeof (name "x")))
    checkExpression "sizeof(f)(x)" (sizeof (OperatorExpression (CallApplication (name "f") [name "x"])))
    checkExpression "sizeof((int)x)" (sizeof (OperatorExpression (CastApplication int (name "x"))))
    rejectExpression "sizeof()"
  where
    int = TypeName (SpecifierQualifierList [] (IntSpecifier :| [])) Nothing

typeOperators :: Property
typeOperators = withTests 1 $ property $ do
    let name = IdentifierExpression . Identifier
    let int = TypeName (SpecifierQualifierList [] (IntSpecifier :| [])) Nothing
    let hole = TypeNameSlot ()
    let pointer layers base = Pointer (PointerShape layers base)
    let indirection = pointer (PointerLayer [] :| []) hole
    let array base bound = Array (ArrayShape base [] (ExpressionBound bound))
    let intWith shape = TypeName (SpecifierQualifierList [] (IntSpecifier :| [])) (Just shape)
    let sizeofType = OperatorExpression . SizeofTypeApplication
    let cast target operand = OperatorExpression (CastApplication target operand)
    checkExpression "(int)*p" (cast int (unary Dereference (name "p")))
    let bitInt = TypeName (SpecifierQualifierList [] (BitIntSpecifier (decimal 17) :| [])) Nothing
    checkExpression "(_BitInt(17))x" (cast bitInt (name "x"))
    checkExpression "sizeof(_BitInt(17))" (sizeofType bitInt)
    checkExpression "(x)*p" (binary Multiply (name "x") (name "p"))
    checkExpression "(x)++" (unary PostIncrement (name "x"))
    checkExpression "(int)x++" (cast int (unary PostIncrement (name "x")))
    checkExpression "((int)x)++" (unary PostIncrement (cast int (name "x")))
    checkExpression
        "(int)(long)x * y"
        ( binary
            Multiply
            (cast int (cast (TypeName (SpecifierQualifierList [] (LongSpecifier :| [])) Nothing) (name "x")))
            (name "y")
        )
    checkExpression "-(int)x" (unary Negate (cast int (name "x")))
    checkExpression
        "sizeof(long const unsigned int * volatile * const)"
        ( OperatorExpression $
            SizeofTypeApplication $
                TypeName
                    (SpecifierQualifierList [ConstQualifier] (LongSpecifier :| [UnsignedSpecifier, IntSpecifier]))
                    (Just (pointer (PointerLayer [VolatileQualifier] :| [PointerLayer [ConstQualifier]]) hole))
        )
    checkExpression "sizeof(long long)" $
        OperatorExpression
            (SizeofTypeApplication (TypeName (SpecifierQualifierList [] (LongSpecifier :| [LongSpecifier])) Nothing))
    checkExpression "_Alignof(int *)" $
        OperatorExpression
            (AlignofApplication (TypeName (SpecifierQualifierList [] (IntSpecifier :| [])) (Just indirection)))
    checkExpression "alignof(unsigned long)" $
        OperatorExpression
            ( AlignofApplication
                (TypeName (SpecifierQualifierList [] (UnsignedSpecifier :| [LongSpecifier])) Nothing)
            )
    checkExpression "sizeof(int [3])" (sizeofType (intWith (array hole (decimal 3))))
    checkExpression "sizeof(int (*)[3])" (sizeofType (intWith (array indirection (decimal 3))))
    checkExpression "sizeof(int[sizeof(int)])" (sizeofType (intWith (array hole (sizeofType int))))
    let parameters = FixedParameters [Parameter (SpecifierQualifierList [] (IntSpecifier :| [])) (UnnamedParameter Nothing)]
    let functionPointer = Function (FunctionShape indirection parameters)
    checkExpression "(int (*)(int))fp" (cast (intWith functionPointer) (name "fp"))
    traverse_ rejectExpression ["alignof(x)", "++(int)x", "(int)", "sizeof(const)"]

taggedTypeExpressions :: Property
taggedTypeExpressions = withTests 1 $ property $ do
    let structure =
            TypeName (SpecifierQualifierList [] (StructSpecifier (StructOrUnionReference (Identifier "S")) :| [])) Nothing
    let union =
            TypeName (SpecifierQualifierList [] (UnionSpecifier (StructOrUnionReference (Identifier "U")) :| [])) Nothing
    let enumeration = TypeName (SpecifierQualifierList [] (EnumSpecifier (EnumReference (Identifier "E")) :| [])) Nothing
    checkExpression "sizeof(struct S)" (OperatorExpression (SizeofTypeApplication structure))
    checkExpression "alignof(union U)" (OperatorExpression (AlignofApplication union))
    checkExpression "(enum E)1" (OperatorExpression (CastApplication enumeration (decimal 1)))
    let field = Identifier "x"
    let values = InitializerList [([MemberDesignator field], ExpressionInitializer (decimal 1))]
    let compound = CompoundLiteralExpression (CompoundLiteral [] structure values)
    checkExpression "(struct S){.x = 1}.x" (OperatorExpression (MemberApplication DirectMember compound field))

invalidTypeSpecifiers :: Property
invalidTypeSpecifiers = withTests 1 $ property $ do
    let check source = do
            annotate (show source)
            case parse expression "<expression>" source of
                Left err -> Text.isInfixOf "invalid combination of type specifiers" (Text.pack (errorBundlePretty err)) === True
                Right result -> annotate (show result) >> failure
    traverse_
        check
        [ "sizeof(int int)"
        , "sizeof((int int)x)"
        , "alignof(unsigned float)"
        , "(long long long)x"
        , "sizeof(long _BitInt(17))"
        , "sizeof(_BitInt(8) _BitInt(9))"
        ]

compoundLiterals :: Property
compoundLiterals = withTests 1 $ property $ do
    let int = TypeName (SpecifierQualifierList [] (IntSpecifier :| [])) Nothing
    let array = Array (ArrayShape (TypeNameSlot ()) [] OmittedBound)
    let arrayType = TypeName (SpecifierQualifierList [] (IntSpecifier :| [])) (Just array)
    let values = InitializerList [([], ExpressionInitializer (decimal 1)), ([], ExpressionInitializer (decimal 2))]
    let arrayLiteral = CompoundLiteralExpression (CompoundLiteral [] arrayType values)
    let one = InitializerList [([], ExpressionInitializer (decimal 1))]
    let scalar = CompoundLiteralExpression (CompoundLiteral [] int one)
    let subscript = OperatorExpression (SubscriptApplication arrayLiteral (decimal 1))
    checkExpression "(int[]){1, 2}[1]" subscript
    checkExpression "sizeof (int[]){1, 2}[1]" (OperatorExpression (SizeofExpressionApplication subscript))
    checkExpression "++(int){1}" (unary PreIncrement scalar)
    checkExpression
        "(static int){}"
        (CompoundLiteralExpression (CompoundLiteral [StaticStorage] int (InitializerList [])))
    let staticConstant storage = CompoundLiteralExpression (CompoundLiteral storage int one)
    checkExpression "(static constexpr int){1}" (staticConstant [StaticStorage, ConstexprStorage])
    checkExpression "(constexpr static int){1}" (staticConstant [ConstexprStorage, StaticStorage])
    traverse_
        rejectExpression
        [ "(static int)x"
        , "sizeof(static int)"
        , "(int){1,,}"
        , "(int){1"
        , "(static register int){1}"
        , "(static static int){1}"
        , "(constexpr static thread_local int){1}"
        ]

genericSelections :: Property
genericSelections = withTests 1 $ property $ do
    let name = IdentifierExpression . Identifier
    let int = TypeName (SpecifierQualifierList [] (IntSpecifier :| [])) Nothing
    let chooseFunction =
            GenericSelectionExpression $
                GenericSelection (name "x") (WithDefault [TypeAssociation int (name "f")] (name "g"))
    let control = binary Comma (name "x") (name "y")
    let chooseValue = GenericSelectionExpression (GenericSelection control (WithDefault [] (decimal 1)))
    checkExpression
        "_Generic(x, int: f, default: g)(x)"
        (OperatorExpression (CallApplication chooseFunction [name "x"]))
    checkExpression "_Generic((x, y), default: 1)" chooseValue
    checkExpression "_Generic(x, int: 1)" $
        GenericSelectionExpression
            (GenericSelection (name "x") (WithoutDefault (TypeAssociation int (decimal 1) :| [])))
    let selectionWithDefault =
            GenericSelectionExpression
                (GenericSelection (name "x") (WithDefault [TypeAssociation int (decimal 2)] (decimal 1)))
    checkExpression "_Generic(x, default: 1, int: 2)" selectionWithDefault
    checkExpression "_Generic(x, int: 2, default: 1)" selectionWithDefault
    traverse_
        rejectExpression
        [ "_Generic(x)"
        , "_Generic(x, int 1)"
        , "_Generic(x, default: 0,)"
        , "_Generic(x, default:)"
        , "_Generic(x, default: 1, int: 2, default: 3)"
        ]

tests :: TestTree
tests =
    testGroup
        "Expressions"
        [ testGroup
            "Operators"
            [ testPropertyNamed "Parses unary operators" "unaryOperators" unaryOperators
            , testPropertyNamed
                "Parses binary and assignment operators"
                "binaryAndAssignmentOperators"
                binaryAndAssignmentOperators
            , testPropertyNamed
                "Respects precedence, associativity and parentheses"
                "precedenceAndAssociativity"
                precedenceAndAssociativity
            , testPropertyNamed "Parses postfix chains" "postfixOperators" postfixOperators
            , testPropertyNamed "Respects expression boundaries" "expressionBoundaries" expressionBoundaries
            , testPropertyNamed "Recognizes whole operator spellings" "operatorSpellings" operatorSpellings
            , testPropertyNamed "Parses conditionals and assignment operands" "conditionalOperators" conditionalOperators
            , testPropertyNamed "Parses sizeof expressions" "sizeofExpressions" sizeofExpressions
            , testPropertyNamed "Parses type operands and casts" "typeOperators" typeOperators
            , testPropertyNamed "Parses tagged types in expressions" "taggedTypeExpressions" taggedTypeExpressions
            , testPropertyNamed "Parses compound literals" "compoundLiterals" compoundLiterals
            , testPropertyNamed "Parses generic selections" "genericSelections" genericSelections
            , testPropertyNamed "Rejects invalid type specifier combinations" "invalidTypeSpecifiers" invalidTypeSpecifiers
            ]
        , testGroup
            "Identifiers"
            [ testPropertyNamed "Parses names in expressions" "identifierExpressions" identifierExpressions
            , testPropertyNamed "Respects keyword boundaries" "keywordBoundaries" keywordBoundaries
            ]
        ]
