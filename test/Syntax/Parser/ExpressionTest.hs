{-# LANGUAGE OverloadedStrings #-}

module Syntax.Parser.ExpressionTest
    ( tests
    ) where

import Data.Foldable (traverse_)
import Data.Text (Text)
import Hedgehog (Property, PropertyT, annotate, failure, property, withTests, (===))
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.Hedgehog (testPropertyNamed)
import Text.Megaparsec (errorBundlePretty)

import Cverity.Syntax.AST.Expression (Expression (..))
import Cverity.Syntax.AST.Expression.Literal
    ( IntegerBase (Decimal)
    , IntegerLength (DefaultLength)
    , IntegerLiteral (IntegerConstant)
    , IntegerSuffix (IntegerSuffix)
    , Literal (IntegerLiteral)
    )
import Cverity.Syntax.AST.Expression.Operator
    ( BinaryOperator (..)
    , UnaryOperator (..)
    , binaryOperatorText
    , unaryOperatorText
    )
import Cverity.Syntax.Parser (parseExpression)

decimal :: Integer -> Expression
decimal value = Literal (IntegerLiteral (IntegerConstant Decimal value (IntegerSuffix Nothing DefaultLength)))

checkExpression :: Text -> Expression -> PropertyT IO ()
checkExpression source expected = do
    annotate (show source)
    case parseExpression "<expression>" source of
        Left err -> annotate (errorBundlePretty err) >> failure
        Right result -> result === expected

unaryOperators :: Property
unaryOperators = withTests 1 $ property $ do
    let checkPrefix operator = checkExpression (unaryOperatorText operator <> "1") (UnaryExpression operator (decimal 1))
    let checkPostfix operator = checkExpression ("1" <> unaryOperatorText operator) (UnaryExpression operator (decimal 1))
    traverse_
        checkPrefix
        [PreIncrement, PreDecrement, UnaryPlus, Negate, AddressOf, Dereference, LogicalNot, BitwiseNot]
    traverse_ checkPostfix [PostIncrement, PostDecrement]
    checkExpression "!-1++--" $
        UnaryExpression
            LogicalNot
            (UnaryExpression Negate (UnaryExpression PostDecrement (UnaryExpression PostIncrement (decimal 1))))

binaryOperators :: Property
binaryOperators = withTests 1 $ property $ do
    let check operator =
            checkExpression
                ("1" <> binaryOperatorText operator <> "2")
                (BinaryExpression operator (decimal 1) (decimal 2))
    traverse_ check [minBound .. maxBound]
    checkExpression "1+++2" (BinaryExpression Add (UnaryExpression PostIncrement (decimal 1)) (decimal 2))

precedenceAndAssociativity :: Property
precedenceAndAssociativity = withTests 1 $ property $ do
    let one = decimal 1
    let two = decimal 2
    let three = decimal 3
    checkExpression "1 + 2 * 3" (BinaryExpression Add one (BinaryExpression Multiply two three))
    checkExpression "(1 + 2) * 3" (BinaryExpression Multiply (BinaryExpression Add one two) three)
    checkExpression "1 - 2 - 3" (BinaryExpression Subtract (BinaryExpression Subtract one two) three)
    checkExpression
        "1 = 2 += 3, 4"
        (BinaryExpression Comma (BinaryExpression Assign one (BinaryExpression AddAssign two three)) (decimal 4))

tests :: TestTree
tests =
    testGroup
        "Numeric expressions"
        [ testPropertyNamed "Parses unary operators" "unaryOperators" unaryOperators
        , testPropertyNamed "Parses binary operators" "binaryOperators" binaryOperators
        , testPropertyNamed
            "Respects precedence, associativity and parentheses"
            "precedenceAndAssociativity"
            precedenceAndAssociativity
        ]
