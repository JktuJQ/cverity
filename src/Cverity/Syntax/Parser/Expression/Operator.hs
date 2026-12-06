{-# LANGUAGE OverloadedStrings #-}

module Cverity.Syntax.Parser.Expression.Operator where

import Control.Applicative (empty, some)
import Data.List (nub, sortOn)
import Data.Ord (Down (Down))
import Data.Text (Text)
import Data.Text qualified as Text

import Control.Monad.Combinators.Expr (Operator (InfixL, InfixR, Postfix, Prefix))
import Text.Megaparsec (choice, try)
import Text.Megaparsec.Char (string)

import Cverity.Syntax.AST.Expression (Expression (BinaryExpression, UnaryExpression))
import Cverity.Syntax.AST.Expression.Operator
    ( BinaryOperator (..)
    , UnaryOperator (..)
    , binaryOperatorText
    , unaryOperatorText
    )
import Cverity.Syntax.Common (Parser)
import Cverity.Syntax.Lexer (lexeme)

operatorSpellings :: [Text]
operatorSpellings =
    sortOn (Down . Text.length) $
        nub
            ( map unaryOperatorText [minBound .. maxBound]
                <> map binaryOperatorText [minBound .. maxBound]
                <> ["->", "<:", ":>", "<%", "%>", "%:", "%:%:"]
            )

operatorFrom :: (operator -> Text) -> [operator] -> Parser operator
operatorFrom operatorText operators = lexeme $ try $ do
    spelling <- choice (map string operatorSpellings)
    maybe empty return (lookup spelling [(operatorText operator, operator) | operator <- operators])

data OperatorLevel
    = CommaLevel
    | AssignmentLevel
    | LogicalOrLevel
    | LogicalAndLevel
    | BitwiseOrLevel
    | BitwiseXorLevel
    | BitwiseAndLevel
    | EqualityLevel
    | RelationalLevel
    | ShiftLevel
    | AdditiveLevel
    | MultiplicativeLevel
    | PrefixLevel
    | PostfixLevel
    deriving (Bounded, Enum, Eq, Ord, Show)

unaryLevel :: UnaryOperator -> OperatorLevel
unaryLevel PreIncrement = PrefixLevel
unaryLevel PreDecrement = PrefixLevel
unaryLevel PostIncrement = PostfixLevel
unaryLevel PostDecrement = PostfixLevel
unaryLevel UnaryPlus = PrefixLevel
unaryLevel Negate = PrefixLevel
unaryLevel AddressOf = PrefixLevel
unaryLevel Dereference = PrefixLevel
unaryLevel LogicalNot = PrefixLevel
unaryLevel BitwiseNot = PrefixLevel

unaryOperator :: OperatorLevel -> Parser (Expression -> Expression)
unaryOperator level = do
    let operatorsAtLevel = filter ((== level) . unaryLevel) [minBound .. maxBound]
    operators <- some (operatorFrom unaryOperatorText operatorsAtLevel)
    return $ \operand -> case level of
        PostfixLevel -> foldl' (flip UnaryExpression) operand operators
        _ -> foldr UnaryExpression operand operators

binaryLevel :: BinaryOperator -> OperatorLevel
binaryLevel Add = AdditiveLevel
binaryLevel Subtract = AdditiveLevel
binaryLevel Multiply = MultiplicativeLevel
binaryLevel Divide = MultiplicativeLevel
binaryLevel Remainder = MultiplicativeLevel
binaryLevel LessThan = RelationalLevel
binaryLevel LessThanOrEqual = RelationalLevel
binaryLevel GreaterThan = RelationalLevel
binaryLevel GreaterThanOrEqual = RelationalLevel
binaryLevel Equal = EqualityLevel
binaryLevel NotEqual = EqualityLevel
binaryLevel ShiftLeft = ShiftLevel
binaryLevel ShiftRight = ShiftLevel
binaryLevel BitwiseAnd = BitwiseAndLevel
binaryLevel BitwiseXor = BitwiseXorLevel
binaryLevel BitwiseOr = BitwiseOrLevel
binaryLevel LogicalAnd = LogicalAndLevel
binaryLevel LogicalOr = LogicalOrLevel
binaryLevel Assign = AssignmentLevel
binaryLevel AddAssign = AssignmentLevel
binaryLevel SubtractAssign = AssignmentLevel
binaryLevel MultiplyAssign = AssignmentLevel
binaryLevel DivideAssign = AssignmentLevel
binaryLevel RemainderAssign = AssignmentLevel
binaryLevel ShiftLeftAssign = AssignmentLevel
binaryLevel ShiftRightAssign = AssignmentLevel
binaryLevel BitwiseAndAssign = AssignmentLevel
binaryLevel BitwiseXorAssign = AssignmentLevel
binaryLevel BitwiseOrAssign = AssignmentLevel
binaryLevel Comma = CommaLevel

binaryOperator :: OperatorLevel -> Parser (Expression -> Expression -> Expression)
binaryOperator level =
    BinaryExpression
        <$> operatorFrom binaryOperatorText (filter ((== level) . binaryLevel) [minBound .. maxBound])

operatorRow :: OperatorLevel -> [Operator Parser Expression]
operatorRow PostfixLevel = [Postfix (unaryOperator PostfixLevel)]
operatorRow PrefixLevel = [Prefix (unaryOperator PrefixLevel)]
operatorRow AssignmentLevel = [InfixR (binaryOperator AssignmentLevel)]
operatorRow level = [InfixL (binaryOperator level)]

operatorTable :: [[Operator Parser Expression]]
operatorTable = map operatorRow (reverse [minBound .. maxBound])
