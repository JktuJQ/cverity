{-# LANGUAGE OverloadedStrings #-}

module Cverity.Syntax.Parser.Expression.Operator where

import Control.Applicative (empty, many, (<|>))
import Control.Monad (guard)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Text (Text)

import Control.Monad.Combinators.Expr qualified as Expr
import Text.Megaparsec (between, sepBy, try)

import Cverity.Syntax.AST.Expression (Expression (OperatorExpression))
import Cverity.Syntax.AST.Expression.MemberAccess (MemberAccess (DirectMember, PointerMember))
import Cverity.Syntax.AST.Expression.Operator
    ( AssignmentOperator
    , BinaryOperator (..)
    , Operator (..)
    , UnaryOperator (PreDecrement, PreIncrement)
    , UnaryPosition (..)
    , assignmentOperatorText
    , binaryOperatorText
    , unaryOperatorText
    , unaryPosition
    )
import Cverity.Syntax.Common (Parser)
import Cverity.Syntax.Keyword (Keyword (KwAlignof, KwSizeof))
import Cverity.Syntax.Lexer (keyword, lexeme)
import Cverity.Syntax.Lexer.Identifier (identifier)
import Cverity.Syntax.Lexer.Punctuator (punctuator, punctuatorSymbol)
import {-# SOURCE #-} Cverity.Syntax.Parser.Expression
    ( expression
    , expressionWithAssignment
    , expressionWithCast
    , expressionWithConditional
    , unaryExpression
    )
import Cverity.Syntax.Parser.Expression.CompoundLiteral (compoundLiteral, compoundLiteralType)
import Cverity.Syntax.Parser.Expression.Primary (primary)
import Cverity.Syntax.Parser.TypeName (typeName)

operatorFrom :: Map Text operator -> Parser operator
operatorFrom operators = lexeme $ try $ do
    spelling <- punctuator
    maybe empty return (Map.lookup spelling operators)

operatorsByGroup
    :: Ord group => (operator -> group) -> (operator -> Text) -> [operator] -> Map group (Map Text operator)
operatorsByGroup groupOf spellingOf operators =
    Map.fromListWith
        Map.union
        [(groupOf operator, Map.singleton (spellingOf operator) operator) | operator <- operators]

unaryOperators :: Map UnaryPosition (Map Text UnaryOperator)
unaryOperators = operatorsByGroup unaryPosition unaryOperatorText [minBound .. maxBound]

unaryOperatorAt :: UnaryPosition -> Parser UnaryOperator
unaryOperatorAt position =
    operatorFrom (Map.findWithDefault Map.empty position unaryOperators)

subscriptSuffix :: Parser (Expression -> Expression)
subscriptSuffix = do
    index <- between (punctuatorSymbol "[") (punctuatorSymbol "]") expression
    return (\base -> OperatorExpression (SubscriptApplication base index))

callSuffix :: Parser (Expression -> Expression)
callSuffix = do
    arguments <-
        between (punctuatorSymbol "(") (punctuatorSymbol ")") (expressionWithAssignment `sepBy` punctuatorSymbol ",")
    return (\callee -> OperatorExpression (CallApplication callee arguments))

memberSuffix :: Parser (Expression -> Expression)
memberSuffix = do
    access <- DirectMember <$ punctuatorSymbol "." <|> PointerMember <$ punctuatorSymbol "->"
    field <- identifier
    return (\base -> OperatorExpression (MemberApplication access base field))

postfixUpdateSuffix :: Parser (Expression -> Expression)
postfixUpdateSuffix = do
    operator <- unaryOperatorAt PostfixPosition
    return (\base -> OperatorExpression (UnaryApplication operator base))

postfixSuffix :: Parser (Expression -> Expression)
postfixSuffix = subscriptSuffix <|> callSuffix <|> memberSuffix <|> postfixUpdateSuffix

postfixContinuation :: Expression -> Parser Expression
postfixContinuation base = do
    suffixes <- many postfixSuffix
    return (foldl' (flip ($)) base suffixes)

postfixExpression :: Parser Expression
postfixExpression = do
    let compound = do
            (storage, target) <- try (between (punctuatorSymbol "(") (punctuatorSymbol ")") compoundLiteralType)
            compoundLiteral storage target
    (compound <|> primary expression) >>= postfixContinuation

prefixExpression :: Parser Expression
prefixExpression = do
    operator <- unaryOperatorAt PrefixPosition
    operand <- case operator of
        PreIncrement -> unaryExpression
        PreDecrement -> unaryExpression
        _ -> expressionWithCast
    return (OperatorExpression (UnaryApplication operator operand))

sizeofExpression :: Parser Expression
sizeofExpression = do
    _ <- keyword KwSizeof
    let parenthesized = do
            operand <-
                between (punctuatorSymbol "(") (punctuatorSymbol ")") (Left <$> compoundLiteralType <|> Right <$> expression)
            case operand of
                Left (storage, target) ->
                    SizeofExpressionApplication <$> (compoundLiteral storage target >>= postfixContinuation)
                        <|> (SizeofTypeApplication target <$ guard (null storage))
                Right base -> SizeofExpressionApplication <$> postfixContinuation base
    OperatorExpression
        <$> (parenthesized <|> SizeofExpressionApplication <$> unaryExpression)

alignofExpression :: Parser Expression
alignofExpression = do
    _ <- keyword KwAlignof
    OperatorExpression . AlignofApplication <$> between (punctuatorSymbol "(") (punctuatorSymbol ")") typeName

castOrParenthesizedExpression :: Parser Expression
castOrParenthesizedExpression = do
    operand <-
        between (punctuatorSymbol "(") (punctuatorSymbol ")") (Left <$> compoundLiteralType <|> Right <$> expression)
    case operand of
        Left (storage, target) ->
            (compoundLiteral storage target >>= postfixContinuation)
                <|> (guard (null storage) *> (OperatorExpression . CastApplication target <$> expressionWithCast))
        Right base -> postfixContinuation base

data OperatorLevel
    = CommaLevel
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
    deriving (Bounded, Enum, Eq, Ord, Show)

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
binaryLevel Comma = CommaLevel

binaryOperators :: Map OperatorLevel (Map Text BinaryOperator)
binaryOperators = operatorsByGroup binaryLevel binaryOperatorText [minBound .. maxBound]

binaryOperator :: OperatorLevel -> Parser (Expression -> Expression -> Expression)
binaryOperator level = do
    operator <- operatorFrom (Map.findWithDefault Map.empty level binaryOperators)
    return (\left right -> OperatorExpression (BinaryApplication operator left right))

operatorRow :: OperatorLevel -> [Expr.Operator Parser Expression]
operatorRow level = [Expr.InfixL (binaryOperator level)]

operatorTable :: [[Expr.Operator Parser Expression]]
operatorTable = map operatorRow (reverse [LogicalOrLevel .. MultiplicativeLevel])

conditionalSuffix :: Parser (Expression -> Expression)
conditionalSuffix = do
    _ <- punctuatorSymbol "?"
    trueCase <- expression
    _ <- punctuatorSymbol ":"
    falseCase <- expressionWithConditional
    return (\condition -> OperatorExpression (ConditionalApplication condition trueCase falseCase))

assignmentOperators :: Map Text AssignmentOperator
assignmentOperators = Map.fromList [(assignmentOperatorText operator, operator) | operator <- [minBound .. maxBound]]

assignmentOperator :: Parser (Expression -> Expression -> Expression)
assignmentOperator = do
    operator <- operatorFrom assignmentOperators
    return (\left right -> OperatorExpression (AssignmentApplication operator left right))
