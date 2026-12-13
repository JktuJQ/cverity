module Cverity.Syntax.Parser.Expression where

import Control.Applicative (many, optional, (<|>))

import Control.Monad.Combinators.Expr (makeExprParser)

import Cverity.Syntax.AST.Expression (Expression (OperatorExpression))
import Cverity.Syntax.AST.Expression.Operator (BinaryOperator (Comma), Operator (BinaryApplication))
import Cverity.Syntax.Common (Parser)
import Cverity.Syntax.Parser.Expression.Operator qualified as Operator

unaryExpression :: Parser Expression
unaryExpression =
    Operator.prefixExpression
        <|> Operator.sizeofExpression
        <|> Operator.alignofExpression
        <|> Operator.postfixExpression

expressionWithCast :: Parser Expression
expressionWithCast = Operator.castOrParenthesizedExpression <|> unaryExpression

binaryExpression :: Parser Expression
binaryExpression = makeExprParser expressionWithCast Operator.operatorTable

expressionWithConditional :: Parser Expression
expressionWithConditional = do
    condition <- binaryExpression
    suffix <- optional Operator.conditionalSuffix
    return (maybe condition ($ condition) suffix)

expressionWithAssignment :: Parser Expression
expressionWithAssignment = do
    left <- expressionWithConditional
    operator <- optional Operator.assignmentOperator
    case operator of
        Nothing -> return left
        Just apply -> apply left <$> expressionWithAssignment

expression :: Parser Expression
expression = do
    first <- expressionWithAssignment
    rest <- many (Operator.binaryOperator Operator.CommaLevel *> expressionWithAssignment)
    return (foldl' (\left right -> OperatorExpression (BinaryApplication Comma left right)) first rest)
