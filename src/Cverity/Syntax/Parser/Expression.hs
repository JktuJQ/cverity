module Cverity.Syntax.Parser.Expression where

import Control.Applicative (optional, (<|>))
import Data.List.NonEmpty (NonEmpty ((:|)))

import Control.Monad.Combinators.Expr (makeExprParser)
import Control.Monad.Combinators.NonEmpty (sepBy1)
import Text.Megaparsec (try)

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
expressionWithAssignment =
    ( do
        (left, apply) <- try ((,) <$> unaryExpression <*> Operator.assignmentOperator)
        apply left <$> expressionWithAssignment
    )
        <|> expressionWithConditional

expression :: Parser Expression
expression = do
    first :| rest <- expressionWithAssignment `sepBy1` Operator.binaryOperator Operator.CommaLevel
    return (foldl' (\left right -> OperatorExpression (BinaryApplication Comma left right)) first rest)
