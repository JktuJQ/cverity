{-# LANGUAGE OverloadedStrings #-}

module Cverity.Syntax.Parser.Expression.Operator where

import Control.Applicative (empty, many, optional, (<|>))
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
import Cverity.Syntax.Lexer (keyword, lexeme, symbol)
import Cverity.Syntax.Lexer.Identifier (identifier)
import Cverity.Syntax.Lexer.Punctuator (punctuator)
import Cverity.Syntax.Parser.Expression.Primary (primary)
import Cverity.Syntax.Parser.TypeName (parenthesizedTypeName)

operatorFrom :: Map Text operator -> Parser operator
operatorFrom operators = lexeme $ try $ do
    spelling <- punctuator
    maybe empty return (Map.lookup spelling operators)

operatorSymbol :: Text -> Parser ()
operatorSymbol spelling = lexeme $ try $ do
    actual <- punctuator
    guard (actual == spelling)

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

typeCast :: Parser Expression
typeCast = do
    target <- parenthesizedTypeName
    operand <- expressionWithCast
    return (OperatorExpression (CastApplication target operand))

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
    OperatorExpression
        <$> ( SizeofTypeApplication <$> parenthesizedTypeName
                <|> SizeofExpressionApplication <$> unaryExpression
            )

alignofExpression :: Parser Expression
alignofExpression = do
    _ <- keyword KwAlignof
    OperatorExpression . AlignofApplication <$> parenthesizedTypeName

subscriptSuffix :: Parser (Expression -> Expression)
subscriptSuffix = do
    index <- between (symbol "[" <|> symbol "<:") (symbol "]" <|> symbol ":>") fullExpression
    return (\base -> OperatorExpression (SubscriptApplication base index))

callSuffix :: Parser (Expression -> Expression)
callSuffix = do
    arguments <- between (symbol "(") (symbol ")") (expressionWithAssignment `sepBy` symbol ",")
    return (\callee -> OperatorExpression (CallApplication callee arguments))

memberSuffix :: Parser (Expression -> Expression)
memberSuffix = do
    access <- DirectMember <$ operatorSymbol "." <|> PointerMember <$ operatorSymbol "->"
    field <- identifier
    return (\base -> OperatorExpression (MemberApplication access base field))

postfixUpdateSuffix :: Parser (Expression -> Expression)
postfixUpdateSuffix = do
    operator <- unaryOperatorAt PostfixPosition
    return (\base -> OperatorExpression (UnaryApplication operator base))

postfixSuffix :: Parser (Expression -> Expression)
postfixSuffix = subscriptSuffix <|> callSuffix <|> memberSuffix <|> postfixUpdateSuffix

postfixExpression :: Parser Expression
postfixExpression = do
    base <- primary fullExpression
    suffixes <- many postfixSuffix
    return (foldl' (flip ($)) base suffixes)

unaryExpression :: Parser Expression
unaryExpression = prefixExpression <|> sizeofExpression <|> alignofExpression <|> postfixExpression

expressionWithCast :: Parser Expression
expressionWithCast = typeCast <|> unaryExpression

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

infixExpression :: Parser Expression
infixExpression = Expr.makeExprParser expressionWithCast operatorTable

conditionalSuffix :: Parser (Expression -> Expression)
conditionalSuffix = do
    _ <- operatorSymbol "?"
    trueCase <- fullExpression
    _ <- operatorSymbol ":"
    falseCase <- expressionWithConditional
    return (\condition -> OperatorExpression (ConditionalApplication condition trueCase falseCase))

expressionWithConditional :: Parser Expression
expressionWithConditional = do
    condition <- infixExpression
    suffix <- optional conditionalSuffix
    return (maybe condition ($ condition) suffix)

assignmentOperators :: Map Text AssignmentOperator
assignmentOperators = Map.fromList [(assignmentOperatorText operator, operator) | operator <- [minBound .. maxBound]]

assignmentOperator :: Parser (Expression -> Expression -> Expression)
assignmentOperator = do
    operator <- operatorFrom assignmentOperators
    return (\left right -> OperatorExpression (AssignmentApplication operator left right))

expressionWithAssignment :: Parser Expression
expressionWithAssignment = do
    left <- expressionWithConditional
    operator <- optional assignmentOperator
    case operator of
        Nothing -> return left
        Just apply -> apply left <$> expressionWithAssignment

fullExpression :: Parser Expression
fullExpression = do
    first <- expressionWithAssignment
    rest <- many (binaryOperator CommaLevel *> expressionWithAssignment)
    return (foldl' (\left right -> OperatorExpression (BinaryApplication Comma left right)) first rest)
