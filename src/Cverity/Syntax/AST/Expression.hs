module Cverity.Syntax.AST.Expression where

import Data.Text (Text)

import Cverity.Syntax.AST.Expression.Literal
    ( CharacterLiteral
    , FloatingLiteral
    , IntegerLiteral
    , StringLiteral
    )
import Cverity.Syntax.AST.Expression.MemberAccess (MemberAccess)
import Cverity.Syntax.AST.Expression.Operator (AssignmentOperator, BinaryOperator, UnaryOperator)
import Cverity.Syntax.AST.TypeName (TypeName)

data Literal
    = IntegerLiteral IntegerLiteral
    | FloatingLiteral FloatingLiteral
    | CharacterLiteral CharacterLiteral
    | StringLiteral StringLiteral
    | BooleanLiteral Bool
    | NullptrLiteral
    deriving (Eq, Show)

newtype Identifier = Identifier Text
    deriving (Eq, Show)

data Operator
    = UnaryApplication UnaryOperator Expression
    | BinaryApplication BinaryOperator Expression Expression
    | AssignmentApplication AssignmentOperator Expression Expression
    | SubscriptApplication Expression Expression
    | CallApplication Expression [Expression]
    | MemberApplication MemberAccess Expression Identifier
    | ConditionalApplication Expression Expression Expression
    | CastApplication TypeName Expression
    | SizeofExpressionApplication Expression
    | SizeofTypeApplication TypeName
    | AlignofApplication TypeName
    deriving (Eq, Show)

data Expression
    = Literal Literal
    | IdentifierExpression Identifier
    | OperatorExpression Operator
    deriving (Eq, Show)
