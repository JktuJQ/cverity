{-# LANGUAGE OverloadedStrings #-}

module Cverity.Syntax.AST.Expression.Operator where

import Data.Text (Text)

import Cverity.Syntax.AST.Expression.Identifier (Identifier)
import Cverity.Syntax.AST.Expression.MemberAccess (MemberAccess)
import Cverity.Syntax.AST.TypeName (TypeName)

data UnaryOperator
    = PreIncrement
    | PreDecrement
    | PostIncrement
    | PostDecrement
    | UnaryPlus
    | Negate
    | AddressOf
    | Dereference
    | LogicalNot
    | BitwiseNot
    deriving (Bounded, Enum, Eq, Show)

unaryOperatorText :: UnaryOperator -> Text
unaryOperatorText PreIncrement = "++"
unaryOperatorText PreDecrement = "--"
unaryOperatorText PostIncrement = "++"
unaryOperatorText PostDecrement = "--"
unaryOperatorText UnaryPlus = "+"
unaryOperatorText Negate = "-"
unaryOperatorText AddressOf = "&"
unaryOperatorText Dereference = "*"
unaryOperatorText LogicalNot = "!"
unaryOperatorText BitwiseNot = "~"

data UnaryPosition
    = PrefixPosition
    | PostfixPosition
    deriving (Eq, Ord, Show)

unaryPosition :: UnaryOperator -> UnaryPosition
unaryPosition PreIncrement = PrefixPosition
unaryPosition PreDecrement = PrefixPosition
unaryPosition PostIncrement = PostfixPosition
unaryPosition PostDecrement = PostfixPosition
unaryPosition UnaryPlus = PrefixPosition
unaryPosition Negate = PrefixPosition
unaryPosition AddressOf = PrefixPosition
unaryPosition Dereference = PrefixPosition
unaryPosition LogicalNot = PrefixPosition
unaryPosition BitwiseNot = PrefixPosition

data BinaryOperator
    = Add
    | Subtract
    | Multiply
    | Divide
    | Remainder
    | LessThan
    | LessThanOrEqual
    | GreaterThan
    | GreaterThanOrEqual
    | Equal
    | NotEqual
    | ShiftLeft
    | ShiftRight
    | BitwiseAnd
    | BitwiseXor
    | BitwiseOr
    | LogicalAnd
    | LogicalOr
    | Comma
    deriving (Bounded, Enum, Eq, Show)

binaryOperatorText :: BinaryOperator -> Text
binaryOperatorText Add = "+"
binaryOperatorText Subtract = "-"
binaryOperatorText Multiply = "*"
binaryOperatorText Divide = "/"
binaryOperatorText Remainder = "%"
binaryOperatorText LessThan = "<"
binaryOperatorText LessThanOrEqual = "<="
binaryOperatorText GreaterThan = ">"
binaryOperatorText GreaterThanOrEqual = ">="
binaryOperatorText Equal = "=="
binaryOperatorText NotEqual = "!="
binaryOperatorText ShiftLeft = "<<"
binaryOperatorText ShiftRight = ">>"
binaryOperatorText BitwiseAnd = "&"
binaryOperatorText BitwiseXor = "^"
binaryOperatorText BitwiseOr = "|"
binaryOperatorText LogicalAnd = "&&"
binaryOperatorText LogicalOr = "||"
binaryOperatorText Comma = ","

data AssignmentOperator
    = Assign
    | AddAssign
    | SubtractAssign
    | MultiplyAssign
    | DivideAssign
    | RemainderAssign
    | ShiftLeftAssign
    | ShiftRightAssign
    | BitwiseAndAssign
    | BitwiseXorAssign
    | BitwiseOrAssign
    deriving (Bounded, Enum, Eq, Show)

assignmentOperatorText :: AssignmentOperator -> Text
assignmentOperatorText Assign = "="
assignmentOperatorText AddAssign = "+="
assignmentOperatorText SubtractAssign = "-="
assignmentOperatorText MultiplyAssign = "*="
assignmentOperatorText DivideAssign = "/="
assignmentOperatorText RemainderAssign = "%="
assignmentOperatorText ShiftLeftAssign = "<<="
assignmentOperatorText ShiftRightAssign = ">>="
assignmentOperatorText BitwiseAndAssign = "&="
assignmentOperatorText BitwiseXorAssign = "^="
assignmentOperatorText BitwiseOrAssign = "|="

data Operator expression
    = UnaryApplication UnaryOperator expression
    | BinaryApplication BinaryOperator expression expression
    | AssignmentApplication AssignmentOperator expression expression
    | SubscriptApplication expression expression
    | CallApplication expression [expression]
    | MemberApplication MemberAccess expression Identifier
    | ConditionalApplication expression expression expression
    | CastApplication (TypeName expression) expression
    | SizeofExpressionApplication expression
    | SizeofTypeApplication (TypeName expression)
    | AlignofApplication (TypeName expression)
    deriving (Eq, Show)
