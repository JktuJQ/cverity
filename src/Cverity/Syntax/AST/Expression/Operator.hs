{-# LANGUAGE OverloadedStrings #-}

module Cverity.Syntax.AST.Expression.Operator where

import Data.Text (Text)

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
    | Assign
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
binaryOperatorText Assign = "="
binaryOperatorText AddAssign = "+="
binaryOperatorText SubtractAssign = "-="
binaryOperatorText MultiplyAssign = "*="
binaryOperatorText DivideAssign = "/="
binaryOperatorText RemainderAssign = "%="
binaryOperatorText ShiftLeftAssign = "<<="
binaryOperatorText ShiftRightAssign = ">>="
binaryOperatorText BitwiseAndAssign = "&="
binaryOperatorText BitwiseXorAssign = "^="
binaryOperatorText BitwiseOrAssign = "|="
binaryOperatorText Comma = ","
