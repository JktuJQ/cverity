module Cverity.Syntax.Lexer.Literal.Number.Digits
    ( digitSequence
    , digitValue
    , numberBoundary
    ) where

import Control.Applicative (many, optional)
import Data.Char (digitToInt, isAsciiLower, isAsciiUpper, isDigit)

import Text.Megaparsec (notFollowedBy, satisfy)
import Text.Megaparsec.Char (char)

import Cverity.Syntax.Common (Parser)

digitSequence :: Parser Char -> Parser Char -> Parser [Char]
digitSequence firstDigit digit = do
    first <- firstDigit
    rest <- many (optional (char '\'') *> digit)
    return (first : rest)

digitValue :: Integer -> [Char] -> Integer
digitValue radix = foldl' (\value digit -> value * radix + toInteger (digitToInt digit)) 0

numberBoundary :: Parser ()
numberBoundary =
    notFollowedBy $
        satisfy $
            \c -> isDigit c || isAsciiLower c || isAsciiUpper c || c == '_' || c == '.' || c == '\''
