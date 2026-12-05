module Cverity.Syntax.Lexer.Literal.Number.Digits
    ( digitSequence
    , numberBoundary
    ) where

import Control.Applicative (many, optional)
import Data.Char (isAsciiLower, isAsciiUpper, isDigit)

import Text.Megaparsec (notFollowedBy, satisfy)
import Text.Megaparsec.Char (char)

import Cverity.Syntax.Common (Parser)

digitSequence :: Parser Char -> Parser Char -> Parser [Char]
digitSequence firstDigit digit = do
    first <- firstDigit
    rest <- many (optional (char '\'') *> digit)
    return (first : rest)

numberBoundary :: Parser ()
numberBoundary =
    notFollowedBy $
        satisfy $
            \c -> isDigit c || isAsciiLower c || isAsciiUpper c || c == '_' || c == '.' || c == '\''
