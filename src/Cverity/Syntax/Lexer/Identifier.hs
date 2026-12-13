module Cverity.Syntax.Lexer.Identifier where

import Data.Char (isAsciiLower, isAsciiUpper, isDigit)
import Data.Set qualified as Set
import Data.Text qualified as Text

import Text.Megaparsec (satisfy, takeWhileP)

import Cverity.Syntax.AST.Expression.Identifier (Identifier (Identifier))
import Cverity.Syntax.Common (Parser)
import Cverity.Syntax.Keyword (keywordSpellings)
import Cverity.Syntax.Lexer (lexeme)

identifierStart :: Char -> Bool
identifierStart c = isAsciiLower c || isAsciiUpper c || c == '_'

identifierContinuation :: Char -> Bool
identifierContinuation c = identifierStart c || isDigit c

identifier :: Parser Identifier
identifier = lexeme $ do
    first <- satisfy identifierStart
    rest <- takeWhileP Nothing identifierContinuation
    let spelling = Text.cons first rest
    if Set.member spelling keywordSpellings
        then fail "reserved keyword"
        else return (Identifier spelling)
