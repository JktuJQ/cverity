module Cverity.Syntax.Lexer.Literal.String where

import Control.Applicative (many, optional, some, (<|>))
import Data.List (nub)

import Text.Megaparsec (satisfy, try)
import Text.Megaparsec.Char (char)

import Cverity.Syntax.AST.Expression.Literal
    ( Literal (StringLiteral)
    , QuotedCharacter (SourceCharacter)
    , StringLiteral (StringConstant)
    )
import Cverity.Syntax.Common (Parser)
import Cverity.Syntax.Lexer (lexeme)
import Cverity.Syntax.Lexer.Literal.Character (encodingPrefix, escapedCharacter)

ordinaryStringCharacter :: Parser QuotedCharacter
ordinaryStringCharacter = SourceCharacter <$> satisfy (\c -> c /= '"' && c /= '\\' && c /= '\n' && c /= '\r')

stringConstant :: Parser StringLiteral
stringConstant = do
    prefix <- try (optional encodingPrefix <* char '"')
    content <- many (ordinaryStringCharacter <|> escapedCharacter)
    _ <- char '"'
    return (StringConstant prefix content)

stringLiteral :: Parser Literal
stringLiteral = do
    fragments <- some (lexeme stringConstant)
    prefix <- case nub [encoding | StringConstant (Just encoding) _ <- fragments] of
        [] -> return Nothing
        [encoding] -> return (Just encoding)
        _ -> fail "incompatible encoding prefixes in adjacent string literals"
    let content = concat [characters | StringConstant _ characters <- fragments]
    return (StringLiteral (StringConstant prefix content))
