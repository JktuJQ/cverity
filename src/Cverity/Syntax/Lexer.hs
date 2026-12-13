{-# LANGUAGE OverloadedStrings #-}

module Cverity.Syntax.Lexer where

import Data.Char (isAlphaNum, isMark)
import Data.Text (Text)

import Text.Megaparsec (choice, notFollowedBy, satisfy, try)
import Text.Megaparsec.Char (space1, string)
import Text.Megaparsec.Char.Lexer qualified as L

import Cverity.Syntax.Common (Parser)
import Cverity.Syntax.Keyword (Keyword, keywordAlternatives, keywordText)

sc :: Parser ()
sc = L.space space1 (L.skipLineComment "//") (L.skipBlockComment "/*" "*/")

lexeme :: Parser a -> Parser a
lexeme = L.lexeme sc

symbol :: Text -> Parser Text
symbol = L.symbol sc

terminated :: Parser a -> Parser a
terminated = (<* symbol ";")

keyword :: Keyword -> Parser Text
keyword word = lexeme $ try $ do
    matched <- choice (map string (keywordText word : keywordAlternatives word))
    _ <- notFollowedBy (satisfy (\c -> isAlphaNum c || isMark c || c == '_' || c == '\\'))
    return matched
