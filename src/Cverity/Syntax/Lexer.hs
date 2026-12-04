{-# LANGUAGE OverloadedStrings #-}

module Cverity.Syntax.Lexer
    ( sc
    , symbol
    , lexeme
    ) where

import Cverity.Syntax.Common (Parser)
import Data.Text (Text)
import Text.Megaparsec.Char (space1)
import Text.Megaparsec.Char.Lexer qualified as L

sc :: Parser ()
sc = L.space space1 (L.skipLineComment "//") (L.skipBlockComment "/*" "*/")

lexeme :: Parser a -> Parser a
lexeme = L.lexeme sc

symbol :: Text -> Parser Text
symbol = L.symbol sc
