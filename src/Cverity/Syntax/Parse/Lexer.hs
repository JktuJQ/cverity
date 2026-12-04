{-# LANGUAGE OverloadedStrings #-}

module Cverity.Syntax.Parse.Lexer
    ( sc
    , symbol
    , integer
    ) where

import Cverity.Syntax.Parse.Common (Parser)
import Data.Text (Text)
import Text.Megaparsec.Char (space1)
import Text.Megaparsec.Char.Lexer qualified as L

sc :: Parser ()
sc = L.space space1 (L.skipLineComment "//") (L.skipBlockComment "/*" "*/")

symbol :: Text -> Parser Text
symbol = L.symbol sc

integer :: Parser Integer
integer = L.lexeme sc L.decimal

