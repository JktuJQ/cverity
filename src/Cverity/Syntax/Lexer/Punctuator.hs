{-# LANGUAGE OverloadedStrings #-}

module Cverity.Syntax.Lexer.Punctuator where

import Data.List (sortOn)
import Data.Ord (Down (Down))
import Data.Text (Text)
import Data.Text qualified as Text

import Text.Megaparsec (choice)
import Text.Megaparsec.Char (string)

import Cverity.Syntax.Common (Parser)

punctuatorSpellings :: [Text]
punctuatorSpellings =
    [ "["
    , "]"
    , "("
    , ")"
    , "{"
    , "}"
    , "."
    , "->"
    , "++"
    , "--"
    , "&"
    , "*"
    , "+"
    , "-"
    , "~"
    , "!"
    , "/"
    , "%"
    , "<<"
    , ">>"
    , "<"
    , ">"
    , "<="
    , ">="
    , "=="
    , "!="
    , "^"
    , "|"
    , "&&"
    , "||"
    , "?"
    , ":"
    , "::"
    , ";"
    , "..."
    , "="
    , "*="
    , "/="
    , "%="
    , "+="
    , "-="
    , "<<="
    , ">>="
    , "&="
    , "^="
    , "|="
    , ","
    , "#"
    , "##"
    , "<:"
    , ":>"
    , "<%"
    , "%>"
    , "%:"
    , "%:%:"
    ]

punctuator :: Parser Text
punctuator = choice (map string (sortOn (Down . Text.length) punctuatorSpellings))
