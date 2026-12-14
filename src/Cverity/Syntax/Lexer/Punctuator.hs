{-# LANGUAGE OverloadedStrings #-}

module Cverity.Syntax.Lexer.Punctuator where

import Control.Monad (guard)
import Data.List (sortOn)
import Data.Ord (Down (Down))
import Data.Text (Text)
import Data.Text qualified as Text

import Text.Megaparsec (between, choice, try)
import Text.Megaparsec.Char (string)

import Cverity.Syntax.Common (Parser)
import Cverity.Syntax.Lexer (lexeme)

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

punctuatorSpelling :: Parser Text
punctuatorSpelling = choice (map string (sortOn (Down . Text.length) punctuatorSpellings))

canonicalPunctuator :: Text -> Text
canonicalPunctuator "<:" = "["
canonicalPunctuator ":>" = "]"
canonicalPunctuator "<%" = "{"
canonicalPunctuator "%>" = "}"
canonicalPunctuator "%:" = "#"
canonicalPunctuator "%:%:" = "##"
canonicalPunctuator spelling = spelling

punctuator :: Parser Text
punctuator = canonicalPunctuator <$> punctuatorSpelling

punctuatorSymbol :: Text -> Parser ()
punctuatorSymbol expected = lexeme $ try $ do
    actual <- punctuator
    guard (actual == expected)

terminated :: Parser a -> Parser a
terminated = (<* punctuatorSymbol ";")

data BracketPair
    = Parentheses
    | SquareBrackets
    | Braces
    deriving (Bounded, Enum, Eq, Show)

bracketSpellings :: BracketPair -> (Text, Text)
bracketSpellings Parentheses = ("(", ")")
bracketSpellings SquareBrackets = ("[", "]")
bracketSpellings Braces = ("{", "}")

bracketed :: BracketPair -> Parser a -> Parser a
bracketed pair =
    let (opening, closing) = bracketSpellings pair
     in between (punctuatorSymbol opening) (punctuatorSymbol closing)
