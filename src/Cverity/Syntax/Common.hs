module Cverity.Syntax.Common where

import Data.Text (Text)

import Text.Megaparsec (Parsec)

import Cverity.Syntax.Error (Error)

type Parser = Parsec Error Text
