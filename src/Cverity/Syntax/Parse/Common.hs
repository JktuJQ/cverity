module Cverity.Syntax.Parse.Common
    ( Parser
    ) where

import Data.Text (Text)
import Text.Megaparsec (Parsec)

import Cverity.Syntax.Parse.Error (Error)

type Parser = Parsec Error Text
