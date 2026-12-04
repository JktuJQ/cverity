module Cverity.Syntax.Common
    ( Parser
    ) where

import Data.Text (Text)
import Text.Megaparsec (Parsec)

import Cverity.Syntax.Error (Error)

type Parser = Parsec Error Text
