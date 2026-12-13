module Cverity.Syntax.Parser where

import Data.Text (Text)

import Text.Megaparsec (ParseErrorBundle, eof, runParser)

import Cverity.Syntax.Common (Parser)
import Cverity.Syntax.Error (Error)
import Cverity.Syntax.Lexer (sc)

parse :: Parser a -> FilePath -> Text -> Either (ParseErrorBundle Text Error) a
parse parser = runParser (sc *> parser <* eof)
