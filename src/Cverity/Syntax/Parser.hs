module Cverity.Syntax.Parser where

import Data.Text (Text)

import Text.Megaparsec (ParseErrorBundle, eof, runParser)

import Cverity.Syntax.AST.TranslationUnit (TranslationUnit)
import Cverity.Syntax.Common (Parser)
import Cverity.Syntax.Error (Error)
import Cverity.Syntax.Lexer (sc)
import Cverity.Syntax.Parser.TranslationUnit (translationUnit)

parse :: Parser a -> FilePath -> Text -> Either (ParseErrorBundle Text Error) a
parse parser = runParser (sc *> parser <* eof)

parseTranslationUnit :: FilePath -> Text -> Either (ParseErrorBundle Text Error) TranslationUnit
parseTranslationUnit = parse translationUnit
