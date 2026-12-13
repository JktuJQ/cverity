{-# LANGUAGE OverloadedStrings #-}

module Cverity.Syntax.Parser.Declaration.Initializer where

import Control.Applicative (optional, some, (<|>))
import Data.Maybe (fromMaybe)

import Text.Megaparsec (between, sepEndBy)

import Cverity.Syntax.AST.Declaration.Initializer (Designator (..), Initializer (..))
import Cverity.Syntax.Common (Parser)
import Cverity.Syntax.Lexer.Identifier (identifier)
import Cverity.Syntax.Lexer.Punctuator (punctuatorSymbol)
import Cverity.Syntax.Parser.Expression (expressionWithAssignment, expressionWithConditional)

designator :: Parser Designator
designator =
    MemberDesignator <$> (punctuatorSymbol "." *> identifier)
        <|> ArrayDesignator <$> between (punctuatorSymbol "[") (punctuatorSymbol "]") expressionWithConditional

initializerEntry :: Parser ([Designator], Initializer)
initializerEntry = do
    designation <- optional (some designator <* punctuatorSymbol "=")
    value <- initializer
    return (fromMaybe [] designation, value)

bracedInitializer :: Parser Initializer
bracedInitializer =
    BracedInitializer
        <$> between
            (punctuatorSymbol "{")
            (punctuatorSymbol "}")
            (initializerEntry `sepEndBy` punctuatorSymbol ",")

initializer :: Parser Initializer
initializer = bracedInitializer <|> ExpressionInitializer <$> expressionWithAssignment
