{-# LANGUAGE OverloadedStrings #-}

module Syntax.Lexer.Literal.NullptrTest
    ( tests
    ) where

import Data.Foldable (traverse_)

import Hedgehog (Property, annotate, failure, property, withTests, (===))
import Test.Tasty (TestTree)
import Test.Tasty.Hedgehog (testPropertyNamed)
import Text.Megaparsec (eof, errorBundlePretty, runParser, takeRest, (<|>))

import Cverity.Syntax.AST.Expression.Literal (Literal (NullptrLiteral))
import Cverity.Syntax.Lexer.Literal.Nullptr (nullptrLiteral)

nullptrConstant :: Property
nullptrConstant = withTests 1 $ property $ do
    let check (source, expected) = do
            annotate (show source)
            case runParser (((Right <$> nullptrLiteral) <|> (Left <$> takeRest)) <* eof) "<literal>" source of
                Left err -> annotate (errorBundlePretty err) >> failure
                Right result -> result === expected
    traverse_ check [("nullptr", Right NullptrLiteral), ("nullptr2", Left "nullptr2")]

tests :: TestTree
tests = testPropertyNamed "Recognizes nullptr as a whole word" "nullptrConstant" nullptrConstant
