{-# LANGUAGE OverloadedStrings #-}

module Syntax.Lexer.Literal.BoolTest
    ( tests
    ) where

import Data.Foldable (traverse_)
import Data.Text (Text)

import Hedgehog (Property, annotate, failure, property, withTests, (===))
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.Hedgehog (testPropertyNamed)
import Text.Megaparsec (eof, errorBundlePretty, runParser, takeRest, (<|>))

import Cverity.Syntax.AST.Expression.Literal (Literal (BooleanLiteral))
import Cverity.Syntax.Lexer.Literal.Bool (booleanLiteral)

booleanConstant :: Bool -> Text -> [Text] -> Property
booleanConstant value source longerWords = withTests 1 $ property $ do
    let check (input, expected) = do
            annotate (show input)
            case runParser (((Right <$> booleanLiteral) <|> (Left <$> takeRest)) <* eof) "<literal>" input of
                Left err -> annotate (errorBundlePretty err) >> failure
                Right result -> result === expected
    check (source, Right (BooleanLiteral value))
    traverse_ (\word -> check (word, Left word)) longerWords

tests :: TestTree
tests =
    testGroup
        "Boolean literals"
        [ testPropertyNamed
            "Recognizes true as a whole word"
            "trueLiteral"
            (booleanConstant True "true /* comment */" ["trueValue", "true\\u03A9"])
        , testPropertyNamed
            "Recognizes false as a whole word"
            "falseLiteral"
            (booleanConstant False "false" ["false_1"])
        ]
