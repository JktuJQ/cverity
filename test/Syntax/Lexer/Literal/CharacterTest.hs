{-# LANGUAGE OverloadedStrings #-}

module Syntax.Lexer.Literal.CharacterTest
    ( tests
    ) where

import Data.Foldable (traverse_)
import Data.Text qualified as Text
import Numeric (showHex, showOct)

import Hedgehog (Property, PropertyT, annotate, failure, forAll, property, withTests, (===))
import Hedgehog.Gen qualified as Gen
import Hedgehog.Range qualified as Range
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.Hedgehog (testPropertyNamed)
import Text.Megaparsec (eof, errorBundlePretty, runParser)

import Cverity.Syntax.AST.Literal (Literal (..), QuotedCharacter (..))
import Cverity.Syntax.Lexer.Literal.Character (character)

checkCharacter :: String -> QuotedCharacter -> PropertyT IO ()
checkCharacter body expected = do
    let source = "'" <> body <> "'"
    annotate source
    case runParser (character <* eof) "<character>" (Text.pack source) of
        Left err -> annotate (errorBundlePretty err) >> failure
        Right result -> result === CharacterLiteral expected

ordinaryCharacters :: Property
ordinaryCharacters = property $ do
    symbol <- forAll (Gen.filter (`notElem` ['\'', '\\', '\n', '\r']) Gen.unicode)
    checkCharacter [symbol] (SourceCharacter symbol)

simpleEscapes :: Property
simpleEscapes =
    withTests 1 $
        property $
            traverse_ checkEscape ['a', 'b', 'f', 'n', 'r', 't', 'v', '\'', '"', '?', '\\']
  where
    checkEscape code = checkCharacter ['\\', code] (SimpleEscape code)

numericEscapes :: Property
numericEscapes = property $ do
    octal <- forAll (Gen.integral (Range.linear 0 511))
    hexadecimal <- forAll (Gen.integral (Range.linear 0 (2 ^ (64 :: Int))))
    checkCharacter ("\\" <> showOct octal "") (NumericEscape octal)
    checkCharacter ("\\x" <> showHex hexadecimal "") (NumericEscape hexadecimal)

invalidCharacters :: Property
invalidCharacters =
    withTests 1 $
        property $
            traverse_ reject ["''", "'''", "'ab'", "'a", "'\\q'", "'\\'", "'\\x'", "'\\1234'", "'\n'", "'\r'"]
  where
    reject source = do
        annotate (show source)
        case runParser (character <* eof) "<character>" (Text.pack source) of
            Left _ -> return ()
            Right result -> annotate (show result) >> failure

tests :: TestTree
tests =
    testGroup
        "Character literals"
        [ testPropertyNamed "Accepts ordinary characters" "ordinaryCharacters" ordinaryCharacters
        , testPropertyNamed "Accepts all simple escapes" "simpleEscapes" simpleEscapes
        , testPropertyNamed "Accepts numeric escapes" "numericEscapes" numericEscapes
        , testPropertyNamed "Rejects malformed constants" "invalidCharacters" invalidCharacters
        ]
