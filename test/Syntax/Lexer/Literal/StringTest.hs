{-# LANGUAGE OverloadedStrings #-}

module Syntax.Lexer.Literal.StringTest
    ( tests
    ) where

import Data.Foldable (traverse_)
import Data.Text qualified as Text

import Hedgehog (Gen, Property, PropertyT, annotate, failure, forAll, property, withTests, (===))
import Hedgehog.Gen qualified as Gen
import Hedgehog.Range qualified as Range
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.Hedgehog (testPropertyNamed)
import Text.Megaparsec (eof, errorBundlePretty, runParser)

import Cverity.Syntax.AST.Expression.Literal
    ( EncodingPrefix (..)
    , Literal (StringLiteral)
    , QuotedCharacter (..)
    , StringLiteral (StringConstant)
    )
import Cverity.Syntax.Lexer.Literal.String (stringLiteral)

checkString :: String -> StringLiteral -> PropertyT IO ()
checkString source expected = do
    annotate (show source)
    case runParser (stringLiteral <* eof) "<string>" (Text.pack source) of
        Left err -> annotate (errorBundlePretty err) >> failure
        Right result -> result === StringLiteral expected

genFragment :: String -> Gen (String, [QuotedCharacter])
genFragment prefix = do
    elements <-
        Gen.list (Range.linear 0 8) $
            Gen.element
                [ ("a", SourceCharacter 'a')
                , ("'", SourceCharacter '\'')
                , (" ", SourceCharacter ' ')
                , ("\\n", SimpleEscape 'n')
                , ("\\\"", SimpleEscape '"')
                , ("\\\\", SimpleEscape '\\')
                ]
    return (prefix <> "\"" <> concatMap fst elements <> "\"", map snd elements)

adjacentStrings :: Property
adjacentStrings = property $ do
    (encoding, prefix) <-
        forAll $
            Gen.element [(Nothing, ""), (Just Utf8, "u8"), (Just Utf16, "u"), (Just Utf32, "U"), (Just Wide, "L")]
    (first, firstContent) <- forAll (genFragment prefix)
    fragments <- forAll $ Gen.list (Range.linear 1 5) $ do
        gap <- Gen.element ["", " ", "\n", " /* gap */ ", " // gap\n"]
        spelling <- Gen.element ["", prefix]
        (fragment, content) <- genFragment spelling
        return (gap <> fragment, content)
    checkString
        (first <> concatMap fst fragments)
        (StringConstant encoding (firstContent <> concatMap snd fragments))

escapeBoundaries :: Property
escapeBoundaries = withTests 1 $ property $ do
    checkString "\"\"" (StringConstant Nothing [])
    checkString "\"\\x41\" \"B\"" (StringConstant Nothing [NumericEscape 65, SourceCharacter 'B'])
    checkString "\"\\x41B\"" (StringConstant Nothing [NumericEscape 1051])
    checkString "\"\\1234\"" (StringConstant Nothing [NumericEscape 83, SourceCharacter '4'])
    checkString
        "\"\\u03A9A\\U0001F600B\""
        ( StringConstant
            Nothing
            [UniversalCharacterName 0x3A9, SourceCharacter 'A', UniversalCharacterName 0x1F600, SourceCharacter 'B']
        )

invalidStrings :: Property
invalidStrings =
    withTests 1 $
        property $
            traverse_
                reject
                [ "\"unterminated"
                , "\"a\" \"b"
                , "\"a\nb\""
                , "\"\\q\""
                , "\"\\x\""
                , "\"\\u123\""
                , "\"\\U0000123\""
                , "u8 \"a\""
                , "u\"a\" \"\" U\"b\""
                ]
  where
    reject source = do
        annotate (show source)
        case runParser (stringLiteral <* eof) "<string>" (Text.pack source) of
            Left _ -> return ()
            Right result -> annotate (show result) >> failure

tests :: TestTree
tests =
    testGroup
        "String literals"
        [ testPropertyNamed "Concatenates compatible fragments" "adjacentStrings" adjacentStrings
        , testPropertyNamed "Preserves escape boundaries" "escapeBoundaries" escapeBoundaries
        , testPropertyNamed "Rejects malformed strings" "invalidStrings" invalidStrings
        ]
