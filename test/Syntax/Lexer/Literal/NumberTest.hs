{-# LANGUAGE OverloadedStrings #-}

module Syntax.Lexer.Literal.NumberTest
    ( tests
    ) where

import Data.Char (intToDigit)
import Data.Text qualified as Text
import Numeric (showIntAtBase)

import Hedgehog (Gen, Property, annotate, failure, forAll, property, withTests, (===))
import Hedgehog.Gen qualified as Gen
import Hedgehog.Range qualified as Range
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.Hedgehog (testPropertyNamed)

import Text.Megaparsec (eof, errorBundlePretty, runParser)

import Cverity.Syntax.AST.Literal
    ( IntegerBase (..)
    , IntegerLength (..)
    , IntegerSuffix (..)
    , Literal (..)
    )
import Cverity.Syntax.Lexer.Literal.Number (integer)

separateDigits :: String -> Gen String
separateDigits [] = pure []
separateDigits (first : rest) = do
    chunks <- traverse separate rest
    pure (first : concat chunks)
  where
    separate digit = Gen.element [[digit], ['\'', digit]]

genDigits :: Gen (IntegerBase, Integer, String, String)
genDigits = do
    (base, radix, prefixes, minimumValue) <-
        Gen.element
            [ (Binary, 2, ["0b", "0B"], 0)
            , (Octal, 8, [""], 0)
            , (Decimal, 10, [""], 1)
            , (Hexadecimal, 16, ["0x", "0X"], 0)
            ]
    value <- Gen.integral (Range.linear minimumValue (2 ^ (128 :: Int)))
    prefix <- Gen.element prefixes
    let digits = showIntAtBase radix intToDigit value ""
    let octalDigits = if base == Octal && value /= 0 then '0' : digits else digits
    separated <- separateDigits octalDigits
    pure (base, value, prefix, separated)

genSuffix :: Gen (IntegerSuffix, String)
genSuffix = do
    unsigned <- Gen.element ["", "u", "U"]
    (len, spelling) <-
        Gen.element
            [ (DefaultLength, "")
            , (Long, "l")
            , (Long, "L")
            , (LongLong, "ll")
            , (LongLong, "LL")
            ]
    suffix <- Gen.element [unsigned <> spelling, spelling <> unsigned]
    pure (IntegerSuffix (not (null unsigned)) len, suffix)

validLiterals :: Property
validLiterals = withTests 300 $ property $ do
    (base, value, prefix, digits) <- forAll genDigits
    (suffix, spelling) <- forAll genSuffix
    let source = prefix <> digits <> spelling
    annotate source
    case runParser (integer <* eof) "<literal>" (Text.pack source) of
        Left err -> annotate (errorBundlePretty err) >> failure
        Right literal -> literal === IntegerLiteral base value suffix

invalidLiterals :: Property
invalidLiterals = withTests 300 $ property $ do
    (_, _, prefix, digits) <- forAll genDigits
    source <-
        forAll $
            Gen.element
                [ prefix <> "'" <> digits
                , prefix <> digits <> "'"
                , prefix <> digits <> "''0"
                , prefix <> digits <> "UU"
                , prefix <> digits <> "lL"
                , "0b" <> digits <> "2"
                , "0" <> digits <> "8"
                ]
    case runParser (integer <* eof) "<literal>" (Text.pack source) of
        Left _ -> pure ()
        Right literal -> annotate (show literal) >> failure

integerTests :: TestTree
integerTests =
    testGroup
        "Integer literals"
        [ testPropertyNamed "Accepts generated literals" "validLiterals" validLiterals
        , testPropertyNamed "Rejects malformed literals" "invalidLiterals" invalidLiterals
        ]

tests :: TestTree
tests = testGroup "Numbers" [integerTests]
