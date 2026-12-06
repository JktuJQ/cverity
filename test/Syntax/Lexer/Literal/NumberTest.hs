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

import Cverity.Syntax.AST.Expression.Literal
    ( FloatingBase (..)
    , FloatingLiteral (..)
    , FloatingSuffix (..)
    , IntegerBase (..)
    , IntegerLength (..)
    , IntegerLiteral (..)
    , IntegerSuffix (..)
    , Literal (..)
    , UnsignedSuffix (..)
    )
import Cverity.Syntax.Lexer.Literal.Number (numberLiteral)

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
    (unsigned, unsignedSpelling) <-
        Gen.element [(Nothing, ""), (Just UnsignedSuffix, "u"), (Just UnsignedSuffix, "U")]
    (len, spelling) <-
        Gen.element
            [ (DefaultLength, "")
            , (Long, "l")
            , (Long, "L")
            , (LongLong, "ll")
            , (LongLong, "LL")
            , (BitPrecise, "wb")
            , (BitPrecise, "WB")
            ]
    suffix <- Gen.element [unsignedSpelling <> spelling, spelling <> unsignedSpelling]
    pure (IntegerSuffix unsigned len, suffix)

validLiterals :: Property
validLiterals = withTests 300 $ property $ do
    (base, value, prefix, digits) <- forAll genDigits
    (suffix, spelling) <- forAll genSuffix
    let source = prefix <> digits <> spelling
    annotate source
    case runParser (numberLiteral <* eof) "<literal>" (Text.pack source) of
        Left err -> annotate (errorBundlePretty err) >> failure
        Right literal -> literal === IntegerLiteral (IntegerConstant base value suffix)

invalidLiterals :: Property
invalidLiterals = withTests 300 $ property $ do
    (_, value, prefix, digits) <- forAll genDigits
    source <-
        forAll $
            Gen.element
                [ prefix <> "'" <> digits
                , prefix <> digits <> "'"
                , prefix <> digits <> "''0"
                , prefix <> digits <> "UU"
                , prefix <> digits <> "lL"
                , prefix <> digits <> "wB"
                , prefix <> digits <> "Wb"
                , prefix <> digits <> "wbl"
                , prefix <> digits <> "uwbu"
                , "0b" <> digits <> "2"
                , "0" <> show value <> "8"
                ]
    case runParser (numberLiteral <* eof) "<literal>" (Text.pack source) of
        Left _ -> pure ()
        Right literal -> annotate (show literal) >> failure

integerTests :: TestTree
integerTests =
    testGroup
        "Integer literals"
        [ testPropertyNamed "Accepts generated literals" "validLiterals" validLiterals
        , testPropertyNamed "Rejects malformed literals" "invalidLiterals" invalidLiterals
        ]

genFloatingDigits :: Integer -> Gen (Integer, String, Int)
genFloatingDigits radix = do
    value <- Gen.integral (Range.linear 0 (2 ^ (64 :: Int)))
    leadingZeros <- Gen.int (Range.linear 0 3)
    let digits = replicate leadingZeros '0' <> showIntAtBase radix intToDigit value ""
    spelling <- separateDigits digits
    return (value, spelling, length digits)

genFloatingSuffix :: FloatingBase -> Gen (FloatingSuffix, String)
genFloatingSuffix base = do
    let common = [(DefaultFloating, ""), (FloatSuffix, "f"), (FloatSuffix, "F"), (LongDoubleSuffix, "L")]
    case base of
        DecimalFloating ->
            Gen.element (common <> [(Decimal32Suffix, "df"), (Decimal64Suffix, "DD"), (Decimal128Suffix, "dl")])
        HexadecimalFloating -> Gen.element common

genFloatingLiteral :: FloatingBase -> Gen (String, FloatingLiteral)
genFloatingLiteral base = do
    let (radix, exponentPerDigit) = case base of
            DecimalFloating -> (10, 1)
            HexadecimalFloating -> (16, 4)
    (whole, wholeSpelling, _) <- genFloatingDigits radix
    (fraction, fractionSpelling, places) <- genFloatingDigits radix
    (significandSpelling, coefficient, fractionLength, hasPoint) <-
        Gen.element
            [ (wholeSpelling, whole, 0, False)
            , (wholeSpelling <> ".", whole, 0, True)
            , ("." <> fractionSpelling, fraction, places, True)
            , (wholeSpelling <> "." <> fractionSpelling, whole * radix ^ places + fraction, places, True)
            ]
    (magnitude, exponentDigits, _) <- genFloatingDigits 10
    (sign, power) <- Gen.element [("", magnitude), ("+", magnitude), ("-", negate magnitude)]
    (prefix, exponentSpelling, explicitPower) <- case base of
        DecimalFloating -> do
            marker <- Gen.element ["e", "E"]
            let withExponent = ("", marker <> sign <> exponentDigits, power)
            if hasPoint then Gen.element [withExponent, ("", "", 0)] else return withExponent
        HexadecimalFloating -> do
            prefix <- Gen.element ["0x", "0X"]
            marker <- Gen.element ["p", "P"]
            return (prefix, marker <> sign <> exponentDigits, power)
    (suffix, suffixSpelling) <- genFloatingSuffix base
    let adjustedPower = explicitPower - exponentPerDigit * toInteger fractionLength
    return
        ( prefix <> significandSpelling <> exponentSpelling <> suffixSpelling
        , FloatingConstant base coefficient adjustedPower suffix
        )

validFloatingLiterals :: FloatingBase -> Property
validFloatingLiterals base = withTests 300 $ property $ do
    (source, expected) <- forAll (genFloatingLiteral base)
    case runParser (numberLiteral <* eof) "<literal>" (Text.pack source) of
        Left err -> annotate (errorBundlePretty err) >> failure
        Right literal -> literal === FloatingLiteral expected

invalidFloatingLiterals :: Property
invalidFloatingLiterals = withTests 300 $ property $ do
    (_, digits, _) <- forAll (genFloatingDigits 10)
    source <-
        forAll $
            Gen.element
                [ digits <> "e+"
                , digits <> ".'0"
                , "0x" <> digits <> ".0"
                , "0x" <> digits <> "p-"
                , "0x" <> digits <> "p0df"
                , "0b1." <> digits
                ]
    case runParser (numberLiteral <* eof) "<literal>" (Text.pack source) of
        Left _ -> return ()
        Right literal -> annotate (show literal) >> failure

floatingTests :: TestTree
floatingTests =
    testGroup
        "Floating literals"
        [ testPropertyNamed "Accepts decimal literals" "decimalFloatingLiterals" (validFloatingLiterals DecimalFloating)
        , testPropertyNamed
            "Accepts hexadecimal literals"
            "hexadecimalFloatingLiterals"
            (validFloatingLiterals HexadecimalFloating)
        , testPropertyNamed "Rejects malformed literals" "invalidFloatingLiterals" invalidFloatingLiterals
        ]

tests :: TestTree
tests = testGroup "Numbers" [integerTests, floatingTests]
