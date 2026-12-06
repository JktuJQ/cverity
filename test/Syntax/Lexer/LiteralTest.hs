{-# LANGUAGE OverloadedStrings #-}

module Syntax.Lexer.LiteralTest
    ( tests
    ) where

import Data.Char (intToDigit)
import Data.Foldable (traverse_)
import Data.Text (Text)
import Data.Text qualified as Text
import Numeric (showHex, showIntAtBase, showOct)

import Hedgehog (Gen, Property, PropertyT, annotate, failure, forAll, property, withTests, (===))
import Hedgehog.Gen qualified as Gen
import Hedgehog.Range qualified as Range
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.Hedgehog (testPropertyNamed)
import Text.Megaparsec (eof, errorBundlePretty, runParser, takeRest, (<|>))

import Cverity.Syntax.AST.Expression (Literal (..))
import Cverity.Syntax.AST.Expression.Literal
    ( CharacterLiteral (CharacterConstant)
    , EncodingPrefix (..)
    , FloatingBase (..)
    , FloatingLiteral (..)
    , FloatingSuffix (..)
    , IntegerBase (..)
    , IntegerLength (..)
    , IntegerLiteral (..)
    , IntegerSuffix (..)
    , QuotedCharacter (..)
    , StringLiteral (StringConstant)
    , UnsignedSuffix (..)
    )
import Cverity.Syntax.Common (Parser)
import Cverity.Syntax.Lexer.Literal.Bool (booleanLiteral)
import Cverity.Syntax.Lexer.Literal.Character (characterLiteral)
import Cverity.Syntax.Lexer.Literal.Nullptr (nullptrLiteral)
import Cverity.Syntax.Lexer.Literal.Number (numberLiteral)
import Cverity.Syntax.Lexer.Literal.String (stringLiteral)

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

numberTests :: TestTree
numberTests = testGroup "Numbers" [integerTests, floatingTests]

checkCharacter :: String -> QuotedCharacter -> PropertyT IO ()
checkCharacter body expected = do
    (prefix, spelling) <-
        forAll $
            Gen.element [(Nothing, ""), (Just Utf8, "u8"), (Just Utf16, "u"), (Just Utf32, "U"), (Just Wide, "L")]
    let source = spelling <> "'" <> body <> "'"
    annotate source
    case runParser (characterLiteral <* eof) "<character>" (Text.pack source) of
        Left err -> annotate (errorBundlePretty err) >> failure
        Right result -> result === CharacterLiteral (CharacterConstant prefix [expected])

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

universalNames :: Property
universalNames = property $ do
    checkCharacter "\\u0041" (UniversalCharacterName 0x41)
    checkCharacter "\\U00000041" (UniversalCharacterName 0x41)

multicharacterConstants :: Property
multicharacterConstants = withTests 1 $ property $ do
    let check (source, prefix, content) = do
            annotate (show source)
            case runParser (characterLiteral <* eof) "<character>" source of
                Left err -> annotate (errorBundlePretty err) >> failure
                Right result -> result === CharacterLiteral (CharacterConstant prefix content)
    traverse_
        check
        [ ("'ab'", Nothing, [SourceCharacter 'a', SourceCharacter 'b'])
        , ("L'\\1234'", Just Wide, [NumericEscape 0o123, SourceCharacter '4'])
        , ("'\\u0041B'", Nothing, [UniversalCharacterName 0x41, SourceCharacter 'B'])
        ]

invalidCharacters :: Property
invalidCharacters =
    withTests 1 $
        property $
            traverse_
                reject
                [ "''"
                , "'''"
                , "'a"
                , "'\\q'"
                , "'\\'"
                , "'\\x'"
                , "'\n'"
                , "'\r'"
                , "u8'ab'"
                , "u'ab'"
                , "U'ab'"
                , "'\\u123'"
                , "'\\U0000123'"
                ]
  where
    reject source = do
        annotate (show source)
        case runParser (characterLiteral <* eof) "<character>" (Text.pack source) of
            Left _ -> return ()
            Right result -> annotate (show result) >> failure

characterTests :: TestTree
characterTests =
    testGroup
        "Character literals"
        [ testPropertyNamed "Accepts ordinary characters" "ordinaryCharacters" ordinaryCharacters
        , testPropertyNamed "Accepts all simple escapes" "simpleEscapes" simpleEscapes
        , testPropertyNamed "Accepts numeric escapes" "numericEscapes" numericEscapes
        , testPropertyNamed "Accepts universal character names" "universalNames" universalNames
        , testPropertyNamed "Accepts multicharacter constants" "multicharacterConstants" multicharacterConstants
        , testPropertyNamed "Rejects malformed constants" "invalidCharacters" invalidCharacters
        ]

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

stringTests :: TestTree
stringTests =
    testGroup
        "String literals"
        [ testPropertyNamed "Concatenates compatible fragments" "adjacentStrings" adjacentStrings
        , testPropertyNamed "Preserves escape boundaries" "escapeBoundaries" escapeBoundaries
        , testPropertyNamed "Rejects malformed strings" "invalidStrings" invalidStrings
        ]

wholeWord :: Parser Literal -> Text -> Literal -> [Text] -> Property
wholeWord parser source expected longerWords = withTests 1 $ property $ do
    let check (input, result) = do
            annotate (show input)
            case runParser (((Right <$> parser) <|> (Left <$> takeRest)) <* eof) "<literal>" input of
                Left err -> annotate (errorBundlePretty err) >> failure
                Right actual -> actual === result
    check (source, Right expected)
    traverse_ (\word -> check (word, Left word)) longerWords

predefinedConstants :: TestTree
predefinedConstants =
    testGroup
        "Predefined constants"
        [ testPropertyNamed "Recognizes true as a whole word" "trueLiteral" $
            wholeWord booleanLiteral "true /* comment */" (BooleanLiteral True) ["trueValue", "true\\u03A9"]
        , testPropertyNamed "Recognizes false as a whole word" "falseLiteral" $
            wholeWord booleanLiteral "false" (BooleanLiteral False) ["false_1"]
        , testPropertyNamed "Recognizes nullptr as a whole word" "nullptrLiteral" $
            wholeWord nullptrLiteral "nullptr" NullptrLiteral ["nullptr2"]
        ]

tests :: TestTree
tests =
    testGroup
        "Literals"
        [ numberTests
        , characterTests
        , stringTests
        , predefinedConstants
        ]
