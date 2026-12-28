{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE PatternSynonyms #-}

module Aihc.Parser.Lex.Numbers
  ( lexFloat,
    lexHexFloat,
    lexInt,
    lexIntBase,
    withOptionalMagicHashSuffix,
  )
where

import Aihc.Parser.Lex.Types
import Aihc.Parser.Syntax.Core (Extension (BinaryLiterals, ExtendedLiterals, HexFloatLiterals, MagicHash, NumericUnderscores), FloatBase (..), FloatType (..), FloatValue (..), NumericType (..))
import Data.Char (digitToInt, isAsciiLower, isAsciiUpper, isDigit, isHexDigit, isOctDigit)
import Data.Maybe (fromMaybe)
import Data.Text (Text, pattern (:<))
import Data.Text qualified as T
import Numeric (readHex, readInt, readOct)
import Text.Read (readMaybe)

-- | A hexadecimal, octal or binary integer. Without BinaryLiterals, @0b1@ is
-- not a literal: it is the integer @0@ and the identifier @b1@.
lexIntBase :: LexerEnv -> LexerState -> Maybe (LexToken, LexerState)
lexIntBase env st =
  case lexerInput st of
    '0' :< (base :< rest)
      | base `elem` ("xXoO" :: String) || (base `elem` ("bB" :: String) && hasExt BinaryLiterals env) ->
          let isDigitChar
                | base `elem` ("xX" :: String) = isHexDigit
                | base `elem` ("oO" :: String) = isOctDigit
                | otherwise = (`elem` ("01" :: String))
              (digitsRaw, _) = takeDigitsWithUnderscores isDigitChar rest
           in if T.null digitsRaw
                then Nothing
                else
                  let raw = "0" <> T.singleton base <> digitsRaw
                      n
                        | base `elem` ("xX" :: String) = readHexLiteral raw
                        | base `elem` ("oO" :: String) = readOctLiteral raw
                        | otherwise = readBinLiteral raw
                   in Just (mkNumberToken env st (lexIntSuffix env st raw n))
    _ -> Nothing

-- | A hexadecimal float. Without HexFloatLiterals, @0x1p4@ is not a literal:
-- it is the integer @0x1@ and the identifier @p4@.
lexHexFloat :: LexerEnv -> LexerState -> Maybe (LexToken, LexerState)
lexHexFloat env st =
  case lexerInput st of
    '0' :< (x :< rest1)
      | x `elem` ("xX" :: String),
        hasExt HexFloatLiterals env,
        let (intDigits, rest2) = takeDigitsWithUnderscores isHexDigit rest1,
        not (T.null intDigits) -> do
          let (mFracDigits, rest3) =
                case rest2 of
                  '.' :< more@(d :< _)
                    | isHexDigit d ->
                        let (frac, rest') = takeDigitsWithUnderscores isHexDigit more
                         in (Just frac, rest')
                  _ -> (Nothing, rest2)
          case (mFracDigits, takeExponent "pP" rest3) of
            (Nothing, "") -> Nothing
            (mFrac, expo) ->
              let dotAndFrac = maybe "" ("." <>) mFrac
                  fracDigits = fromMaybe "" mFrac
                  raw = "0" <> T.singleton x <> intDigits <> dotAndFrac <> expo
                  digits = T.filter (/= '_')
                  value = parseHexFloatLiteral (digits intDigits) (digits fracDigits) (digits expo)
               in Just (mkNumberToken env st (lexFloatSuffix env st raw value))
    _ -> Nothing

lexFloat :: LexerEnv -> LexerState -> Maybe (LexToken, LexerState)
lexFloat env st =
  let input = lexerInput st
      startsWithUnderscore =
        case input of
          '_' :< _ -> True
          _ -> False
      (lhsRaw, rest) = takeDigitsWithUnderscores isDigit input
   in if T.null lhsRaw || startsWithUnderscore
        then Nothing
        else case rest of
          '.' :< dotRest@(d :< _)
            | isDigit d ->
                let (rhsRaw, rest') = takeDigitsWithUnderscores isDigit dotRest
                    expo = takeExponent "eE" rest'
                    raw = lhsRaw <> "." <> rhsRaw <> expo
                    normalized = T.filter (/= '_') raw
                    value = parseDecimalFloatLiteral normalized
                 in Just (mkNumberToken env st (lexFloatSuffix env st raw value))
          _ ->
            case takeExponent "eE" rest of
              "" -> Nothing
              expo ->
                let raw = lhsRaw <> expo
                    normalized = T.filter (/= '_') raw
                    value = parseDecimalFloatLiteral normalized
                 in Just (mkNumberToken env st (lexFloatSuffix env st raw value))

lexInt :: LexerEnv -> LexerState -> Maybe (LexToken, LexerState)
lexInt env st =
  let input = lexerInput st
      startsWithUnderscore =
        case input of
          '_' :< _ -> True
          _ -> False
      (digitsRaw, _) = takeDigitsWithUnderscores isDigit input
   in if T.null digitsRaw || startsWithUnderscore
        then Nothing
        else
          let digits = T.filter (/= '_') digitsRaw
              n = read (T.unpack digits) :: Integer
           in Just (mkNumberToken env st (lexIntSuffix env st digitsRaw n))

-- | Parse optional MagicHash suffix (# or ##) and return the hash text and new state.
magicHashSuffix :: LexerEnv -> LexerState -> Maybe (Text, LexerState)
magicHashSuffix env st =
  case lexerInput st of
    '#' :< rest
      | hasExt MagicHash env ->
          case rest of
            '#' :< _ -> Just ("##", advanceN 2 st)
            _ -> Just ("#", advanceN 1 st)
    _ -> Nothing

-- | Parse optional MagicHash and ExtendedLiterals suffix for integers.
-- Handles: (nothing), #, ##, #Int8, #Int16, #Int32, #Int64, #Int, #Word8, #Word16, #Word32, #Word64, #Word
lexIntSuffix :: LexerEnv -> LexerState -> Text -> Integer -> (Text, LexTokenKind, LexerState)
lexIntSuffix env st raw n =
  let st' = advanceChars raw st
      input = lexerInput st'
      withMagicHash =
        case magicHashSuffix env st' of
          Just ("##", st'') -> (raw <> "##", TkInteger n TWordHash, st'')
          Just ("#", st'') -> (raw <> "#", TkInteger n TIntHash, st'')
          _ -> (raw, TkInteger n TInteger, st')
   in case input of
        '#' :< rest
          | hasExt ExtendedLiterals env ->
              case parseExtendedIntSuffix rest of
                Just (typeName, suffixLen) ->
                  let fullRaw = raw <> T.take (1 + suffixLen) input
                      st'' = advanceN (1 + suffixLen) st'
                   in (fullRaw, TkInteger n typeName, st'')
                Nothing -> withMagicHash
          | otherwise -> withMagicHash
        _ -> (raw, TkInteger n TInteger, st')

-- | Parse optional MagicHash and ExtendedLiterals suffix for floats.
-- Handles: (nothing), #, ##
lexFloatSuffix :: LexerEnv -> LexerState -> Text -> FloatValue -> (Text, LexTokenKind, LexerState)
lexFloatSuffix env st raw value =
  let st' = advanceChars raw st
   in case magicHashSuffix env st' of
        Just ("##", st'') -> (raw <> "##", TkFloat value TDoubleHash, st'')
        Just ("#", st'') -> (raw <> "#", TkFloat value TFloatHash, st'')
        _ -> (raw, TkFloat value TFractional, st')

-- | Parse an ExtendedLiterals type suffix after the initial '#'.
-- Returns (NumericType, length of type name without the '#').
-- e.g. "Word8" -> (TWord8Hash, 5), "Int" -> (TIntHash, 3)
parseExtendedIntSuffix :: Text -> Maybe (NumericType, Int)
parseExtendedIntSuffix input =
  case matchType input of
    Just ("Int8", len) -> Just (TInt8Hash, len)
    Just ("Int16", len) -> Just (TInt16Hash, len)
    Just ("Int32", len) -> Just (TInt32Hash, len)
    Just ("Int64", len) -> Just (TInt64Hash, len)
    Just ("Int", len) -> Just (TIntHash, len)
    Just ("Word8", len) -> Just (TWord8Hash, len)
    Just ("Word16", len) -> Just (TWord16Hash, len)
    Just ("Word32", len) -> Just (TWord32Hash, len)
    Just ("Word64", len) -> Just (TWord64Hash, len)
    Just ("Word", len) -> Just (TWordHash, len)
    _ -> Nothing

-- | Try to match one of the known type names at the start of the text.
-- Returns (matched name, length) if the match is followed by a non-identifier char
-- or end of input.
matchType :: Text -> Maybe (Text, Int)
matchType input =
  let candidates = ["Int8", "Int16", "Int32", "Int64", "Int", "Word8", "Word16", "Word32", "Word64", "Word"]
   in firstMatch candidates input

firstMatch :: [Text] -> Text -> Maybe (Text, Int)
firstMatch [] _ = Nothing
firstMatch (name : rest) input =
  let len = T.length name
   in case T.stripPrefix name input of
        Just remaining
          | T.null remaining || not (isIdentChar (T.head remaining)) ->
              Just (name, len)
        _ -> firstMatch rest input

isIdentChar :: Char -> Bool
isIdentChar c = isDigit c || isAsciiUpper c || c == '_' || isAsciiLower c

-- Scan ([_]*[digit])* and return a zero-copy split. The scan takes the
-- underscores also when NumericUnderscores is off. See 'mkNumberToken'.
takeDigitsWithUnderscores :: (Char -> Bool) -> Text -> (Text, Text)
takeDigitsWithUnderscores isDigitChar chars =
  let (consumed, rest) = T.span (\c -> isDigitChar c || c == '_') chars
   in if T.null consumed || T.last consumed /= '_'
        then (consumed, rest)
        else
          let trimmed = T.dropWhileEnd (== '_') consumed
           in (trimmed, T.drop (T.length trimmed) chars)

-- | The exponent at the start of the text, with its marker. The first
-- argument gives the markers. The result is empty if there is no exponent.
-- Underscores can come before the marker and between the digits.
takeExponent :: [Char] -> Text -> Text
takeExponent markers chars =
  case T.dropWhile (== '_') chars of
    marker :< rest
      | marker `elem` markers ->
          let unsigned =
                case rest of
                  sign :< more | sign `elem` ("+-" :: String) -> more
                  _ -> rest
           in case unsigned of
                d :< _
                  | isDigit d ->
                      let (_, after) = takeDigitsWithUnderscores isDigit unsigned
                       in T.take (T.length chars - T.length after) chars
                _ -> ""
    _ -> ""

-- | Make the token of a number. As in GHC, a number with underscores is one
-- token, and it is an error if NumericUnderscores is off.
mkNumberToken :: LexerEnv -> LexerState -> (Text, LexTokenKind, LexerState) -> (LexToken, LexerState)
mkNumberToken env st (tokTxt, tokKind, st')
  | '_' `T.elem` tokTxt,
    not (hasExt NumericUnderscores env) =
      (mkErrorToken st st' tokTxt "underscores in a number need the extension NumericUnderscores", st')
  | otherwise = (mkToken st st' tokTxt tokKind, st')

readBaseLiteral :: String -> (String -> [(Integer, String)]) -> Text -> Integer
readBaseLiteral label parser txt =
  case parser (T.unpack (T.filter (/= '_') (T.drop 2 txt))) of
    [(n, "")] -> n
    _ -> error ("invalid " ++ label ++ " literal: " ++ T.unpack txt)

readHexLiteral :: Text -> Integer
readHexLiteral = readBaseLiteral "hex" readHex

readOctLiteral :: Text -> Integer
readOctLiteral = readBaseLiteral "octal" readOct

readBinLiteral :: Text -> Integer
readBinLiteral = readBaseLiteral "binary" (readInt 2 (`elem` ("01" :: String)) digitToInt)

-- | The value of a decimal float. The text has no underscores.
parseDecimalFloatLiteral :: Text -> FloatValue
parseDecimalFloatLiteral txt =
  let (mantissa, expo) = T.break (`elem` ['e', 'E']) txt
      (whole, frac0) = T.break (== '.') mantissa
      frac = T.drop 1 frac0
   in FloatValue
        (readDecimalDigits (whole <> frac))
        (readExponent expo - toInteger (T.length frac))
        FloatBase10

-- | The value of a hexadecimal float, from the digits of the whole part, the
-- digits of the fraction, and the exponent with its marker.
parseHexFloatLiteral :: Text -> Text -> Text -> FloatValue
parseHexFloatLiteral intDigits fracDigits expo =
  FloatValue
    (T.foldl' (\acc d -> acc * 16 + toInteger (digitToInt d)) 0 (intDigits <> fracDigits))
    (readExponent expo - 4 * toInteger (T.length fracDigits))
    FloatBase2

-- | The value of an exponent with its marker, such as @e-5@ or @p3@. The
-- value of an empty text is 0.
readExponent :: Text -> Integer
readExponent expo =
  case T.drop 1 expo of
    '-' :< digits -> negate (readDecimalDigits digits)
    '+' :< digits -> readDecimalDigits digits
    digits -> readDecimalDigits digits

readDecimalDigits :: Text -> Integer
readDecimalDigits digits = fromMaybe 0 (readMaybe (T.unpack digits))

withOptionalMagicHashSuffix ::
  Int ->
  LexerEnv ->
  LexerState ->
  Text ->
  LexTokenKind ->
  (Text -> LexTokenKind) ->
  (Text, LexTokenKind, LexerState)
withOptionalMagicHashSuffix maxHashes env st raw plainKind hashKind =
  let st' = advanceChars raw st
      hashCount =
        if hasExt MagicHash env
          then min maxHashes (T.length (T.takeWhile (== '#') (lexerInput st')))
          else 0
   in case hashCount of
        0 -> (raw, plainKind, st')
        _ ->
          let hashes = T.replicate hashCount "#"
              rawHash = raw <> hashes
           in (rawHash, hashKind rawHash, advanceChars hashes st')
