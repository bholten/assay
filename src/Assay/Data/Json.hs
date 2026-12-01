{-# LANGUAGE OverloadedStrings #-}

{-
Strict JSON reading, shared by the wire records.

Stricter than `Data.Aeson.decode` in the ways that matter when a
document is evidence:

  * a repeated key in an object is refused (aeson keeps one silently,
    so two readers could disagree about what the document says);
  * every number must be admissible (see `admissibleLiteral`);
  * nothing may follow the document;
  * nesting and size are bounded.

Refusing unknown fields is each record's own job (`onlyFields`).
-}
module Assay.Data.Json
  ( strictValue
  , decodeWith
  , onlyFields
  , Scalar(..)
  , parseScalar
  , admissibleLiteral
  ) where

import Control.Monad (unless)
import qualified Data.Aeson as J
import qualified Data.Aeson.Decoding.ByteString as J (bsToTokens)
import Data.Aeson.Decoding.Tokens (Lit(..), Number(..), TkArray(..), TkRecord(..), Tokens(..))
import qualified Data.Aeson.Key as Key
import qualified Data.Aeson.KeyMap as KeyMap
import qualified Data.Aeson.Types as J
import Data.ByteString (ByteString)
import qualified Data.ByteString as BS
import qualified Data.ByteString.Char8 as BS8
import Data.Char (isDigit)
import Data.List (dropWhileEnd)
import Data.Scientific (Scientific)
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as Text

-- A value a rule compares against, or a source observes.
data Scalar
  = Numeric Scientific
  | Textual Text
  | Boolean Bool
  deriving (Eq, Show)

parseScalar :: J.Value -> J.Parser Scalar
parseScalar (J.Number n) = pure (Numeric n)
parseScalar (J.String t) = pure (Textual t)
parseScalar (J.Bool b)   = pure (Boolean b)
parseScalar _            = fail "expected a number, a string, or true/false"

maxDepth :: Int
maxDepth = 64

-- One mebibyte. No document Assay reads has reason to be larger.
maxBytes :: Int
maxBytes = 1024 * 1024

strictValue :: ByteString -> Either Text J.Value
strictValue bytes = do
  unless (BS.length bytes <= maxBytes) (Left "larger than one mebibyte")
  checkNumbers bytes
  (value, rest) <- toValue 0 (J.bsToTokens bytes)
  unless (BS.all isSpace rest) (Left "content after the end of the document")
  pure value

  where
    isSpace w = w == 0x20 || w == 0x0a || w == 0x0d || w == 0x09

decodeWith :: (J.Value -> J.Parser a) -> ByteString -> Either Text a
decodeWith parser bytes = do
  value <- strictValue bytes
  either (Left . Text.pack) Right (J.parseEither parser value)

-- Fail if the object has a field outside `allowed`.
onlyFields :: [Text] -> J.Object -> J.Parser ()
onlyFields allowed object =
  case [ name | key <- KeyMap.keys object, let name = Key.toText key, name `notElem` allowed ] of
    []      -> pure ()
    unknown -> fail ("unknown field(s): " ++ Text.unpack (Text.intercalate ", " unknown))

toValue :: Int -> Tokens k String -> Either Text (J.Value, k)
toValue depth tokens =
  case tokens of
    TkLit LitNull k  -> Right (J.Null, k)
    TkLit LitTrue k  -> Right (J.Bool True, k)
    TkLit LitFalse k -> Right (J.Bool False, k)
    TkText text k    -> Right (J.String text, k)
    TkNumber n k     -> Right (J.Number (number n), k)
    TkErr problem    -> Left (Text.pack problem)
    TkArrayOpen items
      | depth >= maxDepth -> Left "nested too deeply"
      | otherwise         -> array (depth + 1) [] items
    TkRecordOpen pairs
      | depth >= maxDepth -> Left "nested too deeply"
      | otherwise         -> record (depth + 1) [] Set.empty pairs

  where
    number (NumInteger i)    = fromInteger i
    number (NumDecimal s)    = s
    number (NumScientific s) = s

array :: Int -> [J.Value] -> TkArray k String -> Either Text (J.Value, k)
array depth seen items =
  case items of
    TkItem tokens -> do
      (value, rest) <- toValue depth tokens
      array depth (value : seen) rest
    TkArrayEnd k        -> Right (J.listValue id (reverse seen), k)
    TkArrayErr problem  -> Left (Text.pack problem)

record :: Int -> [(J.Key, J.Value)] -> Set.Set J.Key -> TkRecord k String -> Either Text (J.Value, k)
record depth seen keys pairs =
  case pairs of
    TkPair key tokens
      | key `Set.member` keys -> Left ("repeated key: " <> Key.toText key)
      | otherwise -> do
          (value, rest) <- toValue depth tokens
          record depth ((key, value) : seen) (Set.insert key keys) rest
    TkRecordEnd k        -> Right (J.Object (KeyMap.fromList seen), k)
    TkRecordErr problem  -> Left (Text.pack problem)

{-
Number literals are checked as written, before they are converted.
aeson reads an exponent into a machine integer, so an exponent that
overflows would silently become a different number.

Only literals that are well formed are judged here; a malformed one is
left for the tokenizer to report.
-}
checkNumbers :: ByteString -> Either Text ()
checkNumbers = outside . BS8.unpack
  where
    outside []           = Right ()
    outside ('"' : rest) = inString rest
    outside text@(c : rest)
      | c == '-' || isDigit c =
          let (literal, after) = span numberChar text
          in admissibleLiteral literal >> outside after
      | otherwise = outside rest

    inString []                = Right ()
    inString ('\\' : _ : rest) = inString rest
    inString ('"' : rest)      = outside rest
    inString (_ : rest)        = inString rest

    numberChar c = isDigit c || c `elem` ("-+.eE" :: String)

{-
A number is admissible when it is zero, or when, written without
leading or trailing zeros, it has at most 34 significant digits and
its most significant digit stands between the 10^-6143 and 10^6144
places. That is the range of IEEE 754 decimal128, borrowed as a bound
on resources only: nothing is ever rounded into it.
-}
admissibleLiteral :: String -> Either Text ()
admissibleLiteral literal =
  case parts of
    Nothing -> Right ()
    Just (whole, fraction, exponentDigits, exponentNegative)
      | all (== '0') digits      -> Right ()
      | significant > 34         -> refuse "has more than 34 significant digits"
      | length exponentText > 9  -> refuse "is outside the admissible range"
      | place < -6143 || place > 6144 -> refuse "is outside the admissible range"
      | otherwise                -> Right ()

      where
        digits       = whole ++ fraction
        leadingZeros = length (takeWhile (== '0') digits)
        significant  = length (dropWhileEnd (== '0') (drop leadingZeros digits))
        exponentText = dropWhile (== '0') exponentDigits
        written      = (if exponentNegative then negate else id)
                         (if null exponentText then 0 else read exponentText) :: Integer
        place        = toInteger (length whole) - 1 - toInteger leadingZeros + written

  where
    refuse why = Left ("the number " <> Text.pack literal <> " " <> why)

    unsigned = case literal of
      '-' : rest -> rest
      _          -> literal

    parts = do
      let (whole, afterWhole) = span isDigit unsigned
      (fraction, afterFraction) <- case afterWhole of
        '.' : rest -> let (f, r) = span isDigit rest in if null f then Nothing else Just (f, r)
        _          -> Just ("", afterWhole)
      (exponentDigits, negative) <- case afterFraction of
        []         -> Just ("", False)
        e : rest
          | e `elem` ("eE" :: String) ->
              let (negative, body) = case rest of
                    '-' : r -> (True, r)
                    '+' : r -> (False, r)
                    _       -> (False, rest)
              in if not (null body) && all isDigit body then Just (body, negative) else Nothing
        _          -> Nothing
      if null whole then Nothing else Just (whole, fraction, exponentDigits, negative)
