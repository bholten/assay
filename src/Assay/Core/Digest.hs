{-# LANGUAGE OverloadedStrings #-}

{-
Content identity: the SHA-256 of bytes as received.

There is no canonical form. Two documents that differ by a space are
different documents, and a document that is reformatted has a new
identity.

The constructor is not exported. A `Digest` is either computed from
bytes (`digestOf`) or read from someone's statement of what the bytes
hashed to (`digestFromHex`, as in a collector's receipt); the two meet
only by comparison.
-}
module Assay.Core.Digest
  ( Digest
  , digestOf
  , digestFromHex
  , digestHex
  ) where

import qualified Crypto.Hash.SHA256 as SHA256
import Data.ByteString (ByteString)
import qualified Data.ByteString.Base16 as Base16
import Data.Char (isHexDigit)
import Data.Text (Text)
import qualified Data.Text as Text
import qualified Data.Text.Encoding as Text

-- Lowercase hexadecimal, 64 characters.
newtype Digest = Digest Text
  deriving (Eq, Ord, Show)

digestOf :: ByteString -> Digest
digestOf = Digest . Text.decodeLatin1 . Base16.encode . SHA256.hash

digestFromHex :: Text -> Maybe Digest
digestFromHex raw
  | Text.length raw == 64 && Text.all isHexDigit raw = Just (Digest (Text.toLower raw))
  | otherwise                                        = Nothing

digestHex :: Digest -> Text
digestHex (Digest hex) = hex
