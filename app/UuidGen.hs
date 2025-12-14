{-# LANGUAGE OverloadedStrings #-}

module UuidGen where

import Crypto.Hash.SHA1 (hash)
import Data.ByteString qualified as BS
import Data.ByteString.Base16 (encode)
import Data.ByteString.Char8 qualified as BC
import Data.Text qualified as T
import Data.Text.Encoding (encodeUtf8)

-- | Generate a deterministic UUID v5-like hash for a string
-- Uses SHA1 hash of the input string, converted to a UUID-like format
generateDeterministicId :: String -> String
generateDeterministicId input =
  let hashBytes = hash (encodeUtf8 (T.pack input))
      hexEncoded = encode hashBytes
      hexStr = BC.unpack hexEncoded
   in formatAsUuid hexStr

-- | Format a hex string as a UUID
-- Takes first 32 characters of hex and formats as UUID: 8-4-4-4-12
formatAsUuid :: String -> String
formatAsUuid hex =
  let hex32 = take 32 hex
   in if length hex32 < 32
        then hex32
        else
          let (a, rest1) = splitAt 8 hex32
              (b, rest2) = splitAt 4 rest1
              (c, rest3) = splitAt 4 rest2
              (d, e) = splitAt 4 rest3
           in a ++ "-" ++ b ++ "-" ++ c ++ "-" ++ d ++ "-" ++ e

-- | Generate task ID from title
generateTaskId :: String -> String
generateTaskId title = generateDeterministicId title

-- | Generate page ID from filename and date
generatePageId :: String -> String -> String
generatePageId filename date = generateDeterministicId (filename ++ date)
